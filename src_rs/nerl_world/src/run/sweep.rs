//! Run variants and sweeps.
//!
//! A [`Variant`] is "the experiment as configured, plus these overrides"
//! (precision and federated knobs). A [`SweepSpec`] expands into the cartesian
//! product of its dimensions, e.g. FP32/FP16/BF16 × FedAvg/FedProx × 3 seeds,
//! which NerlWorld then runs back-to-back and compares.

use crate::config::federated::FlPlan;
use crate::config::precision::{wire_label, PrecisionPlan};
use serde::{Deserialize, Serialize};

/// One concrete run configuration.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct Variant {
    pub label: String,
    pub precision: PrecisionPlan,
    pub fl: FlPlan,
}

impl Variant {
    pub fn new(precision: PrecisionPlan, fl: FlPlan) -> Variant {
        let mut v = Variant {
            label: String::new(),
            precision,
            fl,
        };
        v.label = v.compute_label();
        v
    }

    fn compute_label(&self) -> String {
        let mut parts = Vec::new();
        if !self.precision.is_empty() {
            parts.push(self.precision.label());
        }
        let fl = self.fl.label();
        if !fl.is_empty() {
            parts.push(fl);
        }
        if parts.is_empty() {
            "baseline".to_string()
        } else {
            parts.join(" · ")
        }
    }

    /// A file-system friendly version of the label.
    pub fn slug(&self) -> String {
        let mut s: String = self
            .label
            .chars()
            .map(|c| match c {
                'α' => 'a',
                c if c.is_ascii_alphanumeric() || c == '.' || c == '-' => c.to_ascii_lowercase(),
                _ => '_',
            })
            .collect();
        while s.contains("__") {
            s = s.replace("__", "_");
        }
        s.trim_matches('_').chars().take(60).collect()
    }
}

/// Dimensions of a sweep. Empty dimensions keep the base configuration.
#[derive(Clone, Debug, Default, PartialEq, Serialize, Deserialize)]
pub struct SweepSpec {
    /// Wire types (nerltensorType) to compare.
    #[serde(default)]
    pub wires: Vec<String>,
    /// Torch model dtype to pair with each wire type: "match_input" or empty (keep).
    #[serde(default)]
    pub model_dtype_follows_wire: bool,
    /// FL aggregation strategies to compare.
    #[serde(default)]
    pub strategies: Vec<String>,
    /// Dirichlet α values, comma separated ("0.1, 1.0").
    #[serde(default)]
    pub alphas: String,
    /// Number of seeds (1..=n); 0 or 1 = a single run per combination.
    #[serde(default)]
    pub seeds: u32,
}

impl SweepSpec {
    pub fn parsed_alphas(&self) -> Vec<f64> {
        self.alphas
            .split([',', ' ', ';'])
            .filter_map(|t| t.trim().parse::<f64>().ok())
            .filter(|a| *a > 0.0)
            .collect()
    }

    /// Expand into concrete variants on top of `base`.
    pub fn variants(&self, base: &Variant) -> Vec<Variant> {
        let wires: Vec<Option<String>> = if self.wires.is_empty() {
            vec![None]
        } else {
            self.wires.iter().cloned().map(Some).collect()
        };
        let strategies: Vec<Option<String>> = if self.strategies.is_empty() {
            vec![None]
        } else {
            self.strategies.iter().cloned().map(Some).collect()
        };
        let alphas: Vec<Option<f64>> = {
            let a = self.parsed_alphas();
            if a.is_empty() {
                vec![None]
            } else {
                a.into_iter().map(Some).collect()
            }
        };
        let seeds: Vec<Option<u64>> = if self.seeds <= 1 {
            vec![None]
        } else {
            (1..=self.seeds as u64).map(Some).collect()
        };

        let mut out = Vec::new();
        for w in &wires {
            for s in &strategies {
                for a in &alphas {
                    for seed in &seeds {
                        let mut precision = base.precision.clone();
                        if let Some(w) = w {
                            precision.wire = Some(w.clone());
                            precision.per_piece.clear();
                            if self.model_dtype_follows_wire {
                                precision.model_dtype = Some("match_input".into());
                            }
                        }
                        let mut fl = base.fl.clone();
                        if let Some(s) = s {
                            fl.strategy = Some(s.clone());
                        }
                        if let Some(a) = a {
                            fl.partition_alpha = Some(*a);
                            fl.partition_method = Some("dirichlet".into());
                        }
                        if let Some(seed) = seed {
                            fl.seed = Some(*seed);
                        }
                        out.push(Variant::new(precision, fl));
                    }
                }
            }
        }
        out
    }

    /// Number of runs the sweep expands to.
    pub fn count(&self) -> usize {
        self.wires.len().max(1)
            * self.strategies.len().max(1)
            * self.parsed_alphas().len().max(1)
            * (self.seeds.max(1) as usize)
    }

    /// One-line description ("3 wire types × 2 strategies = 6 runs").
    pub fn describe(&self) -> String {
        let mut dims = Vec::new();
        if !self.wires.is_empty() {
            dims.push(format!(
                "{} ({})",
                self.wires.len(),
                self.wires
                    .iter()
                    .map(|w| wire_label(w))
                    .collect::<Vec<_>>()
                    .join("/")
            ));
        }
        if !self.strategies.is_empty() {
            dims.push(format!("{} strategies", self.strategies.len()));
        }
        let a = self.parsed_alphas().len();
        if a > 0 {
            dims.push(format!("{a} α"));
        }
        if self.seeds > 1 {
            dims.push(format!("{} seeds", self.seeds));
        }
        if dims.is_empty() {
            "1 run (no sweep dimension selected)".into()
        } else {
            format!("{} = {} runs", dims.join(" × "), self.count())
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn cartesian_expansion_and_labels() {
        let spec = SweepSpec {
            wires: vec!["float".into(), "float16".into(), "bfloat16".into()],
            strategies: vec!["fedavg".into(), "fedprox".into()],
            alphas: "0.1".into(),
            seeds: 2,
            model_dtype_follows_wire: true,
        };
        let v = spec.variants(&Variant::default());
        assert_eq!(v.len(), 12);
        assert_eq!(spec.count(), 12);
        assert_eq!(
            v[0].label,
            "FP32 · model match_input · fedavg · α=0.1 · seed 1"
        );
        assert_eq!(v[11].precision.wire.as_deref(), Some("bfloat16"));
        assert_eq!(v[11].fl.seed, Some(2));
        assert!(v
            .iter()
            .all(|x| x.fl.partition_method.as_deref() == Some("dirichlet")));
        assert_eq!(v[0].slug(), "fp32_model_match_input_fedavg_a_0.1_seed_1");
        assert!(spec.describe().ends_with("= 12 runs"));
    }

    #[test]
    fn empty_spec_is_one_baseline_run() {
        let spec = SweepSpec::default();
        let v = spec.variants(&Variant::new(PrecisionPlan::default(), FlPlan::default()));
        assert_eq!(v.len(), 1);
        assert_eq!(v[0].label, "baseline");
        assert_eq!(spec.count(), 1);
    }
}
