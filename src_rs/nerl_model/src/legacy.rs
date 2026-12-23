//! Conversion of legacy OpenNN / Wolfram workers to libtorch layer specs.
//!
//! OpenNN is no longer a Nerlnet backend. Legacy worker JSONs still load; this
//! module maps their layer lists onto the torch DSL (`torch_model_spec`) and
//! their training fields onto `train_params`.

use crate::defs;
use crate::layers::{Conv, Entry, Pool};
use crate::torch_spec;
use crate::worker::Worker;
use serde_json::Value;

/// Torch activation for an OpenNN activation code.
fn activation(code: &str) -> Option<&'static str> {
    Some(match code {
        "1" | "3" | "11" => "sigmoid()",
        "2" | "4" | "10" => "tanh()",
        "5" => return None,
        "6" => "relu()",
        "7" | "8" | "9" | "14" => "silu()",
        "12" => "gelu()",
        "13" => "gelu(approx=tanh)",
        "15" => "leaky_relu()",
        "16" => "softmax(dim=1)",
        _ => "relu()",
    })
}

/// Result of a conversion: the new worker plus notes for the user.
pub struct Conversion {
    pub worker: Worker,
    pub notes: Vec<String>,
}

/// Convert a legacy worker. `batch` is the cluster batch size.
pub fn to_torch(w: &Worker, batch: u64) -> Conversion {
    let mut notes = Vec::new();
    let ls = w.layers();
    let sizes: Vec<String> = ls.iter().map(|l| l.size.clone()).collect();
    let types: Vec<String> = ls.iter().map(|l| l.layer_type.clone()).collect();
    let shapes = crate::layers::infer(&sizes, &types);
    let mut spec: Vec<String> = Vec::new();
    let input: Vec<u64> = shapes.first().and_then(|s| s.input.clone()).unwrap_or_else(|| vec![1]);
    // OpenNN feeds HxWxC samples channel-fastest; torch convolutions want CxHxW.
    let image_input = input.len() == 3;
    if image_input {
        spec.push(format!("reshape(shape={}x{}x{})", input[0], input[1], input[2]));
        spec.push("permute(dims=0x3x1x2)".into());
    }
    let mut ends_with_log_softmax = false;
    for (i, l) in ls.iter().enumerate() {
        let e = Entry::parse(&l.size).unwrap_or_default();
        let units = e.dims.first().copied().unwrap_or(0);
        let before = spec.len();
        match l.layer_type.as_str() {
            "1" | "8" => notes.push(format!(
                "layer {}: {} is done by the data pipeline in torch and was dropped",
                i + 1,
                defs::name_of(defs::LAYER_TYPES, &l.layer_type).unwrap_or("")
            )),
            "2" => {
                if let Some(c) = Conv::parse(&l.size) {
                    let pad = if c.conv_type == 1 { c.kernel[0] / 2 } else { c.padding };
                    spec.push(format!(
                        "conv2d(in={},out={},k={}x{},stride={},padding={})",
                        c.cin.unwrap_or(c.input[2]),
                        c.filters,
                        c.kernel[0],
                        c.kernel[1],
                        c.stride.max(1),
                        pad
                    ));
                    if c.batchnorm {
                        spec.push(format!("batchnorm2d(features={})", c.filters));
                    }
                    spec.extend(activation(&l.function).map(str::to_string));
                }
            }
            "4" => {
                if let Some(p) = Pool::parse(&l.size) {
                    let k = p.kernel.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("x");
                    let s = p.stride.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("x");
                    let name = if l.function == "3" { "avgpool2d" } else { "maxpool2d" };
                    spec.push(format!("{name}(k={k},stride={s})"));
                }
            }
            "3" => {
                if shapes.get(i).is_some_and(|s| s.implicit_flatten) {
                    spec.push("flatten()".into());
                }
                spec.push(format!("linear(in=0,out={units})"));
                if e.flag('b') {
                    spec.push(format!("batchnorm1d(features={units})"));
                }
                spec.extend(activation(&l.function).map(str::to_string));
                if let Some(d) = e.one('d') {
                    spec.push(format!("dropout(p={})", d as f64 / 100.0));
                }
            }
            "5" => {
                if shapes.get(i).is_some_and(|s| s.implicit_flatten) {
                    spec.push("flatten()".into());
                }
                spec.push(format!("linear(in=0,out={units})"));
                if matches!(l.function.as_str(), "3" | "4") {
                    spec.push("log_softmax(dim=1)".into());
                    ends_with_log_softmax = true;
                } else {
                    spec.push("sigmoid()".into());
                }
            }
            "6" | "7" => {
                let name = if l.layer_type == "6" { "lstm" } else { "rnn" };
                spec.push(format!("{name}(in=0,hidden={units}{})", if e.flag('q') { "" } else { ",out=last" }));
            }
            "9" => spec.push("flatten()".into()),
            "10" => spec.push(format!("hardtanh(min={},max={})", e.one('l').unwrap_or(0), e.one('u').unwrap_or(1))),
            "11" => spec.extend(activation(&l.function).map(str::to_string)),
            "12" if e.dims.len() == 3 => {
                spec.push(format!("embedding(num={},dim={})", e.dims[0], e.dims[2]));
                if l.function == "2" {
                    spec.push(format!("positional_encoding(dim={})", e.dims[2]));
                }
            }
            "13" => spec.push(format!("multihead_attention(dim=0,heads={})", e.one('h').unwrap_or(1))),
            "14" => spec.push("layernorm(shape=0)".into()),
            "15" => spec.push(format!(
                "seq_pool(mode={})",
                match l.function.as_str() {
                    "2" => "max",
                    "4" => "first",
                    _ => "mean",
                }
            )),
            "17" => spec.push(format!(
                "transformer_encoder(d_model=0,nhead={},ff={},activation={})",
                e.one('h').unwrap_or(1),
                e.one('f').unwrap_or(2048),
                if matches!(l.function.as_str(), "12" | "13") { "gelu" } else { "relu" }
            )),
            "16" | "20" => notes.push(format!(
                "layer {}: residual {} has no torch DSL equivalent and was dropped",
                i + 1,
                if l.layer_type == "16" { "Addition" } else { "Concatenation" }
            )),
            "19" => notes.push(format!("layer {}: Upsampling was dropped", i + 1)),
            other => notes.push(format!("layer {}: layer type {other} was dropped", i + 1)),
        }
        let _ = before;
    }
    let mut layers = torch_spec::parse(&spec.join("; ")).unwrap_or_default();
    // drop placeholder zeros and let autofill compute input sizes
    for l in &mut layers {
        l.params.retain(|_, v| v != "0");
    }
    let per_sample: Vec<i64> =
        if image_input { vec![(input[0] * input[1] * input[2]) as i64] } else { input.iter().map(|d| *d as i64).collect() };
    torch_spec::autofill(&mut layers, &per_sample);
    let out_units = shapes.last().and_then(|s| s.units()).unwrap_or(1);
    let mut t = Worker::new_torch_default();
    t.torch_model_spec = torch_spec::format(&layers);
    t.distributed_system_type = w.distributed_system_type.clone();
    t.distributed_system_args = w.distributed_system_args.clone();
    t.distributed_system_token = w.distributed_system_token.clone();
    t.model_key = w.model_key.clone();
    let tp = &mut t.train_params;
    tp.insert("lr".into(), Value::from(if w.lr.is_empty() { "0.001".to_string() } else { w.lr.clone() }));
    tp.insert("epochs".into(), Value::from(if w.epochs.is_empty() { "1".to_string() } else { w.epochs.clone() }));
    tp.insert(
        "optimizer".into(),
        Value::from(match w.optimizer.as_str() {
            "0" | "2" => "sgd",
            _ => "adam",
        }),
    );
    tp.insert(
        "loss".into(),
        Value::from(match w.loss_method.as_str() {
            "6" if ends_with_log_softmax => "nll",
            "6" => "bce",
            "7" => "l1",
            "8" => "cross_entropy",
            _ => "mse",
        }),
    );
    tp.insert("batch_size".into(), Value::from(batch.to_string()));
    let mut ishape = vec![batch as i64];
    ishape.extend(per_sample.iter().copied());
    tp.insert("input_tensor_shape".into(), Value::from(ishape));
    tp.insert("labels_shape".into(), serde_json::json!([batch, out_units]));
    if !w.optimizer_args.is_empty() {
        notes.push(format!("optimizerArgs '{}' were not carried over", w.optimizer_args));
    }
    Conversion { worker: t, notes }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::validate::{validate_worker, Severity};

    #[test]
    fn mlp_and_cnn_convert_cleanly() {
        for (sizes, types, funcs) in [
            ("5,16,8,3", "1,3,3,5", "1,6,6,4"),
            ("28x28x1k5x5x1x6p0s1t1,28x28x6k2x2p0s2,14x14x6k4x4x6x12p0s1t0,1,32,10", "2,4,2,9,3,5", "6,2,6,1,6,4"),
            ("1000x64x64,h4f256,,2", "12,17,15,5", "2,12,3,4"),
        ] {
            let w =
                Worker { layers_sizes: sizes.into(), layer_types: types.into(), layers_functions: funcs.into(), ..Worker::new_default() };
            let c = to_torch(&w, 50);
            assert!(c.worker.is_torch());
            let bad: Vec<_> = validate_worker(&c.worker).into_iter().filter(|i| i.severity == Severity::Error).collect();
            assert!(bad.is_empty(), "{sizes}: {} {bad:?}", c.worker.torch_model_spec);
        }
    }
}
