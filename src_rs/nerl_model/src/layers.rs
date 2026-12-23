//! Legacy (OpenNN-format) layer-size grammar and shape inference. OpenNN was
//! removed in Nerlnet 1.7.0; legacy workers are converted to libtorch.
//!
//! Each `layersSizes` entry is `[dims]{param}`: optional dims `AxBxC`
//! followed by parameters, each a letter optionally followed by `NUM[xNUM…]`
//! (a letter alone is a flag). Letters: `k` kernel/pool, `s` stride,
//! `p` padding, `t` conv type (1 Same, 0 Valid), `b` batch-norm, `d` dropout
//! percent, `h` heads, `g` kv heads, `f` feed-forward size, `r` source layer
//! index, `q` return sequences, `u` upsampling factor / upper bound, `l`
//! lower bound, `i<dims>` explicit input shape of a first layer.
//! Entries round-trip byte for byte through [`parse_groups`]/[`format_groups`].
//!
//! Shape rules (see the module doc of `src_erl/NerlnetApp/src/Bridge/torchWorkers/nerlLegacyModel.erl`): the first layer defines
//! the input; later layers take their predecessor's output (declared dims are
//! validated with a warning); a dense layer after `HxWxC` gets an implicit
//! flatten.

use crate::defs;

/// One group: an optional letter and its numbers (`None` tag = leading dims).
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Group {
    pub tag: Option<char>,
    pub nums: Vec<u64>,
}

/// Parse a size entry. `None` when it does not follow the grammar.
pub fn parse_groups(s: &str) -> Option<Vec<Group>> {
    let s = s.trim();
    if s.is_empty() {
        return Some(Vec::new());
    }
    let chars: Vec<char> = s.chars().collect();
    let mut i = 0;
    let mut groups = Vec::new();
    let read_nums = |i: &mut usize| -> Option<Vec<u64>> {
        let mut nums = Vec::new();
        loop {
            let start = *i;
            while *i < chars.len() && chars[*i].is_ascii_digit() {
                *i += 1;
            }
            if start == *i {
                return if nums.is_empty() { Some(nums) } else { None }; // "12x" is invalid
            }
            nums.push(chars[start..*i].iter().collect::<String>().parse().ok()?);
            if *i < chars.len() && chars[*i] == 'x' && chars.get(*i + 1).is_some_and(|c| c.is_ascii_digit()) {
                *i += 1;
            } else {
                return Some(nums);
            }
        }
    };
    if chars[0].is_ascii_digit() {
        groups.push(Group { tag: None, nums: read_nums(&mut i)? });
    }
    while i < chars.len() {
        let c = chars[i];
        if !c.is_ascii_alphabetic() || c == 'x' {
            return None;
        }
        i += 1;
        groups.push(Group { tag: Some(c), nums: read_nums(&mut i)? });
    }
    Some(groups)
}

pub fn format_groups(groups: &[Group]) -> String {
    let mut out = String::new();
    for g in groups {
        if let Some(t) = g.tag {
            out.push(t);
        }
        out.push_str(&g.nums.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("x"));
    }
    out
}

/// Parsed entry with typed accessors.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct Entry {
    pub dims: Vec<u64>,
    pub groups: Vec<Group>,
}

impl Entry {
    pub fn parse(s: &str) -> Option<Entry> {
        let groups = parse_groups(s)?;
        let dims = groups.iter().find(|g| g.tag.is_none()).map(|g| g.nums.clone()).unwrap_or_default();
        Some(Entry { dims, groups })
    }

    pub fn param(&self, c: char) -> Option<&[u64]> {
        self.groups.iter().find(|g| g.tag == Some(c)).map(|g| g.nums.as_slice())
    }

    pub fn one(&self, c: char) -> Option<u64> {
        self.param(c).and_then(|v| v.first().copied())
    }

    pub fn flag(&self, c: char) -> bool {
        self.param(c).is_some()
    }

    pub fn format(&self) -> String {
        format_groups(&self.groups)
    }

    /// Set (or remove with `None`) a parameter, keeping group order.
    pub fn set(&mut self, c: char, nums: Option<Vec<u64>>) {
        match (self.groups.iter().position(|g| g.tag == Some(c)), nums) {
            (Some(i), Some(n)) => self.groups[i].nums = n,
            (Some(i), None) => {
                self.groups.remove(i);
            }
            (None, Some(n)) => self.groups.push(Group { tag: Some(c), nums: n }),
            (None, None) => {}
        }
    }

    pub fn set_dims(&mut self, dims: Vec<u64>) {
        match self.groups.iter().position(|g| g.tag.is_none()) {
            Some(i) if dims.is_empty() => {
                self.groups.remove(i);
            }
            Some(i) => self.groups[i].nums = dims.clone(),
            None if !dims.is_empty() => self.groups.insert(0, Group { tag: None, nums: dims.clone() }),
            None => {}
        }
        self.dims = dims;
    }
}

/// Convolution entry `HxWxC k<kh>x<kw>[x<cin>]x<filters> s<s> p<p> t<t> [b]`.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Conv {
    pub input: [u64; 3],
    pub kernel: [u64; 2],
    /// Explicit input channels inside `k` (older 4-number form).
    pub cin: Option<u64>,
    pub filters: u64,
    pub padding: u64,
    pub stride: u64,
    pub conv_type: u64,
    pub batchnorm: bool,
}

impl Default for Conv {
    fn default() -> Self {
        Conv { input: [28, 28, 1], kernel: [3, 3], cin: Some(1), filters: 16, padding: 0, stride: 1, conv_type: 1, batchnorm: false }
    }
}

impl Conv {
    pub fn parse(s: &str) -> Option<Conv> {
        let e = Entry::parse(s)?;
        let k = e.param('k')?;
        let (kernel, cin, filters) = match k.len() {
            4 => ([k[0], k[1]], Some(k[2]), k[3]),
            3 => ([k[0], k[1]], None, k[2]),
            _ => return None,
        };
        let input = match e.dims.len() {
            3 => [e.dims[0], e.dims[1], e.dims[2]],
            0 => [0, 0, 0],
            _ => return None,
        };
        Some(Conv {
            input,
            kernel,
            cin,
            filters,
            padding: e.one('p').unwrap_or(0),
            stride: e.one('s').unwrap_or(1),
            conv_type: e.one('t').unwrap_or(1),
            batchnorm: e.flag('b'),
        })
    }

    pub fn format(&self) -> String {
        let k = match self.cin {
            Some(c) => format!("{}x{}x{}x{}", self.kernel[0], self.kernel[1], c, self.filters),
            None => format!("{}x{}x{}", self.kernel[0], self.kernel[1], self.filters),
        };
        format!(
            "{}x{}x{}k{k}p{}s{}t{}{}",
            self.input[0],
            self.input[1],
            self.input[2],
            self.padding,
            self.stride,
            self.conv_type,
            if self.batchnorm { "b" } else { "" }
        )
    }

    /// Output `[H, W, filters]` for an incoming `[H, W, C]`.
    pub fn output_for(&self, input: [u64; 3]) -> [u64; 3] {
        let s = self.stride.max(1);
        let dim = |w: u64, k: u64| if self.conv_type == 1 { w.div_ceil(s) } else { (w + 2 * self.padding).saturating_sub(k) / s + 1 };
        [dim(input[0], self.kernel[0]), dim(input[1], self.kernel[1]), self.filters]
    }

    pub fn output(&self) -> [u64; 3] {
        self.output_for(self.input)
    }

    pub fn params_for(&self, cin: u64) -> u64 {
        self.kernel[0] * self.kernel[1] * cin * self.filters + self.filters + if self.batchnorm { 2 * self.filters } else { 0 }
    }

    pub fn params(&self) -> u64 {
        self.params_for(self.cin.unwrap_or(self.input[2]))
    }
}

/// Pooling entry `HxWxC k<ph>x<pw> s<sh>[x<sw>] p<ph>[x<pw>]`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Pool {
    pub input: Vec<u64>,
    pub kernel: Vec<u64>,
    pub padding: Vec<u64>,
    pub stride: Vec<u64>,
}

impl Default for Pool {
    fn default() -> Self {
        Pool { input: vec![28, 28, 16], kernel: vec![2, 2], padding: vec![0], stride: vec![2] }
    }
}

fn pick(v: &[u64], i: usize, d: u64) -> u64 {
    v.get(i).or(v.first()).copied().unwrap_or(d)
}

impl Pool {
    pub fn parse(s: &str) -> Option<Pool> {
        let e = Entry::parse(s)?;
        let kernel = e.param('k').or(if e.param('s').is_some() { e.param('p') } else { None })?.to_vec();
        let k_syntax = e.param('k').is_some();
        Some(Pool {
            input: e.dims.clone(),
            padding: if k_syntax { e.param('p').map(<[u64]>::to_vec).unwrap_or_else(|| vec![0]) } else { vec![0] },
            stride: e.param('s').map(<[u64]>::to_vec).unwrap_or_else(|| vec![1]),
            kernel,
        })
    }

    pub fn format(&self) -> String {
        let j = |v: &[u64]| v.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("x");
        format!("{}k{}p{}s{}", j(&self.input), j(&self.kernel), j(&self.padding), j(&self.stride))
    }

    pub fn output_for(&self, input: &[u64]) -> Vec<u64> {
        let mut out = input.to_vec();
        for (i, o) in out.iter_mut().enumerate().take(2) {
            let (k, s, p) = (pick(&self.kernel, i, 1), pick(&self.stride, i, 1).max(1), pick(&self.padding, i, 0));
            *o = (*o + 2 * p).saturating_sub(k) / s + 1;
        }
        out
    }

    pub fn output(&self) -> Vec<u64> {
        self.output_for(&self.input)
    }
}

/// Inferred shape and parameters of one layer.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct LayerShape {
    pub input: Option<Vec<u64>>,
    pub output: Option<Vec<u64>>,
    pub params: u64,
    /// `(is_error, message)`.
    pub issues: Vec<(bool, String)>,
    /// A flatten was inserted before this dense layer.
    pub implicit_flatten: bool,
}

impl LayerShape {
    pub fn output_str(&self) -> String {
        self.output.as_ref().map(|o| shape_str(o)).unwrap_or_else(|| "?".into())
    }

    pub fn units(&self) -> Option<u64> {
        self.output.as_ref().map(|o| o.iter().product())
    }
}

pub fn shape_str(v: &[u64]) -> String {
    v.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("×")
}

/// Infer shapes through a whole OpenNN stack (`sizes[i]`, `types[i]`).
pub fn infer(sizes: &[String], types: &[String]) -> Vec<LayerShape> {
    let mut out: Vec<LayerShape> = Vec::with_capacity(sizes.len());
    let mut cur: Option<Vec<u64>> = None;
    for (i, size) in sizes.iter().enumerate() {
        let ty = types.get(i).map(String::as_str).unwrap_or("");
        let mut r = LayerShape::default();
        let Some(e) = Entry::parse(size) else {
            r.issues.push((true, format!("'{size}' does not follow the [dims]{{param}} grammar")));
            cur = None;
            out.push(r);
            continue;
        };
        // input of this layer
        let declared_input = e.param('i').map(<[u64]>::to_vec);
        let input: Option<Vec<u64>> = if i == 0 {
            match (declared_input.clone(), ty) {
                (Some(v), _) => Some(v),
                (None, "3" | "5" | "6" | "7" | "13" | "17" | "18") => {
                    r.issues.push((true, "the first layer needs an explicit input shape i<dims> (e.g. i5 or i10x8)".into()));
                    None
                }
                (None, "12") => e.dims.get(1).map(|s| vec![*s]),
                (None, _) => (!e.dims.is_empty()).then(|| e.dims.clone()),
            }
        } else {
            cur.clone()
        };
        r.input = input.clone();
        let warn_dims = |r: &mut LayerShape, expect: &[u64]| {
            if i > 0 && !e.dims.is_empty() && e.dims != expect && e.dims.iter().product::<u64>() != expect.iter().product::<u64>() {
                r.issues.push((false, format!("declared {} but the incoming shape is {}", shape_str(&e.dims), shape_str(expect))));
            }
        };
        let flat = |v: &[u64]| v.iter().product::<u64>();
        let output: Option<Vec<u64>> = match (ty, &input) {
            ("1" | "8" | "10" | "11", Some(inp)) => {
                warn_dims(&mut r, inp);
                if ty == "1" || ty == "8" {
                    r.params = 0;
                }
                if ty == "10" {
                    if let (Some(l), Some(u)) = (e.one('l'), e.one('u')) {
                        if l >= u {
                            r.issues.push((true, format!("lower bound {l} must be below upper bound {u}")));
                        }
                    }
                }
                Some(inp.clone())
            }
            ("2", Some(inp)) => match Conv::parse(size) {
                Some(c) if inp.len() == 3 => {
                    warn_dims(&mut r, inp);
                    if let Some(cin) = c.cin {
                        if cin != inp[2] {
                            r.issues.push((false, format!("kernel declares {cin} input channels but {} arrive", inp[2])));
                        }
                    }
                    r.params = c.params_for(inp[2]);
                    Some(c.output_for([inp[0], inp[1], inp[2]]).to_vec())
                }
                Some(_) => {
                    r.issues.push((true, format!("convolution needs an HxWxC input, got {}", shape_str(inp))));
                    None
                }
                None => {
                    r.issues.push((true, format!("'{size}' is not a valid convolution (HxWxC k<kh>x<kw>[x<cin>]x<filters> s p t)")));
                    None
                }
            },
            ("4", Some(inp)) => match Pool::parse(size) {
                Some(p) if inp.len() == 3 => {
                    warn_dims(&mut r, inp);
                    Some(p.output_for(inp))
                }
                Some(_) => {
                    r.issues.push((true, format!("pooling needs an HxWxC input, got {}", shape_str(inp))));
                    None
                }
                None => {
                    r.issues.push((true, format!("'{size}' is not a valid pooling (HxWxC k<ph>x<pw> s p)")));
                    None
                }
            },
            ("3" | "5", Some(inp)) => {
                let n = e.dims.first().copied().unwrap_or(0);
                if n == 0 {
                    r.issues.push((true, "dense layers need a positive number of neurons".into()));
                }
                if inp.len() >= 3 {
                    r.implicit_flatten = true;
                }
                let fan_in = flat(inp);
                r.params = fan_in * n + n + if e.flag('b') { 2 * n } else { 0 };
                if let Some(d) = e.one('d') {
                    if d >= 100 {
                        r.issues.push((true, format!("dropout d{d} must be below 100 (%)")));
                    }
                }
                Some(vec![n])
            }
            ("6" | "7", Some(inp)) => {
                let n = e.dims.first().copied().unwrap_or(0);
                if inp.len() != 2 {
                    r.issues.push((true, format!("recurrent layers need a TxF input, got {}", shape_str(inp))));
                    None
                } else {
                    let f = inp[1];
                    let gates = if ty == "6" { 4 } else { 1 };
                    r.params = gates * (f * n + n * n + n);
                    Some(if e.flag('q') { vec![inp[0], n] } else { vec![n] })
                }
            }
            ("9", Some(inp)) => Some(vec![flat(inp)]),
            ("12", _) => {
                if e.dims.len() != 3 {
                    r.issues.push((true, "embedding size must be VxSxD (vocabulary x sequence x embedding)".into()));
                    None
                } else {
                    r.params = e.dims[0] * e.dims[2];
                    Some(vec![e.dims[1], e.dims[2]])
                }
            }
            ("13" | "17" | "18", Some(inp)) => {
                if inp.len() != 2 {
                    r.issues.push((true, format!("attention layers need an SxD input, got {}", shape_str(inp))));
                    None
                } else {
                    let d = inp[1];
                    let h = e.one('h').unwrap_or(0);
                    if h == 0 {
                        r.issues.push((true, "set the number of heads h<heads>".into()));
                    } else if d % h != 0 {
                        r.issues.push((true, format!("model dim {d} is not divisible by {h} heads")));
                    }
                    let mha = 4 * d * d + 4 * d;
                    r.params = match ty {
                        "17" => {
                            let ff = e.one('f').unwrap_or(0);
                            if ff == 0 {
                                r.issues.push((true, "set the feed-forward size f<ff>".into()));
                            }
                            mha + (d * ff + ff + ff * d + d) + 4 * d
                        }
                        "18" => {
                            let g = e.one('g').unwrap_or(0);
                            if g == 0 || (h > 0 && h % g != 0) {
                                r.issues.push((true, format!("kv heads g{g} must divide q heads h{h}")));
                            }
                            r.issues.push((false, "GroupedQueryAttention is inference only (not trainable)".into()));
                            let kv = (d * g).checked_div(h).unwrap_or(d);
                            2 * d * d + 2 * d * kv + 2 * d + 2 * kv
                        }
                        _ => mha,
                    };
                    Some(inp.clone())
                }
            }
            ("14", Some(inp)) => {
                r.params = 2 * inp.last().copied().unwrap_or(0);
                if let Some(k) = e.one('r') {
                    check_ref(&mut r, &out, i, k as usize, inp, "residual");
                }
                Some(inp.clone())
            }
            ("15", Some(inp)) => {
                if inp.len() != 2 {
                    r.issues.push((true, format!("sequence pooling needs an SxD input, got {}", shape_str(inp))));
                    None
                } else {
                    Some(vec![inp[1]])
                }
            }
            ("16", Some(inp)) => {
                match e.one('r') {
                    Some(k) => check_ref(&mut r, &out, i, k as usize, inp, "addition"),
                    None => r.issues.push((true, "Addition needs the source layer r<k>".into())),
                }
                Some(inp.clone())
            }
            ("19", Some(inp)) => {
                let u = e.one('u').unwrap_or(2).max(1);
                if inp.len() != 3 {
                    r.issues.push((true, format!("upsampling needs an HxWxC input, got {}", shape_str(inp))));
                    None
                } else {
                    Some(vec![inp[0] * u, inp[1] * u, inp[2]])
                }
            }
            ("20", Some(inp)) => match e.one('r').map(|k| k as usize) {
                Some(k) if k < i => match out[k].output.clone() {
                    Some(o) if o.len() == inp.len() && o[..o.len() - 1] == inp[..inp.len() - 1] => {
                        let mut v = inp.clone();
                        *v.last_mut().expect("dims") += o.last().copied().unwrap_or(0);
                        Some(v)
                    }
                    Some(o) => {
                        r.issues.push((true, format!("cannot concatenate {} with layer {k} output {}", shape_str(inp), shape_str(&o))));
                        None
                    }
                    None => None,
                },
                _ => {
                    r.issues.push((true, "Concatenation needs an earlier source layer r<k>".into()));
                    None
                }
            },
            ("0", _) => {
                r.issues.push((true, "the Default layer type is rejected by the legacy converter".into()));
                None
            }
            (_, None) => None,
            _ => {
                r.issues.push((true, format!("unknown layer type '{ty}'")));
                None
            }
        };
        if let Some(o) = &output {
            if o.contains(&0) {
                r.issues.push((true, format!("output shape {} has a zero dimension", shape_str(o))));
            }
        }
        r.output = output.clone();
        cur = output;
        out.push(r);
    }
    out
}

fn check_ref(r: &mut LayerShape, prev: &[LayerShape], i: usize, k: usize, inp: &[u64], what: &str) {
    if k >= i {
        r.issues.push((true, format!("{what} source r{k} must be an earlier layer (0 based)")));
    } else if let Some(o) = &prev[k].output {
        if o.as_slice() != inp {
            r.issues.push((true, format!("{what} with layer {k}: shapes {} and {} differ", shape_str(o), shape_str(inp))));
        }
    }
}

/// Syntax check of one entry against its layer type (shape-independent).
pub fn validate_size(size: &str, layer_type: &str) -> Result<(), String> {
    let size = size.trim();
    let Some(e) = Entry::parse(size) else {
        return Err(format!("'{size}' does not follow the [dims]{{param}} grammar"));
    };
    let name = defs::name_of(defs::LAYER_TYPES, layer_type).unwrap_or("?");
    let need_dims = matches!(layer_type, "3" | "5" | "6" | "7");
    match layer_type {
        "2" => Conv::parse(size).map(|_| ()).ok_or_else(|| format!("'{size}' is not a valid convolution entry")),
        "4" => Pool::parse(size).map(|_| ()).ok_or_else(|| format!("'{size}' is not a valid pooling entry")),
        "12" if e.dims.len() != 3 => Err("embedding entry must be VxSxD".into()),
        "13" | "17" | "18" if e.one('h').is_none() => Err(format!("{name} entry needs h<heads>")),
        "16" | "20" if e.one('r').is_none() => Err(format!("{name} entry needs r<k>")),
        _ if need_dims && e.dims.first().copied().unwrap_or(0) == 0 => {
            Err(format!("'{size}' must start with a positive number of units for a {name} layer"))
        }
        _ if size.is_empty() && !matches!(layer_type, "9" | "14" | "15" | "19") => Err("empty layer size".into()),
        _ => Ok(()),
    }
}

/// Default size entry for a freshly added layer given the incoming shape.
pub fn default_size(layer_type: &str, incoming: Option<&[u64]>) -> String {
    let inc = incoming.map(shape_str_x).unwrap_or_default();
    match layer_type {
        "1" | "8" | "11" => {
            if inc.is_empty() {
                "5".into()
            } else {
                inc
            }
        }
        "2" => {
            let mut c = Conv::default();
            if let Some([h, w, ch]) = incoming.and_then(|v| <[u64; 3]>::try_from(v).ok()) {
                c.input = [h, w, ch];
                c.cin = Some(ch);
            }
            c.format()
        }
        "4" => {
            let mut p = Pool::default();
            if let Some(v) = incoming.filter(|v| v.len() == 3) {
                p.input = v.to_vec();
            }
            p.format()
        }
        "3" | "5" | "6" | "7" => "16".into(),
        "9" => "1".into(),
        "10" => format!("{}l0u1", if inc.is_empty() { "1".into() } else { inc }),
        "12" => "1000x32x64".into(),
        "13" => "h4".into(),
        "14" => String::new(),
        "15" => String::new(),
        "16" | "20" => "r0".into(),
        "17" => "h4f256".into(),
        "18" => "h8g2".into(),
        "19" => "u2".into(),
        _ => "16".into(),
    }
}

fn shape_str_x(v: &[u64]) -> String {
    v.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("x")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn s(v: &[&str]) -> Vec<String> {
        v.iter().map(|x| x.to_string()).collect()
    }

    #[test]
    fn roundtrip_groups() {
        for x in [
            "128",
            "28x28",
            "28x28x1k5x5x1x6p0s1t1",
            "28x28x6k2x2p0s2",
            "8x8p2x2s1x1",
            "70x1x1k5x1x1x64p0s1t0",
            "16bd20",
            "h8f512d10",
            "r3",
            "u2",
            "1x5l0u1",
            "i10x8",
            "32q",
            "h8g2",
        ] {
            let g = parse_groups(x).unwrap_or_else(|| panic!("{x}"));
            assert_eq!(format_groups(&g), x);
        }
        assert!(parse_groups("12x").is_none());
        assert!(parse_groups("1-2").is_none());
    }

    #[test]
    fn lenet_shapes() {
        let sh = infer(
            &s(&["28x28x1k5x5x1x6p0s1t1", "28x28x6k2x2p0s2", "14x14x6k4x4x6x12p0s1t0", "1", "32", "10"]),
            &s(&["2", "4", "2", "9", "3", "5"]),
        );
        assert_eq!(sh[0].output, Some(vec![28, 28, 6]));
        assert_eq!(sh[1].output, Some(vec![14, 14, 6]));
        assert_eq!(sh[2].output, Some(vec![11, 11, 12]));
        assert_eq!(sh[3].output, Some(vec![1452]));
        assert_eq!(sh[5].output, Some(vec![10]));
        assert!(sh.iter().all(|x| x.issues.iter().all(|(e, _)| !e)), "{sh:?}");
    }

    #[test]
    fn transformer_and_implicit_flatten() {
        let sh = infer(&s(&["1000x32x64", "h4f256", "", "10"]), &s(&["12", "17", "15", "5"]));
        assert_eq!(sh[0].output, Some(vec![32, 64]));
        assert_eq!(sh[2].output, Some(vec![64]));
        assert!(sh.iter().all(|x| x.issues.iter().all(|(e, _)| !e)), "{sh:?}");
        let sh = infer(&s(&["8x8x3", "8x8x3k3x3x4p1s1t1", "10"]), &s(&["1", "2", "3"]));
        assert!(sh[2].implicit_flatten);
        assert_eq!(sh[2].params, 8 * 8 * 4 * 10 + 10);
        let first_dense = infer(&s(&["16"]), &s(&["3"]));
        assert!(first_dense[0].issues.iter().any(|(e, m)| *e && m.contains("i<dims>")));
        let with_i = infer(&s(&["16i5"]), &s(&["3"]));
        assert_eq!(with_i[0].params, 5 * 16 + 16);
    }

    #[test]
    fn residuals() {
        let sh = infer(&s(&["1000x16x32", "h4", "r0", "r1"]), &s(&["12", "13", "16", "14"]));
        assert!(sh.iter().all(|x| x.issues.iter().all(|(e, _)| !e)), "{sh:?}");
        let bad = infer(&s(&["10i10", "4", "r0"]), &s(&["3", "3", "16"]));
        assert!(bad[2].issues.iter().any(|(e, _)| *e));
    }
}
