//! The libtorch layer DSL (`torch_model_spec`), its layer catalogue, shape
//! inference and parameter counting.
//!
//! Grammar: layers separated by `;` (newlines allowed), each
//! `name(key=value, key=value)`; parentheses may be empty or omitted; lists
//! and shapes use `x` (e.g. `shape=1x28x28`).

use indexmap::IndexMap;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Category {
    Linear,
    Convolution,
    Pooling,
    Normalization,
    Dropout,
    Reshape,
    Embedding,
    Recurrent,
    Attention,
    Activation,
}

impl Category {
    pub const ALL: [Category; 10] = [
        Category::Linear,
        Category::Convolution,
        Category::Pooling,
        Category::Normalization,
        Category::Dropout,
        Category::Reshape,
        Category::Embedding,
        Category::Recurrent,
        Category::Attention,
        Category::Activation,
    ];

    pub fn label(self) -> &'static str {
        match self {
            Category::Linear => "Linear",
            Category::Convolution => "Convolution",
            Category::Pooling => "Pooling",
            Category::Normalization => "Normalization",
            Category::Dropout => "Dropout",
            Category::Reshape => "Reshape",
            Category::Embedding => "Embedding",
            Category::Recurrent => "Recurrent",
            Category::Attention => "Attention & Transformers",
            Category::Activation => "Activations",
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Kind {
    Int,
    Float,
    Bool,
    Shape,
    Choice(&'static [&'static str]),
}

#[derive(Clone, Copy, Debug)]
pub struct Param {
    pub key: &'static str,
    /// `None` = required.
    pub default: Option<&'static str>,
    pub kind: Kind,
    pub help: &'static str,
}

#[derive(Clone, Copy, Debug)]
pub struct LayerDef {
    pub name: &'static str,
    pub category: Category,
    pub params: &'static [Param],
    pub help: &'static str,
}

const fn req(key: &'static str, kind: Kind, help: &'static str) -> Param {
    Param { key, default: None, kind, help }
}
const fn opt(key: &'static str, default: &'static str, kind: Kind, help: &'static str) -> Param {
    Param { key, default: Some(default), kind, help }
}

use Kind::*;

const CONV: &[Param] = &[
    req("in", Int, "input channels"),
    req("out", Int, "output channels"),
    req("k", Shape, "kernel size (n or AxB)"),
    opt("stride", "1", Shape, "stride"),
    opt("padding", "0", Shape, "zero padding"),
    opt("dilation", "1", Shape, "dilation"),
    opt("groups", "1", Int, "groups"),
    opt("bias", "1", Bool, "learn a bias"),
];
const CONVT: &[Param] = &[
    req("in", Int, "input channels"),
    req("out", Int, "output channels"),
    req("k", Shape, "kernel size"),
    opt("stride", "1", Shape, "stride"),
    opt("padding", "0", Shape, "padding"),
    opt("output_padding", "0", Shape, "extra size added to one side of the output"),
];
const POOL: &[Param] =
    &[req("k", Shape, "window size"), opt("stride", "", Shape, "stride (defaults to k)"), opt("padding", "0", Shape, "padding")];
const APOOL: &[Param] = &[req("out", Shape, "output size")];
const BN: &[Param] = &[
    req("features", Int, "channels / features"),
    opt("eps", "1e-5", Float, "numerical epsilon"),
    opt("momentum", "0.1", Float, "running stats momentum"),
];
const IN: &[Param] = &[req("features", Int, "channels")];
const P: &[Param] = &[opt("p", "0.5", Float, "drop probability")];
const RNN_KEYS: &[Param] = &[
    req("in", Int, "input features"),
    req("hidden", Int, "hidden size"),
    opt("layers", "1", Int, "stacked layers"),
    opt("bidirectional", "0", Bool, "bidirectional"),
    opt("dropout", "0", Float, "dropout between layers"),
    opt("out", "seq", Choice(&["seq", "last"]), "return the whole sequence or the last step"),
];
const RNN_PLAIN: &[Param] = &[
    req("in", Int, "input features"),
    req("hidden", Int, "hidden size"),
    opt("layers", "1", Int, "stacked layers"),
    opt("bidirectional", "0", Bool, "bidirectional"),
    opt("dropout", "0", Float, "dropout between layers"),
    opt("out", "seq", Choice(&["seq", "last"]), "return the whole sequence or the last step"),
    opt("nonlinearity", "tanh", Choice(&["tanh", "relu"]), "cell nonlinearity"),
];
const DIM1: &[Param] = &[opt("dim", "1", Int, "dimension (incl. batch dim)")];
const NONE: &[Param] = &[];

pub const CATALOG: &[LayerDef] = &[
    // Linear
    LayerDef {
        name: "linear",
        category: Category::Linear,
        params: &[req("in", Int, "input features"), req("out", Int, "output features"), opt("bias", "1", Bool, "learn a bias")],
        help: "Fully connected layer y = xWᵀ + b",
    },
    LayerDef {
        name: "bilinear",
        category: Category::Linear,
        params: &[req("in1", Int, "first input features"), req("in2", Int, "second input features"), req("out", Int, "output features")],
        help: "Bilinear transform x1ᵀ A x2 + b",
    },
    // Convolution
    LayerDef { name: "conv1d", category: Category::Convolution, params: CONV, help: "1-D convolution over [C, L]" },
    LayerDef { name: "conv2d", category: Category::Convolution, params: CONV, help: "2-D convolution over [C, H, W]" },
    LayerDef { name: "conv3d", category: Category::Convolution, params: CONV, help: "3-D convolution over [C, D, H, W]" },
    LayerDef { name: "conv_transpose1d", category: Category::Convolution, params: CONVT, help: "1-D transposed convolution" },
    LayerDef { name: "conv_transpose2d", category: Category::Convolution, params: CONVT, help: "2-D transposed convolution" },
    // Pooling
    LayerDef { name: "maxpool1d", category: Category::Pooling, params: POOL, help: "1-D max pooling" },
    LayerDef { name: "maxpool2d", category: Category::Pooling, params: POOL, help: "2-D max pooling" },
    LayerDef { name: "maxpool3d", category: Category::Pooling, params: POOL, help: "3-D max pooling" },
    LayerDef { name: "avgpool1d", category: Category::Pooling, params: POOL, help: "1-D average pooling" },
    LayerDef { name: "avgpool2d", category: Category::Pooling, params: POOL, help: "2-D average pooling" },
    LayerDef { name: "avgpool3d", category: Category::Pooling, params: POOL, help: "3-D average pooling" },
    LayerDef { name: "adaptive_avgpool1d", category: Category::Pooling, params: APOOL, help: "Adaptive average pooling to a fixed length" },
    LayerDef { name: "adaptive_avgpool2d", category: Category::Pooling, params: APOOL, help: "Adaptive average pooling to a fixed HxW" },
    LayerDef { name: "adaptive_maxpool1d", category: Category::Pooling, params: APOOL, help: "Adaptive max pooling to a fixed length" },
    LayerDef { name: "adaptive_maxpool2d", category: Category::Pooling, params: APOOL, help: "Adaptive max pooling to a fixed HxW" },
    // Normalization
    LayerDef { name: "batchnorm1d", category: Category::Normalization, params: BN, help: "Batch normalisation over [C] or [C, L]" },
    LayerDef { name: "batchnorm2d", category: Category::Normalization, params: BN, help: "Batch normalisation over [C, H, W]" },
    LayerDef { name: "batchnorm3d", category: Category::Normalization, params: BN, help: "Batch normalisation over [C, D, H, W]" },
    LayerDef {
        name: "layernorm",
        category: Category::Normalization,
        params: &[req("shape", Shape, "normalised trailing shape"), opt("eps", "1e-5", Float, "epsilon")],
        help: "Layer normalisation over trailing dims",
    },
    LayerDef {
        name: "groupnorm",
        category: Category::Normalization,
        params: &[req("groups", Int, "number of groups"), req("channels", Int, "channels")],
        help: "Group normalisation",
    },
    LayerDef { name: "instancenorm1d", category: Category::Normalization, params: IN, help: "Instance normalisation (1-D)" },
    LayerDef { name: "instancenorm2d", category: Category::Normalization, params: IN, help: "Instance normalisation (2-D)" },
    // Dropout
    LayerDef { name: "dropout", category: Category::Dropout, params: P, help: "Randomly zeroes elements" },
    LayerDef { name: "dropout2d", category: Category::Dropout, params: P, help: "Randomly zeroes whole channels" },
    LayerDef { name: "alpha_dropout", category: Category::Dropout, params: P, help: "Dropout that keeps SELU self-normalisation" },
    // Reshape
    LayerDef {
        name: "flatten",
        category: Category::Reshape,
        params: &[opt("start", "1", Int, "first dim (incl. batch)"), opt("end", "-1", Int, "last dim")],
        help: "Flattens a range of dims",
    },
    LayerDef {
        name: "unflatten",
        category: Category::Reshape,
        params: &[req("dim", Int, "dim to expand (incl. batch)"), req("shape", Shape, "new shape")],
        help: "Expands one dim into a shape",
    },
    LayerDef {
        name: "reshape",
        category: Category::Reshape,
        params: &[req("shape", Shape, "target shape (batch dim kept)")],
        help: "Reshapes each sample",
    },
    LayerDef {
        name: "permute",
        category: Category::Reshape,
        params: &[req("dims", Shape, "permutation incl. batch, e.g. 0x2x1")],
        help: "Permutes dims",
    },
    // Embedding
    LayerDef {
        name: "embedding",
        category: Category::Embedding,
        params: &[
            req("num", Int, "vocabulary size"),
            req("dim", Int, "embedding size"),
            opt("padding_idx", "-1", Int, "padding index (-1 = none)"),
        ],
        help: "Lookup table of token embeddings",
    },
    // Recurrent
    LayerDef { name: "lstm", category: Category::Recurrent, params: RNN_KEYS, help: "Long short-term memory (batch_first)" },
    LayerDef { name: "gru", category: Category::Recurrent, params: RNN_KEYS, help: "Gated recurrent unit (batch_first)" },
    LayerDef { name: "rnn", category: Category::Recurrent, params: RNN_PLAIN, help: "Elman RNN (batch_first)" },
    // Attention
    LayerDef {
        name: "multihead_attention",
        category: Category::Attention,
        params: &[req("dim", Int, "embedding dim"), req("heads", Int, "attention heads"), opt("dropout", "0", Float, "attention dropout")],
        help: "Multi-head self-attention (batch_first)",
    },
    LayerDef {
        name: "positional_encoding",
        category: Category::Attention,
        params: &[
            req("dim", Int, "model dim"),
            opt("max_len", "5000", Int, "maximum sequence length"),
            opt("dropout", "0", Float, "dropout"),
        ],
        help: "Sinusoidal positional encoding",
    },
    LayerDef {
        name: "transformer_encoder",
        category: Category::Attention,
        params: &[
            req("d_model", Int, "model dim"),
            req("nhead", Int, "attention heads"),
            opt("ff", "2048", Int, "feed-forward dim"),
            opt("layers", "1", Int, "encoder layers"),
            opt("dropout", "0.1", Float, "dropout"),
            opt("activation", "relu", Choice(&["relu", "gelu"]), "feed-forward activation"),
            opt("norm_first", "0", Bool, "pre-norm"),
        ],
        help: "Stack of Transformer encoder layers (batch_first)",
    },
    LayerDef {
        name: "seq_pool",
        category: Category::Attention,
        params: &[
            opt("mode", "mean", Choice(&["mean", "max", "last", "first", "sum"]), "reduction"),
            opt("dim", "1", Int, "sequence dim (incl. batch)"),
        ],
        help: "Reduces the sequence dimension",
    },
    // Activations
    LayerDef { name: "relu", category: Category::Activation, params: NONE, help: "max(0, x)" },
    LayerDef { name: "relu6", category: Category::Activation, params: NONE, help: "min(max(0, x), 6)" },
    LayerDef {
        name: "leaky_relu",
        category: Category::Activation,
        params: &[opt("slope", "0.01", Float, "negative slope")],
        help: "Leaky ReLU",
    },
    LayerDef {
        name: "prelu",
        category: Category::Activation,
        params: &[opt("params", "1", Int, "learnable slopes")],
        help: "Parametric ReLU",
    },
    LayerDef { name: "elu", category: Category::Activation, params: &[opt("alpha", "1", Float, "alpha")], help: "Exponential linear unit" },
    LayerDef { name: "selu", category: Category::Activation, params: NONE, help: "Scaled ELU" },
    LayerDef {
        name: "celu",
        category: Category::Activation,
        params: &[opt("alpha", "1", Float, "alpha")],
        help: "Continuously differentiable ELU",
    },
    LayerDef {
        name: "gelu",
        category: Category::Activation,
        params: &[opt("approx", "none", Choice(&["none", "tanh"]), "approximation")],
        help: "Gaussian error linear unit",
    },
    LayerDef { name: "silu", category: Category::Activation, params: NONE, help: "x·sigmoid(x) (swish)" },
    LayerDef { name: "mish", category: Category::Activation, params: NONE, help: "x·tanh(softplus(x))" },
    LayerDef { name: "sigmoid", category: Category::Activation, params: NONE, help: "Logistic sigmoid" },
    LayerDef { name: "tanh", category: Category::Activation, params: NONE, help: "Hyperbolic tangent" },
    LayerDef {
        name: "hardtanh",
        category: Category::Activation,
        params: &[opt("min", "-1", Float, "min"), opt("max", "1", Float, "max")],
        help: "Clamped linear",
    },
    LayerDef { name: "hardswish", category: Category::Activation, params: NONE, help: "Hard swish" },
    LayerDef { name: "hardsigmoid", category: Category::Activation, params: NONE, help: "Hard sigmoid" },
    LayerDef { name: "softplus", category: Category::Activation, params: &[opt("beta", "1", Float, "beta")], help: "Smooth ReLU" },
    LayerDef { name: "softsign", category: Category::Activation, params: NONE, help: "x / (1 + |x|)" },
    LayerDef { name: "tanhshrink", category: Category::Activation, params: NONE, help: "x − tanh(x)" },
    LayerDef { name: "softmax", category: Category::Activation, params: DIM1, help: "Softmax over a dim" },
    LayerDef { name: "log_softmax", category: Category::Activation, params: DIM1, help: "Log-softmax over a dim (pair with nll loss)" },
    LayerDef { name: "identity", category: Category::Activation, params: NONE, help: "Pass-through" },
];

pub fn find(name: &str) -> Option<&'static LayerDef> {
    CATALOG.iter().find(|d| d.name == name)
}

/// One parsed layer.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct TorchLayer {
    pub name: String,
    pub params: IndexMap<String, String>,
}

impl TorchLayer {
    /// A layer with all required keys present (empty) and no optional keys.
    pub fn new(name: &str) -> TorchLayer {
        let mut params = IndexMap::new();
        if let Some(d) = find(name) {
            for p in d.params.iter().filter(|p| p.default.is_none()) {
                params.insert(p.key.to_string(), String::new());
            }
        }
        TorchLayer { name: name.to_string(), params }
    }

    pub fn def(&self) -> Option<&'static LayerDef> {
        find(&self.name)
    }

    /// Value with catalogue default.
    pub fn get(&self, key: &str) -> Option<String> {
        if let Some(v) = self.params.get(key) {
            if !v.trim().is_empty() {
                return Some(v.trim().to_string());
            }
        }
        self.def()?.params.iter().find(|p| p.key == key).and_then(|p| p.default).filter(|d| !d.is_empty()).map(str::to_string)
    }

    pub fn int(&self, key: &str) -> Option<i64> {
        self.get(key)?.parse().ok()
    }

    pub fn shape(&self, key: &str) -> Option<Vec<i64>> {
        parse_shape(&self.get(key)?)
    }

    pub fn flag(&self, key: &str) -> bool {
        matches!(self.get(key).as_deref(), Some("1") | Some("true") | Some("True"))
    }

    pub fn format(&self) -> String {
        let args: Vec<String> =
            self.params.iter().filter(|(_, v)| !v.trim().is_empty()).map(|(k, v)| format!("{k}={}", v.trim())).collect();
        format!("{}({})", self.name, args.join(","))
    }
}

pub fn parse_shape(s: &str) -> Option<Vec<i64>> {
    let s = s.trim().trim_start_matches('[').trim_end_matches(']');
    if s.is_empty() {
        return None;
    }
    s.split(['x', ',']).map(|p| p.trim().parse::<i64>().ok()).collect()
}

pub fn format_shape(v: &[i64]) -> String {
    v.iter().map(|n| n.to_string()).collect::<Vec<_>>().join("x")
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ParseError {
    pub index: usize,
    pub message: String,
}

impl std::fmt::Display for ParseError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "layer {}: {}", self.index + 1, self.message)
    }
}

/// Cursor over the spec text with line / column tracking (mirror of
/// `SpecCursor` in `src_cpp/torchBridge/TorchModelSpec.cpp`).
struct Cursor<'a> {
    chars: std::iter::Peekable<std::str::Chars<'a>>,
    line: usize,
    column: usize,
}

impl<'a> Cursor<'a> {
    fn new(text: &'a str) -> Cursor<'a> {
        Cursor { chars: text.chars().peekable(), line: 1, column: 1 }
    }

    fn peek(&mut self) -> Option<char> {
        self.chars.peek().copied()
    }

    fn get(&mut self) -> Option<char> {
        let c = self.chars.next()?;
        if c == '\n' {
            self.line += 1;
            self.column = 1;
        } else {
            self.column += 1;
        }
        Some(c)
    }

    /// Whitespace and `#` comments (to the end of the line).
    fn skip_blank(&mut self) {
        while let Some(c) = self.peek() {
            if c.is_whitespace() {
                self.get();
            } else if c == '#' {
                while self.peek().is_some_and(|c| c != '\n') {
                    self.get();
                }
            } else {
                break;
            }
        }
    }

    fn read_ident(&mut self) -> String {
        let mut s = String::new();
        while let Some(c) = self.peek().filter(|c| c.is_ascii_alphanumeric() || *c == '_') {
            s.push(c);
            self.get();
        }
        s
    }

    fn describe(&mut self) -> String {
        match self.peek() {
            None => "end of spec".into(),
            Some(c) => format!("'{c}'"),
        }
    }

    fn err(&mut self, index: usize, message: String) -> ParseError {
        ParseError { index, message: format!("line {}, column {}: {message}", self.line, self.column) }
    }
}

fn ident_start(c: Option<char>) -> bool {
    c.is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
}

/// `arg := key '=' value` (keys lower-cased, values end at `, ) ; ( = #` or a newline).
fn parse_arg(cur: &mut Cursor, index: usize, layer: &mut TorchLayer) -> Result<(), ParseError> {
    cur.skip_blank();
    let (key_line, key_col) = (cur.line, cur.column);
    if !ident_start(cur.peek()) {
        let found = cur.describe();
        return Err(cur.err(index, format!("expected a key (e.g. in=4) in {}(...), found {found}", layer.name)));
    }
    let key = cur.read_ident().to_ascii_lowercase();
    cur.skip_blank();
    if cur.peek() != Some('=') {
        let found = cur.describe();
        return Err(cur.err(index, format!("expected '=' after key '{key}' of layer '{}', found {found}", layer.name)));
    }
    cur.get();
    cur.skip_blank();
    let (value_line, value_col) = (cur.line, cur.column);
    let mut value = String::new();
    while let Some(c) = cur.peek().filter(|c| !matches!(c, ',' | ')' | ';' | '(' | '=' | '#' | '\n')) {
        value.push(c);
        cur.get();
    }
    let value = value.trim().to_string();
    let at = |line: usize, col: usize, m: String| ParseError { index, message: format!("line {line}, column {col}: {m}") };
    if value.is_empty() {
        return Err(at(value_line, value_col, format!("missing value for key '{key}' of layer '{}'", layer.name)));
    }
    if layer.params.contains_key(&key) {
        return Err(at(key_line, key_col, format!("duplicate key '{key}' in layer '{}'", layer.name)));
    }
    layer.params.insert(key, value);
    Ok(())
}

/// `layer := name [ '(' args ')' ]`
fn parse_layer(cur: &mut Cursor, index: usize) -> Result<TorchLayer, ParseError> {
    if !ident_start(cur.peek()) {
        let found = cur.describe();
        return Err(cur.err(index, format!("expected a layer name (e.g. linear), found {found}")));
    }
    let mut layer = TorchLayer { name: cur.read_ident().to_ascii_lowercase(), params: IndexMap::new() };
    cur.skip_blank();
    if cur.peek() != Some('(') {
        return Ok(layer);
    }
    cur.get();
    cur.skip_blank();
    if cur.peek() == Some(')') {
        cur.get();
        return Ok(layer);
    }
    loop {
        parse_arg(cur, index, &mut layer)?;
        cur.skip_blank();
        match cur.peek() {
            Some(',') => {
                cur.get();
            }
            Some(')') => {
                cur.get();
                return Ok(layer);
            }
            _ => {
                let found = cur.describe();
                return Err(cur.err(index, format!("expected ',' or ')' in layer '{}', found {found}", layer.name)));
            }
        }
    }
}

/// Parse a spec string with the grammar of the libtorch bridge
/// (`parse_model_spec` in `TorchModelSpec.cpp`): `#` comments, layers
/// separated by `;` or a newline, arguments may span lines, layer names and
/// keys are case-insensitive (lower-cased), duplicate keys and empty values
/// are errors. An empty (or comment-only) spec gives no layers; the bridge
/// refuses it, which validation reports separately.
pub fn parse(spec: &str) -> Result<Vec<TorchLayer>, ParseError> {
    let mut out: Vec<TorchLayer> = Vec::new();
    let mut cur = Cursor::new(spec);
    cur.skip_blank();
    while cur.peek().is_some() {
        if cur.peek() == Some(';') {
            cur.get();
            cur.skip_blank();
            continue;
        }
        let layer = parse_layer(&mut cur, out.len())?;
        out.push(layer);
        let end_line = cur.line;
        cur.skip_blank();
        if cur.peek().is_none() {
            break;
        }
        if cur.peek() != Some(';') && cur.line > end_line && ident_start(cur.peek()) {
            continue; // a newline also separates layers
        }
        if cur.peek() != Some(';') {
            let found = cur.describe();
            let name = out.last().map(|l| l.name.clone()).unwrap_or_default();
            return Err(cur.err(out.len() - 1, format!("expected ';' between layers after '{name}', found {found}")));
        }
        cur.get();
        cur.skip_blank();
    }
    Ok(out)
}

/// Format layers as a single-line spec (`; ` separated).
pub fn format(layers: &[TorchLayer]) -> String {
    layers.iter().map(TorchLayer::format).collect::<Vec<_>>().join("; ")
}

/// Format layers one per line (for the code view).
pub fn format_multiline(layers: &[TorchLayer]) -> String {
    layers.iter().map(TorchLayer::format).collect::<Vec<_>>().join(";\n")
}

/// Result of shape inference for one layer.
#[derive(Clone, Debug, PartialEq, Eq, Default)]
pub struct LayerShape {
    /// Output shape without the batch dimension (`None` = unknown).
    pub output: Option<Vec<i64>>,
    pub params: u64,
    pub issues: Vec<String>,
}

fn out_len(l: i64, k: i64, s: i64, p: i64, d: i64) -> i64 {
    (l + 2 * p - d * (k - 1) - 1) / s.max(1) + 1
}

fn pick(v: &Option<Vec<i64>>, i: usize, default: i64) -> i64 {
    match v {
        Some(x) if !x.is_empty() => *x.get(i).unwrap_or(&x[0]),
        _ => default,
    }
}

/// Infer each layer's output shape from the per-sample input shape.
pub fn infer(layers: &[TorchLayer], input: &[i64]) -> Vec<LayerShape> {
    let mut cur: Option<Vec<i64>> = if input.is_empty() { None } else { Some(input.to_vec()) };
    let mut out = Vec::with_capacity(layers.len());
    for layer in layers {
        let mut r = LayerShape::default();
        let Some(def) = layer.def() else {
            r.issues.push(format!("unknown layer '{}'", layer.name));
            cur = None;
            out.push(r);
            continue;
        };
        for p in def.params.iter().filter(|p| p.default.is_none()) {
            if layer.get(p.key).is_none() {
                r.issues.push(format!("missing required '{}'", p.key));
            }
        }
        for k in layer.params.keys() {
            if !def.params.iter().any(|p| p.key == k) {
                r.issues.push(format!("unknown key '{k}'"));
            }
        }
        let shape = cur.clone();
        let mut check = |what: &str, expected: Option<i64>, got: Option<i64>| {
            if let (Some(e), Some(g)) = (expected, got) {
                if e != g {
                    r.issues.push(format!("{what}={e} but incoming is {g}"));
                }
            }
        };
        let last = shape.as_ref().and_then(|s| s.last().copied());
        let first = shape.as_ref().and_then(|s| s.first().copied());
        let name = layer.name.as_str();
        let next: Option<Vec<i64>> = match name {
            "linear" => {
                check("in", layer.int("in"), last);
                let (i, o) = (layer.int("in").or(last).unwrap_or(0), layer.int("out").unwrap_or(0));
                r.params = (i * o + if layer.flag("bias") { o } else { 0 }) as u64;
                shape.map(|mut s| {
                    if let Some(l) = s.last_mut() {
                        *l = o;
                    }
                    s
                })
            }
            "bilinear" => {
                let (a, b, o) = (layer.int("in1").unwrap_or(0), layer.int("in2").unwrap_or(0), layer.int("out").unwrap_or(0));
                r.params = (a * b * o + o) as u64;
                shape.map(|mut s| {
                    if let Some(l) = s.last_mut() {
                        *l = o;
                    }
                    s
                })
            }
            n if n.starts_with("conv") => {
                let transpose = n.starts_with("conv_transpose");
                let nd = n.chars().rev().nth(1).and_then(|c| c.to_digit(10)).unwrap_or(2) as usize;
                check("in", layer.int("in"), first);
                let (cin, cout) = (layer.int("in").or(first).unwrap_or(0), layer.int("out").unwrap_or(0));
                let k = layer.shape("k");
                let groups = layer.int("groups").unwrap_or(1).max(1);
                let kprod: i64 = (0..nd).map(|i| pick(&k, i, 1)).product();
                r.params = (cout * (cin / groups) * kprod + if transpose || layer.flag("bias") { cout } else { 0 }) as u64;
                match shape {
                    Some(s) if s.len() == nd + 1 => {
                        let (st, pd, dl, op) =
                            (layer.shape("stride"), layer.shape("padding"), layer.shape("dilation"), layer.shape("output_padding"));
                        let mut o = vec![cout];
                        for i in 0..nd {
                            let l = s[i + 1];
                            let (kk, ss, pp, dd) = (pick(&k, i, 1), pick(&st, i, 1), pick(&pd, i, 0), pick(&dl, i, 1));
                            o.push(if transpose {
                                (l - 1) * ss - 2 * pp + dd * (kk - 1) + pick(&op, i, 0) + 1
                            } else {
                                out_len(l, kk, ss, pp, dd)
                            });
                        }
                        Some(o)
                    }
                    Some(s) => {
                        r.issues.push(format!("expects {} dims [C, …], got {}", nd + 1, format_shape(&s)));
                        None
                    }
                    None => None,
                }
            }
            n if n.starts_with("adaptive_") => {
                let nd = if n.ends_with("1d") { 1 } else { 2 };
                let o = layer.shape("out");
                shape.map(|s| {
                    let mut v = vec![s[0]];
                    v.extend((0..nd).map(|i| pick(&o, i, 1)));
                    v
                })
            }
            n if n.starts_with("maxpool") || n.starts_with("avgpool") => {
                let nd = n.chars().rev().nth(1).and_then(|c| c.to_digit(10)).unwrap_or(2) as usize;
                let k = layer.shape("k");
                let st = layer.shape("stride").or_else(|| k.clone());
                let pd = layer.shape("padding");
                match shape {
                    Some(s) if s.len() == nd + 1 => {
                        let mut o = vec![s[0]];
                        for i in 0..nd {
                            o.push(out_len(s[i + 1], pick(&k, i, 1), pick(&st, i, 1), pick(&pd, i, 0), 1));
                        }
                        Some(o)
                    }
                    Some(s) => {
                        r.issues.push(format!("expects {} dims [C, …], got {}", nd + 1, format_shape(&s)));
                        None
                    }
                    None => None,
                }
            }
            "batchnorm1d" | "batchnorm2d" | "batchnorm3d" | "instancenorm1d" | "instancenorm2d" => {
                check("features", layer.int("features"), first);
                let f = layer.int("features").or(first).unwrap_or(0);
                r.params = if name.starts_with("batch") { 2 * f as u64 } else { 0 };
                shape
            }
            "layernorm" => {
                let sh = layer.shape("shape");
                if let (Some(sh), Some(s)) = (&sh, &shape) {
                    if s.len() < sh.len() || s[s.len() - sh.len()..] != sh[..] {
                        r.issues.push(format!("shape={} does not match trailing dims of {}", format_shape(sh), format_shape(s)));
                    }
                }
                r.params = 2 * sh.map(|v| v.iter().product::<i64>()).unwrap_or(0) as u64;
                shape
            }
            "groupnorm" => {
                check("channels", layer.int("channels"), first);
                r.params = 2 * layer.int("channels").unwrap_or(0) as u64;
                shape
            }
            "flatten" => shape.map(|s| {
                let full = s.len() as i64 + 1; // incl. batch
                let norm = |d: i64| if d < 0 { full + d } else { d };
                let (a, b) = (
                    norm(layer.int("start").unwrap_or(1)).max(1) as usize - 1,
                    (norm(layer.int("end").unwrap_or(-1)) as usize).saturating_sub(1),
                );
                if a >= s.len() || b < a {
                    return s;
                }
                let mut v: Vec<i64> = s[..a].to_vec();
                v.push(s[a..=b.min(s.len() - 1)].iter().product());
                v.extend_from_slice(&s[(b + 1).min(s.len())..]);
                v
            }),
            "unflatten" => match (shape, layer.int("dim"), layer.shape("shape")) {
                (Some(s), Some(d), Some(sh)) if d >= 1 && (d as usize) <= s.len() => {
                    let i = d as usize - 1;
                    if sh.iter().product::<i64>() != s[i] {
                        r.issues.push(format!("cannot unflatten {} into {}", s[i], format_shape(&sh)));
                    }
                    let mut v = s[..i].to_vec();
                    v.extend(sh);
                    v.extend_from_slice(&s[i + 1..]);
                    Some(v)
                }
                _ => None,
            },
            "reshape" => {
                let sh = layer.shape("shape");
                if let (Some(sh), Some(s)) = (&sh, &shape) {
                    let (a, b): (i64, i64) = (sh.iter().product(), s.iter().product());
                    if !sh.contains(&-1) && a != b {
                        r.issues.push(format!("cannot reshape {} elements into {}", b, format_shape(sh)));
                    }
                }
                sh
            }
            "permute" => match (shape, layer.shape("dims")) {
                (Some(s), Some(d)) if d.len() == s.len() + 1 => {
                    let full: Vec<i64> = std::iter::once(-1).chain(s.iter().copied()).collect();
                    Some(d.iter().skip(1).map(|&i| *full.get(i as usize).unwrap_or(&0)).collect())
                }
                (Some(s), Some(_)) => {
                    r.issues.push(format!("dims must have {} entries (incl. batch)", s.len() + 1));
                    None
                }
                _ => None,
            },
            "embedding" => {
                let (n, d) = (layer.int("num").unwrap_or(0), layer.int("dim").unwrap_or(0));
                r.params = (n * d) as u64;
                shape.map(|mut s| {
                    s.push(d);
                    s
                })
            }
            "lstm" | "gru" | "rnn" => {
                check("in", layer.int("in"), last);
                let (i, h) = (layer.int("in").or(last).unwrap_or(0), layer.int("hidden").unwrap_or(0));
                let dirs = if layer.flag("bidirectional") { 2 } else { 1 };
                let gates = match name {
                    "lstm" => 4,
                    "gru" => 3,
                    _ => 1,
                };
                let nl = layer.int("layers").unwrap_or(1).max(1);
                let mut p = 0;
                for l in 0..nl {
                    let inp = if l == 0 { i } else { h * dirs };
                    p += dirs * gates * (inp * h + h * h + 2 * h);
                }
                r.params = p as u64;
                let last_only = layer.get("out").as_deref() == Some("last");
                shape.map(|s| {
                    if last_only {
                        vec![h * dirs]
                    } else {
                        let mut v = s[..s.len().saturating_sub(1)].to_vec();
                        v.push(h * dirs);
                        v
                    }
                })
            }
            "multihead_attention" => {
                check("dim", layer.int("dim"), last);
                let (d, hds) = (layer.int("dim").or(last).unwrap_or(0), layer.int("heads").unwrap_or(1));
                if hds > 0 && d % hds != 0 {
                    r.issues.push(format!("dim={d} is not divisible by heads={hds}"));
                }
                r.params = (4 * d * d + 4 * d) as u64;
                shape
            }
            "positional_encoding" => {
                check("dim", layer.int("dim"), last);
                shape
            }
            "transformer_encoder" => {
                check("d_model", layer.int("d_model"), last);
                let (d, hds, ff, nl) = (
                    layer.int("d_model").or(last).unwrap_or(0),
                    layer.int("nhead").unwrap_or(1),
                    layer.int("ff").unwrap_or(2048),
                    layer.int("layers").unwrap_or(1),
                );
                if hds > 0 && d % hds != 0 {
                    r.issues.push(format!("d_model={d} is not divisible by nhead={hds}"));
                }
                r.params = (nl * ((4 * d * d + 4 * d) + (d * ff + ff + ff * d + d) + 4 * d)) as u64;
                shape
            }
            "seq_pool" => shape.map(|s| {
                let i = (layer.int("dim").unwrap_or(1).max(1) - 1) as usize;
                let mut v = s.clone();
                if i < v.len() {
                    v.remove(i);
                }
                v
            }),
            "prelu" => {
                r.params = layer.int("params").unwrap_or(1) as u64;
                shape
            }
            _ => shape, // activations, dropout, identity keep the shape
        };
        if let Some(n) = &next {
            if n.iter().any(|d| *d <= 0) {
                r.issues.push(format!("non-positive output shape {}", format_shape(n)));
            }
        }
        r.output = next.clone();
        cur = next;
        out.push(r);
    }
    out
}

/// Fill the input-size keys (`in`, `features`, `d_model`, …) from the shape
/// flowing into each layer. Returns the number of keys changed.
pub fn autofill(layers: &mut [TorchLayer], input: &[i64]) -> usize {
    let mut changed = 0;
    let mut cur: Vec<i64> = input.to_vec();
    for i in 0..layers.len() {
        if !cur.is_empty() {
            let first = cur[0];
            let last = *cur.last().unwrap_or(&0);
            let l = &mut layers[i];
            let key_val: Option<(&str, i64)> = match l.name.as_str() {
                "linear" | "lstm" | "gru" | "rnn" => Some(("in", last)),
                n if n.starts_with("conv") => Some(("in", first)),
                "batchnorm1d" | "batchnorm2d" | "batchnorm3d" | "instancenorm1d" | "instancenorm2d" => Some(("features", first)),
                "groupnorm" => Some(("channels", first)),
                "multihead_attention" | "positional_encoding" => Some(("dim", last)),
                "transformer_encoder" => Some(("d_model", last)),
                "layernorm" if l.get("shape").is_none() => {
                    l.params.insert("shape".into(), last.to_string());
                    changed += 1;
                    None
                }
                _ => None,
            };
            if let Some((k, v)) = key_val {
                let s = v.to_string();
                if l.params.get(k) != Some(&s) {
                    l.params.insert(k.to_string(), s);
                    changed += 1;
                }
            }
        }
        let shapes = infer(&layers[i..=i], &cur);
        cur = shapes[0].output.clone().unwrap_or_default();
    }
    changed
}

/// Total parameter count of a spec for a given input.
pub fn total_params(layers: &[TorchLayer], input: &[i64]) -> u64 {
    infer(layers, input).iter().map(|s| s.params).sum()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parse_format_roundtrip() {
        let s = "conv2d(in=1,out=16,k=3,padding=1); relu(); maxpool2d(k=2); flatten(); linear(in=3136,out=10); log_softmax(dim=1)";
        let l = parse(s).unwrap();
        assert_eq!(l.len(), 6);
        assert_eq!(format(&l), s);
        assert_eq!(parse("relu()\nlinear(in=2, out=3)").unwrap()[1].params["out"], "3");
        // like the C++ parser: a bare name swallows the following blank lines, so a
        // newline after it does not separate layers
        assert!(parse("relu\nlinear(in=2, out=3)").is_err());
        assert!(parse("linear(in=2").is_err());
        assert!(parse("linear(in)").is_err());
    }

    /// Specs the libtorch bridge accepts (src_cpp/torchBridge/tests/torch_bridge_tests.cpp)
    /// parse here too, and specs it rejects are rejected.
    #[test]
    fn grammar_matches_the_cpp_parser() {
        let l = parse("# mlp\nLinear(IN=4, out=2); # hidden\n ReLU;").unwrap();
        assert_eq!(l.len(), 2);
        assert_eq!((l[0].name.as_str(), l[0].params["in"].as_str(), l[0].params["out"].as_str()), ("linear", "4", "2"));
        assert_eq!(l[1].name, "relu");
        let l = parse("linear(in=5,\n       out=3); relu()").unwrap();
        assert_eq!(l[0].params["out"], "3");
        let l = parse("linear(in=5,out=3) # first layer\nrelu()").unwrap();
        assert_eq!(l.len(), 2);
        assert_eq!(parse("relu();;linear(in=1,out=1)").unwrap().len(), 2);
        assert!(parse("  # only a comment\n").unwrap().is_empty());
        for bad in [
            "linear(in=5,in=7,out=3)",   // duplicate key
            "linear(in=5,out=3) relu()", // missing ';' on the same line
            "linear(in=,out=3)",         // empty value
            "linear(in=5 out=3)",        // missing ','
            "1linear(in=5)",             // bad name
            "linear(in=5,out=(3))",
        ] {
            let e = parse(bad).unwrap_err();
            assert!(e.message.starts_with("line "), "{bad}: {e}");
        }
        assert!(parse("linear(in=5,in=7,out=3)").unwrap_err().message.contains("duplicate key 'in'"));
    }

    #[test]
    fn mnist_cnn_shapes() {
        let l = parse("conv2d(in=1,out=16,k=3,padding=1); relu(); maxpool2d(k=2); flatten(); linear(in=3136,out=10); log_softmax(dim=1)")
            .unwrap();
        let s = infer(&l, &[1, 28, 28]);
        assert_eq!(s[0].output, Some(vec![16, 28, 28]));
        assert_eq!(s[2].output, Some(vec![16, 14, 14]));
        assert_eq!(s[3].output, Some(vec![3136]));
        assert_eq!(s[4].output, Some(vec![10]));
        assert!(s.iter().all(|x| x.issues.is_empty()), "{s:?}");
        assert_eq!(s[0].params, 16 * 9 + 16);
    }

    #[test]
    fn autofill_and_mismatch() {
        let mut l = parse("linear(in=1,out=8); relu(); linear(out=3)").unwrap();
        assert!(infer(&l, &[5])[0].issues.iter().any(|i| i.contains("in=1")));
        assert_eq!(autofill(&mut l, &[5]), 2);
        assert_eq!(l[0].params["in"], "5");
        assert_eq!(l[2].params["in"], "8");
        assert!(infer(&l, &[5]).iter().all(|x| x.issues.is_empty()));
    }

    #[test]
    fn sequence_models() {
        let l = parse("embedding(num=1000,dim=64); positional_encoding(dim=64); transformer_encoder(d_model=64,nhead=4,ff=128,layers=2); seq_pool(mode=mean); linear(in=64,out=2)").unwrap();
        let s = infer(&l, &[32]);
        assert_eq!(s[0].output, Some(vec![32, 64]));
        assert_eq!(s[3].output, Some(vec![64]));
        assert_eq!(s[4].output, Some(vec![2]));
        let l = parse("lstm(in=5,hidden=32,out=last); linear(in=32,out=1)").unwrap();
        assert_eq!(infer(&l, &[20, 5])[0].output, Some(vec![32]));
    }

    #[test]
    fn catalogue_is_consistent() {
        for d in CATALOG {
            assert!(d.name.chars().all(|c| c.is_ascii_lowercase() || c.is_ascii_digit() || c == '_'));
            let mut keys: Vec<_> = d.params.iter().map(|p| p.key).collect();
            keys.sort();
            keys.dedup();
            assert_eq!(keys.len(), d.params.len(), "duplicate key in {}", d.name);
        }
    }
}
