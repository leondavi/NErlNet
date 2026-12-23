//! Canonical enumerations mirrored from `src_py/autogen/*.py`.
//!
//! Every map is an ordered list of `(name, code)` pairs, exactly as the Python
//! `OrderedDict`s define them. Codes are strings because that is how they are
//! stored in Nerlnet JSON files and parsed by the Erlang runtime.

/// An ordered enumeration: `(display name, code)`.
pub type EnumMap = &'static [(&'static str, &'static str)];

pub const LAYER_TYPES: EnumMap = &[
    ("Default", "0"),
    ("Scaling", "1"),
    ("Conv", "2"),
    ("Perceptron", "3"),
    ("Pooling", "4"),
    ("Probabilistic", "5"),
    ("LSTM", "6"),
    ("Reccurrent", "7"),
    ("Unscaling", "8"),
    ("Flatten", "9"),
    ("Bounding", "10"),
    ("Activation", "11"),
    ("Embedding", "12"),
    ("MultiHeadAttention", "13"),
    ("LayerNorm", "14"),
    ("SequencePooling", "15"),
    ("Addition", "16"),
    ("TransformerEncoder", "17"),
    ("GroupedQueryAttention", "18"),
    ("Upsampling", "19"),
    ("Concatenation", "20"),
];

pub const PROBABILISTIC_FUNCTIONS: EnumMap = &[("Binary", "1"), ("Logistic", "2"), ("Competitive", "3"), ("Softmax", "4")];

pub const BOUNDING_METHODS: EnumMap = &[("none", "1"), ("bounding", "2")];

pub const FLATTEN_METHODS: EnumMap = &[("flatten", "0")];

pub const SCALING_METHODS: EnumMap = &[("none", "1"), ("MinMax", "2"), ("MeanStd", "3"), ("STD", "4"), ("Log", "5"), ("ImageMinMax", "6")];

pub const UNSCALING_METHODS: EnumMap = &[("none", "1"), ("MinMax", "2"), ("MeanStd", "3"), ("STD", "4"), ("Log", "5")];

pub const POOLING_METHODS: EnumMap = &[("none", "1"), ("Max", "2"), ("Avg", "3"), ("FirstToken", "4")];

pub const EMBEDDING_METHODS: EnumMap = &[("plain", "1"), ("positional", "2")];

pub const ATTENTION_MASKS: EnumMap = &[("none", "1"), ("causal", "2")];

pub const NORMALIZATION_METHODS: EnumMap = &[("LayerNorm", "1"), ("RMSNorm", "2")];

pub const ACTIVATION_FUNCTIONS: EnumMap = &[
    ("Threshold", "1"),
    ("Sign", "2"),
    ("Logistic", "3"),
    ("Tanh", "4"),
    ("Linear", "5"),
    ("ReLU", "6"),
    ("eLU", "7"),
    ("SeLU", "8"),
    ("Soft-plus", "9"),
    ("Soft-sign", "10"),
    ("Hard-sigmoid", "11"),
    ("GELU", "12"),
    ("GELU-Tanh", "13"),
    ("SiLU", "14"),
    ("LeakyReLU", "15"),
    ("Softmax", "16"),
];

/// Codes without an OpenNN 26 equivalent (mapped by the bridge with a warning).
pub fn is_legacy_function(layer_type_code: &str, function_code: &str) -> Option<&'static str> {
    let activation = matches!(layer_type_code, "2" | "3" | "6" | "7" | "11" | "17");
    match (activation, layer_type_code, function_code) {
        (true, _, "1") => Some("Threshold is legacy (mapped to Sigmoid)"),
        (true, _, "2") => Some("Sign is legacy (mapped to Tanh)"),
        (true, _, "7") => Some("eLU is legacy (mapped to SiLU)"),
        (true, _, "8") => Some("SeLU is legacy (mapped to SiLU)"),
        (true, _, "9") => Some("Soft-plus is legacy (mapped to SiLU)"),
        (true, _, "10") => Some("Soft-sign is legacy (mapped to Tanh)"),
        (true, _, "11") => Some("Hard-sigmoid is legacy (mapped to Sigmoid)"),
        (false, "5", "3") => Some("Competitive is legacy (mapped to Softmax)"),
        _ => None,
    }
}

/// `LayerTypeToFunctionalMap` from the Python definitions.
///
/// The Python map declares `Conv: None`, but both the Python NerlDesigner and
/// the OpenNN/libtorch bridges accept an activation code for convolution
/// layers, so `Conv` is mapped to the activation functions here.
pub fn layer_functions(layer_type_code: &str) -> Option<EnumMap> {
    match layer_type_code {
        "1" => Some(SCALING_METHODS),
        "2" | "3" | "6" | "7" | "11" | "17" => Some(ACTIVATION_FUNCTIONS),
        "4" | "15" => Some(POOLING_METHODS),
        "5" => Some(PROBABILISTIC_FUNCTIONS),
        "8" => Some(UNSCALING_METHODS),
        "9" => Some(FLATTEN_METHODS),
        "10" => Some(BOUNDING_METHODS),
        "12" => Some(EMBEDDING_METHODS),
        "13" => Some(ATTENTION_MASKS),
        "14" => Some(NORMALIZATION_METHODS),
        _ => None,
    }
}

/// The function code a fresh layer of the given type should start with.
pub fn default_layer_function(layer_type_code: &str) -> &'static str {
    match layer_type_code {
        "1" | "8" => "1",
        "2" | "3" | "11" => "6",
        "6" | "7" => "4",
        "17" => "12",
        "4" => "2",
        "15" => "3",
        "5" => "4",
        "9" => "0",
        "10" | "12" | "13" | "14" => "1",
        _ => "1",
    }
}

pub const MODEL_TYPES: EnumMap = &[
    ("nn", "0"),
    ("approximation", "1"),
    ("classification", "2"),
    ("forecasting", "3"),
    ("image_classification", "4"),
    ("text_classification", "5"),
    ("text_generation", "6"),
    ("auto_association", "7"),
    ("autoencoder", "8"),
    ("ae_classifier", "9"),
];

pub const OPTIMIZERS: EnumMap = &[("GD", "0"), ("CGD", "1"), ("SGD", "2"), ("QuasiNeuton", "3"), ("LVM", "4"), ("ADAM", "5")];

pub const LOSS_METHODS: EnumMap =
    &[("SSE", "1"), ("MSE", "2"), ("NSE", "3"), ("MinkowskiE", "4"), ("WSE", "5"), ("CEE", "6"), ("MAE", "7"), ("CEE3D", "8")];

pub const DISTRIBUTED_SYSTEM_TYPES: EnumMap = &[
    ("none", "0"),
    ("FedClientAvg", "1"),
    ("FedServerAvg", "2"),
    ("FedClientWeightedAvgClassification", "3"),
    ("FedServerWeightedAvgClassification", "4"),
    ("FedClientAE", "5"),
    ("FedServerAE", "6"),
    ("tiles", "7"),
];

/// Infrastructure types (documentation form). `opennn` and `wolfengine` are
/// legacy: their workers are imported and converted to libtorch.
pub const INFRA_TYPES: EnumMap = &[("opennn", "0"), ("wolfengine", "1"), ("torch", "2"), ("onnx", "3")];

/// libtorch workers are written with the literal `infraType: "torch"`
/// (`jsonParser:maybe_add_torch_metadata/4`); code `"2"` is accepted on import.
pub const INFRA_TORCH: &str = "torch";
pub const INFRA_TORCH_CODE: &str = "2";

/// ONNX Runtime workers are written with `infraType: "onnx"`; `"3"` is accepted.
pub const INFRA_ONNX: &str = "onnx";
pub const INFRA_ONNX_CODE: &str = "3";

/// Backends offered by the UI (the value written to JSON).
pub const INFRA_OPTIONS: EnumMap = &[("torch", INFRA_TORCH), ("onnx", INFRA_ONNX)];

/// Every infra value the model understands (legacy included).
pub const INFRA_ALL: EnumMap = &[("opennn (legacy)", "0"), ("wolfengine (legacy)", "1"), ("torch", INFRA_TORCH), ("onnx", INFRA_ONNX)];

pub const ONNX_EXECUTION_PROVIDERS: &[&str] = &["auto", "cpu", "coreml", "cuda", "tensorrt"];
pub const ONNX_GRAPH_OPTIMIZATION: &[&str] = &["all", "extended", "basic", "disabled"];
pub const ONNX_TRAINING_ARTIFACTS: &[(&str, &str)] = &[
    ("training_model", "Training graph (training_model.onnx)"),
    ("eval_model", "Evaluation graph (eval_model.onnx)"),
    ("optimizer_model", "Optimizer graph (optimizer_model.onnx)"),
    ("checkpoint", "Initial checkpoint (checkpoint)"),
];

/// Known `train_params` keys of ONNX workers: (key, help, default).
pub const ONNX_TRAIN_PARAMS: &[(&str, &str, &str)] = &[
    ("execution_provider", "auto | cpu | coreml | cuda | tensorrt", "auto"),
    ("intra_op_threads", "Threads inside an operator (0 = runtime default)", "0"),
    ("inter_op_threads", "Threads across operators (0 = runtime default)", "0"),
    ("graph_optimization", "all | extended | basic | disabled", "all"),
    ("input_name", "Graph input to feed (default: the first input)", ""),
    ("output_name", "Graph output to read (default: the first output)", ""),
    ("input_tensor_shape", "Input tensor shape incl. batch, e.g. [50, 5]", "[50, 5]"),
    ("labels_shape", "Labels tensor shape incl. batch, e.g. [50, 3]", "[50, 3]"),
    ("labels_offset", "Column offset of labels in a sample, or 'default'", "default"),
    ("lr", "Learning rate (training artifacts only)", "0.001"),
    ("batch_size", "Samples per batch (should match nerlnetSettings.batchSize)", "50"),
    ("model_dtype", "auto | float32 | float16 | bfloat16 | match_input", "auto"),
];

pub const TORCH_PT_FORMATS: &[&str] = &["torchscript", "state_dict", "onnx"];
pub const TORCH_OPTIMIZERS: &[&str] =
    &["sgd", "adam", "adamw", "rmsprop", "adagrad", "lbfgs", "adamax", "nadam", "radam", "adadelta", "lion"];
pub const TORCH_LR_SCHEDULERS: &[&str] =
    &["none", "step", "multistep", "exponential", "cosine", "cosine_warm_restarts", "onecycle", "plateau", "linear_warmup"];
pub const TORCH_INITS: &[&str] =
    &["default", "xavier_uniform", "xavier_normal", "kaiming_uniform", "kaiming_normal", "orthogonal", "zeros"];
pub const TORCH_LOSSES: &[&str] = &["mse", "l1", "smooth_l1", "huber", "cross_entropy", "bce", "bce_logits", "nll", "kl_div"];
pub const TORCH_DEVICES: &[&str] = &["auto", "cpu", "cuda", "cuda:0", "cuda:1", "mps"];

/// Known `train_params` keys of libtorch workers: (key, help, default).
pub const TORCH_TRAIN_PARAMS: &[(&str, &str, &str)] = &[
    ("lr", "Learning rate (positive float)", "0.001"),
    ("epochs", "Local epochs per batch (positive integer)", "1"),
    ("optimizer", "sgd | adam | adamw | rmsprop | adagrad", "adam"),
    ("loss", "mse | l1 | smooth_l1 | huber | cross_entropy | bce | bce_logits | nll | kl_div", "mse"),
    ("batch_size", "Samples per batch (should match nerlnetSettings.batchSize)", "50"),
    ("input_tensor_shape", "Input tensor shape incl. batch, e.g. [50, 5]", "[50, 5]"),
    ("labels_shape", "Labels tensor shape incl. batch, e.g. [50, 3]", "[50, 3]"),
    ("labels_offset", "Column offset of labels in a sample, or 'default'", "default"),
    ("w_init_rand", "Randomly initialise weights (True/False)", "True"),
    ("device", "auto | cpu | cuda | cuda:N | mps", "auto"),
    ("num_threads", "Intra-op CPU threads (0 = libtorch default)", "0"),
    ("momentum", "Momentum for sgd/rmsprop", "0.9"),
    ("weight_decay", "L2 weight decay", "0"),
    ("grad_clip", "Clip gradient norm (0 = off)", "0"),
    (
        "model_dtype",
        "auto | float32 | float16 | bfloat16 | match_input (cast the model to the incoming tensor dtype; auto = float32 on CPU, half on CUDA/MPS for half inputs)",
        "auto",
    ),
];

pub const ROUTER_POLICIES: EnumMap = &[("routingTable", "0"), ("ecmp", "1")];

pub const SOURCE_POLICIES: EnumMap = &[("casting", "0"), ("roundRobin", "1"), ("random", "2")];

pub const SOURCE_TYPES: EnumMap = &[("csv", "0"), ("camDummy", "1"), ("sensor", "2")];

pub const SOURCE_TYPE_SENSOR: &str = "2";

/// Wire precision of streamed tensors (experiment flow `nerltensorType`).
pub const NERLTENSOR_TYPES: &[&str] = &["float", "double", "int32", "int16", "float16", "bfloat16", "uint8", "int8"];

/// Bytes per element of a nerltensor type.
pub fn nerltensor_bytes(t: &str) -> Option<u32> {
    match t {
        "double" => Some(8),
        "float" | "int32" => Some(4),
        "int16" | "float16" | "bfloat16" => Some(2),
        "uint8" | "int8" => Some(1),
        _ => None,
    }
}

/// Tooltip text for a wire precision choice.
pub fn nerltensor_help(t: &str) -> &'static str {
    match t {
        "float" => "FP32 · 4 B/value · full precision (default)",
        "double" => "FP64 · 8 B/value · 2× the bandwidth of FP32, rarely needed",
        "int32" => "INT32 · 4 B/value · integer data / labels",
        "int16" => "INT16 · 2 B/value · integer data at half the bandwidth",
        "float16" => "FP16 · 2 B/value · half the bandwidth of FP32; ~3 significant digits, range ±65504",
        "bfloat16" => "BF16 · 2 B/value · half the bandwidth; FP32 range with ~2 significant digits",
        "uint8" => "UINT8 · 1 B/value · quarter bandwidth; for images/quantized sensors (0..255)",
        "int8" => "INT8 · 1 B/value · quarter bandwidth; symmetric quantized data (-128..127)",
        _ => "unknown type",
    }
}

/// Torch `train_params.model_dtype` choices.
pub const TORCH_MODEL_DTYPES: &[&str] = &["auto", "float32", "float16", "bfloat16", "match_input"];

pub const PHASE_TYPES: &[&str] = &["training", "prediction"];

pub const EXPERIMENT_TYPES: &[&str] = &["classification", "regression", "autoencoder", "ae_classifier", "forecasting", "approximation"];

pub const MAIN_SERVER: &str = "mainServer";
pub const API_SERVER: &str = "apiServer";
pub const RESERVED_NAMES: &[&str] = &[MAIN_SERVER, API_SERVER];

/// Look up the display name of a code.
pub fn name_of(map: EnumMap, code: &str) -> Option<&'static str> {
    map.iter().find(|(_, c)| *c == code).map(|(n, _)| *n)
}

/// Look up the code of a display name.
pub fn code_of(map: EnumMap, name: &str) -> Option<&'static str> {
    map.iter().find(|(n, _)| *n == name).map(|(_, c)| *c)
}

pub fn contains_code(map: EnumMap, code: &str) -> bool {
    map.iter().any(|(_, c)| *c == code)
}

/// `"Name (code)"`, or the raw code when it is unknown.
pub fn label(map: EnumMap, code: &str) -> String {
    match name_of(map, code) {
        Some(n) => format!("{n} ({code})"),
        None => format!("? ({code})"),
    }
}

/// Python's `doc_print_dict`: `" k:v | k:v |"`.
pub fn doc_print(map: EnumMap) -> String {
    map.iter().map(|(k, v)| format!(" {k}:{v} |")).collect()
}

/// Worker field keys (`JsonElementWorkerDefinitions.py`).
pub mod keys {
    pub const DOC_PREFIX: &str = "_doc_";
    pub const MODEL_TYPE: &str = "modelType";
    pub const MODEL_TYPE_DOC: &str = "_doc_modelType";
    pub const MODEL_ARGS: &str = "modelArgs";
    pub const MODEL_ARGS_DOC: &str = "_doc_modelArgs";
    pub const LAYER_SIZES: &str = "layersSizes";
    pub const LAYER_SIZES_DOC: &str = "_doc_layersSizes";
    pub const LAYER_TYPES: &str = "layerTypesList";
    pub const LAYER_TYPES_DOC: &str = "_doc_LayerTypes";
    pub const LAYERS_FUNCTIONS: &str = "layers_functions";
    pub const LAYERS_FUNCTIONS_ACTIVATION_DOC: &str = "_doc_layers_functions_activation";
    pub const LAYERS_FUNCTIONS_POOLING_DOC: &str = "_doc_layer_functions_pooling";
    pub const LAYERS_FUNCTIONS_PROBABILISTIC_DOC: &str = "_doc_layer_functions_probabilistic";
    pub const LAYERS_FUNCTIONS_SCALER_DOC: &str = "_doc_layer_functions_scaler";
    pub const LOSS_METHOD: &str = "lossMethod";
    pub const LOSS_METHOD_DOC: &str = "_doc_lossMethod";
    pub const LOSS_ARGS: &str = "lossArgs";
    /// A typo that exists in several historical worker files.
    pub const LOSS_ARGS_LEGACY: &str = "lossArgs:";
    pub const LOSS_ARGS_DOC: &str = "_doc_lossArgs";
    pub const LEARNING_RATE: &str = "lr";
    pub const LEARNING_RATE_DOC: &str = "_doc_lr";
    pub const EPOCHS: &str = "epochs";
    pub const EPOCHS_DOC: &str = "_doc_epochs";
    pub const OPTIMIZER: &str = "optimizer";
    pub const OPTIMIZER_DOC: &str = "_doc_optimizer";
    pub const OPTIMIZER_ARGS: &str = "optimizerArgs";
    pub const OPTIMIZER_ARGS_DOC: &str = "_doc_optimizerArgs";
    pub const INFRA_TYPE: &str = "infraType";
    pub const INFRA_TYPE_DOC: &str = "_doc_infraType";
    pub const DISTRIBUTED_SYSTEM_TYPE: &str = "distributedSystemType";
    pub const DISTRIBUTED_SYSTEM_TYPE_DOC: &str = "_doc_distributedSystemType";
    pub const DISTRIBUTED_SYSTEM_ARGS: &str = "distributedSystemArgs";
    pub const DISTRIBUTED_SYSTEM_ARGS_DOC: &str = "_doc_distributedSystemArgs";
    pub const DISTRIBUTED_SYSTEM_TOKEN: &str = "distributedSystemToken";
    pub const DISTRIBUTED_SYSTEM_TOKEN_DOC: &str = "_doc_distributedSystemToken";
    // libtorch metadata read by jsonParser.erl
    pub const PT_PATH: &str = "pt_path";
    pub const PT_FORMAT: &str = "pt_format";
    pub const PT_CHECKSUM: &str = "pt_checksum";
    pub const PT_DESCRIPTION: &str = "pt_description";
    pub const TRAIN_PARAMS: &str = "train_params";
    pub const TORCH_MODEL_SPEC: &str = "torch_model_spec";
    pub const ONNX_PATH: &str = "onnx_path";
    pub const ONNX_CHECKSUM: &str = "onnx_checksum";
    pub const ONNX_FP16_PATH: &str = "onnx_fp16_path";
    pub const ONNX_TRAINING_ARTIFACTS: &str = "onnx_training_artifacts";
}

/// Documentation strings (`VAL_*_DOC`).
pub mod docs {
    use super::*;

    pub fn model_type() -> String {
        doc_print(MODEL_TYPES)
    }
    pub const MODEL_ARGS: &str = "Extra arguments to model";
    pub const LAYER_SIZES: &str = concat!(
        "Comma separated, one entry per layer: [dims]{param}. dims=AxBxC positive ints; ",
        "param=letter[value], value=NUMxNUM. Perceptron/Probabilistic/LSTM/Reccurrent: N [b batchnorm][d<%dropout>][q return sequences]; ",
        "Scaling/Unscaling/Bounding/Activation: feature shape (N | TxF | HxWxC) [Bounding: l<min>u<max>]; ",
        "Conv: HxWxC k<kh>x<kw>[x<cin>]x<filters> s<stride> p<pad> t<1 Same|0 Valid> [b]; Pooling: HxWxC k<ph>x<pw> s<stride> p<pad>; ",
        "Embedding: VxSxD (vocab x sequence x embedding) [d]; MultiHeadAttention: h<heads> [d]; TransformerEncoder: h<heads>f<ff> [d]; ",
        "GroupedQueryAttention: h<q_heads>g<kv_heads>; LayerNorm: [r<k>]; Addition/Concatenation: r<k> (k = 0 based layer index); ",
        "Upsampling: u<factor>; i<dims> = explicit input shape of a first layer"
    );
    pub fn layer_types() -> String {
        doc_print(LAYER_TYPES)
    }
    pub fn scaler() -> String {
        doc_print(SCALING_METHODS)
    }
    pub fn pooling() -> String {
        doc_print(POOLING_METHODS)
    }
    pub fn probabilistic() -> String {
        doc_print(PROBABILISTIC_FUNCTIONS)
    }
    pub fn activation() -> String {
        doc_print(ACTIVATION_FUNCTIONS)
    }
    pub fn loss_method() -> String {
        doc_print(LOSS_METHODS)
    }
    pub const EPOCHS: &str = "Positve Integer";
    pub const LEARNING_RATE: &str = "Positve float";
    pub fn optimizer() -> String {
        doc_print(OPTIMIZERS)
    }
    pub const OPTIMIZER_ARGS: &str = "Comma separated key=value: batch_size=N (0 = whole batch), beta1, beta2, epsilon (ADAM), momentum, nesterov=0|1, decay (SGD), clip=<grad norm>, damping (LVM)";
    pub const LOSS_ARGS: &str = "Arguments to loss function. Regularization: reg=L2, reg=L1, reg=NoRegularization (can be also empty); reg_weight=<float>; minkowski=<float> (MinkowskiE)";
    pub fn infra_type() -> String {
        doc_print(INFRA_TYPES)
    }
    pub fn distributed_system_type() -> String {
        doc_print(DISTRIBUTED_SYSTEM_TYPES)
    }
    pub const DISTRIBUTED_SYSTEM_ARGS: &str = "String";
    pub const DISTRIBUTED_SYSTEM_TOKEN: &str = "Token that associates distributed group of workers and parameter-server";
}

/// Human friendly help for UI tooltips (longer than the JSON docs).
pub fn layer_type_help(code: &str) -> &'static str {
    match code {
        "0" => "Default layer (backend decides).",
        "1" => "Scaling: normalises inputs. Size is the number of input features (or NxM).",
        "2" => "Convolution. Size: HxWxC k<kh>x<kw>[x<cin>]x<filters> s<stride> p<pad> t<1 Same|0 Valid> [b], e.g. 28x28x1k5x5x1x6p0s1t1.",
        "3" => "Perceptron (Dense). Size: N [b batch-norm] [d<dropout %>]; a first dense layer needs i<dims>.",
        "4" => "Pooling. Size: HxWxC k<ph>x<pw> s<stride> p<pad>, e.g. 28x28x6k2x2p0s2.",
        "5" => "Probabilistic output (Dense + Sigmoid/Softmax). Size: number of outputs.",
        "6" => "LSTM over a TxF input. Size: N [q return sequences].",
        "7" => "Recurrent layer over a TxF input. Size: N [q return sequences].",
        "8" => "Unscaling: maps outputs back to the original range.",
        "9" => "Flatten: converts a multi-dimensional tensor to a vector.",
        "10" => "Bounding (Clamping): clamps outputs to [l, u]. Size: feature shape [l<min>u<max>].",
        "11" => "Standalone activation layer. Size: feature shape.",
        "12" => "Token embedding. Size VxSxD (vocabulary x sequence x embedding) [d<%dropout>]. Function: plain or positional.",
        "13" => "Multi-head self-attention over SxD. Size h<heads> [d]. Function: attention mask none/causal.",
        "14" => "Layer / RMS normalisation over SxD; optional fused residual r<k>.",
        "15" => "Sequence pooling SxD → D (Max, Avg, FirstToken).",
        "16" => "Residual addition with layer k (0 based). Size r<k>.",
        "17" => "Transformer encoder block (MHA + Add&Norm + FF + Add&Norm). Size h<heads>f<ff> [d].",
        "18" => "Grouped-query attention (inference only). Size h<q_heads>g<kv_heads>.",
        "19" => "Nearest-neighbour upsampling of HxWxC. Size u<factor>.",
        "20" => "Channel concatenation with layer k. Size r<k>.",
        _ => "Unknown layer type.",
    }
}

pub fn distributed_help(code: &str) -> &'static str {
    match code {
        "0" => "No distributed system: the worker trains independently.",
        "1" => "Federated client (FedAvg): trains locally and syncs weights with a FedServerAvg sharing the same token.",
        "2" => "Federated server (FedAvg): averages weights of clients sharing its token.",
        "3" => "Federated client, weighted average for classification.",
        "4" => "Federated server, weighted average for classification.",
        "5" => "Federated autoencoder client.",
        "6" => "Federated autoencoder server.",
        "7" => "Tiles: spatially partitioned distributed training.",
        _ => "Unknown distributed system type.",
    }
}

/// Federated client codes and their matching server code.
pub fn federated_peer(code: &str) -> Option<&'static str> {
    match code {
        "1" => Some("2"),
        "3" => Some("4"),
        "5" => Some("6"),
        _ => None,
    }
}

pub fn is_federated_server(code: &str) -> bool {
    matches!(code, "2" | "4" | "6")
}
