//! Human-friendly names for every technical key and enum value shown in the
//! UIs. Stored JSON keys and values never change; only presentation does.
//!
//! Public API (stable): [`field`], [`title`], [`tooltip`], [`named`],
//! [`value`], [`layer`], [`has`], [`humanize`].
//!
//! Keys can be namespaced with a context (`source.policy`, `router.policy`,
//! `train.epochs`); lookups try the full key first, then the bare key.
//! Labels use sentence case.

/// Display information of a field.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Label {
    /// The technical key as stored (without context prefix).
    pub key: &'static str,
    pub title: &'static str,
    pub help: &'static str,
    /// Unit shown as a muted suffix (may be empty).
    pub unit: &'static str,
    /// Placeholder example (may be empty).
    pub example: &'static str,
}

const fn l(key: &'static str, title: &'static str, help: &'static str, unit: &'static str, example: &'static str) -> Label {
    Label { key, title, help, unit, example }
}

/// `(lookup key, label)` table. Context-specific entries come first.
const FIELDS: &[(&str, Label)] = &[
    // ---- cluster settings & servers
    ("settings.frequency", l("frequency", "Sending rate", "Default number of batches each source sends per second", "batches/s", "100")),
    ("settings.batchSize", l("batchSize", "Batch size", "Samples per batch for every source and worker", "samples", "50")),
    ("batchSize", l("batchSize", "Batch size", "Samples per batch", "samples", "50")),
    // ---- advanced cluster settings (nerlnetSettings, see nerl_settings)
    (
        "settings.workerBatchTimeoutMs",
        l(
            "workerBatchTimeoutMs",
            "Worker batch timeout",
            "How long a client waits for a worker's result before reporting it (0 disables)",
            "ms",
            "120000",
        ),
    ),
    (
        "settings.transport.wire",
        l(
            "wire",
            "Wire format",
            "Legacy: one HTTP request per message. Frame: binary frames with chunking and traffic classes",
            "",
            "legacy",
        ),
    ),
    (
        "settings.transport.localFastPath",
        l("localFastPath", "Local fast path", "Deliver messages between entities of the same device without HTTP", "", ""),
    ),
    (
        "settings.transport.maxChunkBytes",
        l("maxChunkBytes", "Largest chunk", "Messages above this size are split into chunks", "bytes", "1048576"),
    ),
    (
        "settings.transport.pipelining",
        l("pipelining", "Requests in flight", "Concurrent requests per link (only data and bulk traffic is pipelined)", "", "2"),
    ),
    ("settings.transport.seed", l("seed", "Random seed", "Seed of the link emulation (loss, jitter); 0 picks one", "", "0")),
    (
        "settings.transport.queueLimits.control",
        l("control", "Control messages", "Queue limit of control traffic (0 = unbounded)", "messages", "0"),
    ),
    (
        "settings.transport.queueLimits.fl",
        l("fl", "Federated updates", "Queue limit of federated learning traffic (0 = unbounded)", "messages", "64"),
    ),
    ("settings.transport.queueLimits.data", l("data", "Data batches", "Queue limit of data traffic (0 = unbounded)", "messages", "256")),
    (
        "settings.transport.queueLimits.bulk",
        l("bulk", "Bulk transfers", "Queue limit of bulk traffic such as results (0 = unbounded)", "messages", "16"),
    ),
    ("settings.flowControl.enabled", l("enabled", "Credit-based flow control", "Senders wait for credits from receivers", "", "")),
    (
        "settings.flowControl.initialCredits",
        l("initialCredits", "Initial credits", "Messages a sender may send before the first credit", "", "8"),
    ),
    ("settings.flowControl.creditBatch", l("creditBatch", "Credit batch", "Credits a receiver returns at once", "", "4")),
    ("settings.flowControl.creditWaitMs", l("creditWaitMs", "Credit wait", "How long a sender waits for credits", "ms", "5000")),
    ("settings.results.format", l("format", "Results format", "Encoding of the results sent to the API server", "", "auto")),
    ("settings.results.chunkBytes", l("chunkBytes", "Results chunk size", "Largest results message", "bytes", "4194304")),
    (
        "settings.results.flushIntervalMs",
        l("flushIntervalMs", "Results flush interval", "How often buffered results are sent", "ms", "2000"),
    ),
    // ---- routing (nerlnetSettings.routing, see nerl_settings and routing)
    (
        "settings.routing.ttl",
        l(
            "ttl",
            "Frame hop limit",
            "Initial time to live of the frames an entity sends; must be at least the longest forwarding path, and with failover on the longest path with one detour (2–255)",
            "hops",
            "16",
        ),
    ),
    (
        "settings.routing.routeStats",
        l("routeStats", "Per-route statistics", "Count forwarded messages per destination and next hop (always on with ECMP)", "", ""),
    ),
    (
        "settings.routing.failover.failThreshold",
        l("failThreshold", "Failures before a link is down", "Consecutive hard send failures that mark a link down", "failures", "3"),
    ),
    (
        "settings.routing.failover.holdDownMs",
        l("holdDownMs", "Hold-down time", "How long a down link waits before it is probed again (automatic revert)", "ms", "5000"),
    ),
    (
        "settings.routing.failover.revert",
        l("revert", "Return to the primary link", "Never: stay on the alternate until the next deployment. Auto: probe and return when the link is back", "", "never"),
    ),
    (
        "settings.routing.failover.revertQuietMs",
        l("revertQuietMs", "Quiet time before returning", "The alternate links must be idle this long before traffic returns to the primary link", "ms", "1000"),
    ),
    // ---- router options (DC router entries, see routing)
    ("router.failover", l("failover", "Failover", "Detour frames over a loop-free alternate when a link goes down (frame wire only)", "", "")),
    ("router.qos", l("qos", "Traffic shaping", "Weights and drop rules of this router's outgoing links", "", "")),
    ("qos.classWeights", l("classWeights", "Class weights", "Share of the outgoing link each traffic class gets (1–64)", "", "")),
    ("qos.classWeights.control", l("control", "Control messages", "Weight of control traffic (default 8)", "", "8")),
    ("qos.classWeights.fl", l("fl", "Federated updates", "Weight of federated learning traffic (default 4)", "", "4")),
    ("qos.classWeights.data", l("data", "Data batches", "Weight of data traffic (default 2)", "", "2")),
    ("qos.classWeights.bulk", l("bulk", "Bulk transfers", "Weight of bulk traffic such as results (default 1)", "", "1")),
    ("qos.dropPolicy", l("dropPolicy", "When a queue is full", "Which message is dropped when a data or bulk queue is full", "", "")),
    ("qos.dropPolicy.data", l("data", "Data batches", "Drop the newest (tail) or the oldest queued (head) data batch", "", "tail")),
    ("qos.dropPolicy.bulk", l("bulk", "Bulk transfers", "Drop the newest (tail) or the oldest queued (head) bulk message", "", "tail")),
    ("qos.maxQueueDelayMs", l("maxQueueDelayMs", "Oldest message kept", "Messages queued longer than this are dropped (0 = keep all)", "ms", "")),
    ("qos.maxQueueDelayMs.data", l("data", "Data batches", "Drop data batches queued longer than this (0 = off)", "ms", "500")),
    ("qos.maxQueueDelayMs.bulk", l("bulk", "Bulk transfers", "Drop bulk messages queued longer than this (0 = off)", "ms", "0")),
    // ---- conn routing section (see routing)
    ("routing.linkCosts", l("linkCosts", "Link costs", "Cost of each directed link used by the shortest path computation (1–65535)", "", "")),
    ("routing.staticRoutes", l("staticRoutes", "Static routes", "Pinned next hops per destination; never failed over", "", "")),
    ("routing.nextHopWeights", l("nextHopWeights", "Next hop weights", "Weighted equal-cost multipath (validated, not applied yet)", "", "")),
    ("link.cost", l("linkCosts", "Link cost", "Routing cost of this link (default 1); higher costs steer traffic away", "", "1")),
    ("link.outages", l("outages", "Outages", "Windows during which the link is down, from the moment the transport starts (needs Nerlnet 1.7.2 on every device)", "ms", "20000-35000")),
    ("route.destination", l("destination", "Destination", "The entity the route leads to", "", "")),
    ("route.nextHop", l("nextHop", "Next hop", "The neighbour messages to the destination are forwarded to", "", "")),
    // ---- link emulation (linksProperties of a connection map, see links)
    ("link.latencyMs", l("latencyMs", "Latency", "One-way delay added to every message", "ms", "20")),
    ("link.jitterMs", l("jitterMs", "Jitter", "Random variation of the delay", "ms", "5")),
    ("link.bandwidthKbps", l("bandwidthKbps", "Bandwidth", "Link capacity (0 = unlimited)", "kbit/s", "1000")),
    ("link.lossPct", l("lossPct", "Packet loss", "Share of messages dropped (0–100)", "%", "1")),
    ("link.queuePkts", l("queuePkts", "Queue length", "Messages buffered on the link (0 = unlimited)", "messages", "100")),
    ("link.lossClasses", l("lossClasses", "Lossy traffic", "Traffic classes subject to the emulated loss", "", "data")),
    ("port", l("port", "Port", "HTTP port the entity listens on (1–65535)", "", "8081")),
    ("server.args", l("args", "Extra arguments", "Additional start-up arguments", "", "")),
    ("mainServer", l("mainServer", "Main Server", "The cluster controller (exactly one), with its API endpoint", "", "")),
    (
        "apiServer",
        l(
            "apiServer",
            "API endpoint",
            "Part of the main server: the Python ApiServer talks to the main server through this endpoint (a separate process on its own port, on the main server's device)",
            "",
            "",
        ),
    ),
    (
        "api.port",
        l("port", "API port", "Port the Python ApiServer listens on; the main server sends it results and status here", "", "8082"),
    ),
    ("api.args", l("args", "API extra arguments", "Additional start-up arguments of the API endpoint", "", "")),
    // ---- devices
    ("name", l("name", "Name", "Unique name; lower-case first letter, then letters, digits or _", "", "c1")),
    ("ipv4", l("ipv4", "IP address", "Address other devices reach this host at", "", "192.168.1.10")),
    ("entities", l("entities", "Hosted entities", "The main server (with its API endpoint), routers, sources and clients running on this device", "", "")),
    // ---- routers / sources / clients
    ("router.policy", l("policy", "Routing", "How the router forwards messages", "", "")),
    ("source.policy", l("policy", "Sending policy", "How batches are distributed to the source's workers", "", "")),
    ("source.frequency", l("frequency", "Sending rate", "Batches the source sends per second", "batches/s", "100")),
    ("source.epochs", l("epochs", "Data epochs", "Passes over the source data during training", "passes", "1")),
    ("source.type", l("type", "Source type", "Where the source gets its samples from", "", "")),
    ("source.args", l("args", "Sensor connection", "Driver settings of a live / synthetic source", "", "driver=udp;port=5555;shape=1x5x1")),
    ("workers", l("workers", "Hosted workers", "Workers run by this client", "", "w1,w2")),
    ("model_sha", l("model_sha", "Model ID", "Key of the worker's model in the model table (sha256 or a custom label)", "", "")),
    // ---- worker (common)
    ("infraType", l("infraType", "Backend", "libtorch, ONNX Runtime, or a legacy OpenNN definition (converted to libtorch)", "", "")),
    (
        "distributedSystemType",
        l("distributedSystemType", "Distributed role", "Legacy federated role of the worker (prefer collaborations)", "", ""),
    ),
    (
        "distributedSystemToken",
        l("distributedSystemToken", "Group token", "Workers of one federated group share this 5-character token", "", "9922u"),
    ),
    (
        "distributedSystemArgs",
        l("distributedSystemArgs", "Distributed options", "Extra options of the legacy distributed role", "", "SyncMaxCount=50"),
    ),
    // ---- worker (torch / onnx)
    ("pt_path", l("pt_path", "TorchScript model file", "Path of the .pt file on the worker devices", "", "models/model.pt")),
    ("pt_format", l("pt_format", "Model file format", "torchscript (recommended), state_dict or onnx", "", "torchscript")),
    ("pt_checksum", l("pt_checksum", "File checksum (SHA-256)", "Verified by workers before loading the file", "", "")),
    ("pt_description", l("pt_description", "Description", "Free text describing the model file", "", "")),
    ("torch_model_spec", l("torch_model_spec", "Model layers", "The layer stack built by the layer designer", "", "")),
    ("onnx_path", l("onnx_path", "ONNX model file", "Path of the .onnx model on the worker devices", "", "models/model.onnx")),
    ("onnx_checksum", l("onnx_checksum", "File checksum (SHA-256)", "Verified before loading the model", "", "")),
    (
        "onnx_fp16_path",
        l("onnx_fp16_path", "Half-precision (FP16) ONNX model", "Optional FP16 variant used for half-precision inputs", "", ""),
    ),
    (
        "onnx_training_artifacts",
        l("onnx_training_artifacts", "On-device training artifacts", "ONNX Runtime training graphs and checkpoint", "", ""),
    ),
    (
        "onnx_training_artifacts.directory",
        l(
            "onnx_training_artifacts",
            "Artifacts folder",
            "Folder holding training_model.onnx, eval_model.onnx, optimizer_model.onnx and checkpoint",
            "",
            "models/artifacts",
        ),
    ),
    ("training_model", l("training_model", "Training graph", "training_model.onnx", "", "")),
    ("eval_model", l("eval_model", "Evaluation graph", "eval_model.onnx", "", "")),
    ("optimizer_model", l("optimizer_model", "Optimizer graph", "optimizer_model.onnx", "", "")),
    ("checkpoint", l("checkpoint", "Initial checkpoint", "Checkpoint file of the training artifacts", "", "")),
    ("train_params", l("train_params", "Training settings", "Training and runtime parameters", "", "")),
    // ---- train_params (torch + onnx)
    ("lr", l("lr", "Learning rate", "Step size of the optimizer", "", "0.001")),
    ("train.epochs", l("epochs", "Local epochs per batch", "Optimizer passes over every received batch", "", "1")),
    ("epochs", l("epochs", "Epochs", "Training passes", "", "1")),
    ("optimizer", l("optimizer", "Optimizer", "Algorithm that updates the weights", "", "adam")),
    ("loss", l("loss", "Loss function", "What the model minimises during training", "", "cross_entropy")),
    ("batch_size", l("batch_size", "Batch size", "Samples per batch (match the cluster batch size)", "samples", "50")),
    ("input_tensor_shape", l("input_tensor_shape", "Input shape", "Shape of an input batch, including the batch dimension", "", "50x5")),
    ("labels_shape", l("labels_shape", "Label shape", "Shape of a label batch, including the batch dimension", "", "50x3")),
    ("labels_offset", l("labels_offset", "Label column offset", "Column where labels start in a sample, or 'default'", "", "default")),
    (
        "w_init_rand",
        l("w_init_rand", "Random weight initialization", "Initialise weights randomly (True) or keep the file's weights", "", "True"),
    ),
    ("init", l("init", "Weight initialization", "Initialisation scheme of the weights", "", "xavier_uniform")),
    ("device", l("device", "Compute device", "Where the model runs", "", "auto")),
    ("num_threads", l("num_threads", "CPU threads", "Threads used by libtorch (0 = automatic)", "threads", "0")),
    ("momentum", l("momentum", "Momentum", "Momentum of SGD / RMSprop", "", "0.9")),
    ("weight_decay", l("weight_decay", "Weight decay (L2)", "L2 penalty added to the weights", "", "0")),
    ("grad_clip", l("grad_clip", "Gradient clipping (max norm)", "Clip the gradient norm to this value (0 = off)", "", "1.0")),
    ("max_grad_norm", l("max_grad_norm", "Gradient clipping (max norm)", "Clip the gradient norm to this value (0 = off)", "", "1.0")),
    (
        "grad_accum_steps",
        l("grad_accum_steps", "Gradient accumulation steps", "Batches accumulated before each optimizer step", "steps", "1"),
    ),
    ("label_smoothing", l("label_smoothing", "Label smoothing", "Soften one-hot targets of cross-entropy (0–1)", "", "0.1")),
    ("class_weights", l("class_weights", "Class weights", "Per-class loss weights, comma separated", "", "1,1,2")),
    ("betas", l("betas", "Adam betas (β1, β2)", "Moment decay rates of Adam-family optimizers", "", "0.9,0.999")),
    ("eps", l("eps", "Epsilon", "Numerical stability term", "", "1e-8")),
    ("lr_scheduler", l("lr_scheduler", "Learning-rate schedule", "How the learning rate changes during training", "", "cosine")),
    ("lr_scheduler_step", l("lr_scheduler_step", "Schedule step", "Advance the schedule every batch or every epoch", "", "batch")),
    ("warmup_steps", l("warmup_steps", "Warm-up steps", "Steps of linear warm-up from zero", "steps", "100")),
    ("model_dtype", l("model_dtype", "Model precision", "Numeric type the model computes in", "", "auto")),
    ("input_scale", l("input_scale", "Input scaling factor", "Multiply inputs by this factor before the model", "", "1.0")),
    ("execution_provider", l("execution_provider", "ONNX execution provider", "Hardware backend of ONNX Runtime", "", "auto")),
    ("intra_op_threads", l("intra_op_threads", "Threads inside an operator", "0 = runtime default", "threads", "0")),
    ("inter_op_threads", l("inter_op_threads", "Threads across operators", "0 = runtime default", "threads", "0")),
    ("graph_optimization", l("graph_optimization", "Graph optimization", "ONNX Runtime graph optimisation level", "", "all")),
    ("dampening", l("dampening", "Dampening", "Dampening of the SGD momentum (must be 0 with Nesterov)", "", "0")),
    ("nesterov", l("nesterov", "Nesterov momentum", "Use Nesterov accelerated momentum (needs momentum > 0)", "", "")),
    ("amsgrad", l("amsgrad", "AMSGrad", "Use the AMSGrad variant of Adam", "", "")),
    ("opt.alpha", l("alpha", "Smoothing constant (α)", "RMSprop moving-average constant", "", "0.99")),
    ("centered", l("centered", "Centered", "Normalise by the estimated gradient variance", "", "")),
    ("lr_decay", l("lr_decay", "Learning-rate decay", "Adagrad learning-rate decay", "", "0")),
    (
        "initial_accumulator_value",
        l("initial_accumulator_value", "Initial accumulator", "Starting value of Adagrad's accumulator", "", "0"),
    ),
    ("history_size", l("history_size", "History size", "Updates L-BFGS remembers", "", "100")),
    ("max_iter", l("max_iter", "Iterations per step", "Maximum L-BFGS iterations per optimizer step", "", "20")),
    ("line_search_fn", l("line_search_fn", "Line search", "none or strong_wolfe", "", "")),
    ("momentum_decay", l("momentum_decay", "Momentum decay", "NAdam momentum decay", "", "0.004")),
    ("decoupled_weight_decay", l("decoupled_weight_decay", "Decoupled weight decay", "Apply weight decay AdamW-style", "", "")),
    ("rho", l("rho", "Decay rate (ρ)", "Adadelta running-average coefficient", "", "0.9")),
    ("optimizer_args", l("optimizer_args", "Optimizer options", "Extra optimizer settings as key=value pairs", "", "")),
    ("lr_scheduler_args", l("lr_scheduler_args", "Schedule options", "Extra schedule settings as key=value pairs", "", "")),
    ("step_size", l("step_size", "Step size", "Decay every this many steps", "steps", "30")),
    ("gamma", l("gamma", "Decay factor (γ)", "Multiplier applied at each decay", "", "0.1")),
    ("milestones", l("milestones", "Milestones", "Increasing steps where the rate decays", "", "10x20x30")),
    ("t_max", l("t_max", "Cycle length", "Steps from the peak down to the minimum", "steps", "100")),
    ("eta_min", l("eta_min", "Minimum learning rate", "Lowest learning rate of the cosine schedule", "", "0")),
    ("t_0", l("t_0", "First cycle length", "Steps of the first cosine cycle", "steps", "50")),
    ("t_mult", l("t_mult", "Cycle growth", "Each cycle is this many times longer", "", "1")),
    ("total_steps", l("total_steps", "Total steps", "Length of the one-cycle schedule", "steps", "1000")),
    ("max_lr", l("max_lr", "Peak learning rate", "Highest learning rate (defaults to the learning rate)", "", "0.01")),
    ("pct_start", l("pct_start", "Warm-up fraction", "Fraction of the cycle spent increasing the rate", "", "0.3")),
    ("div_factor", l("div_factor", "Initial divisor", "Initial rate = peak / this", "", "25")),
    ("final_div_factor", l("final_div_factor", "Final divisor", "Final rate = initial / this", "", "10000")),
    ("factor", l("factor", "Reduction factor", "Multiplier when the loss stops improving", "", "0.1")),
    ("patience", l("patience", "Patience", "Steps without improvement before reducing", "steps", "10")),
    ("threshold", l("threshold", "Improvement threshold", "Minimum relative improvement", "", "0.0001")),
    ("min_lr", l("min_lr", "Minimum learning rate", "Never reduce below this", "", "0")),
    (
        "fl_reset_optimizer",
        l("fl_reset_optimizer", "Reset optimizer on sync", "Reset optimizer state when federated weights arrive", "", ""),
    ),
    ("input_name", l("input_name", "Model input", "Graph input to feed (default: the first)", "", "input")),
    ("output_name", l("output_name", "Model output", "Graph output to read (default: the first)", "", "output")),
    // ---- legacy OpenNN worker fields
    ("modelType", l("modelType", "Model type", "Task of the legacy model", "", "")),
    ("modelArgs", l("modelArgs", "Model options", "Extra options of the legacy model", "", "")),
    ("layersSizes", l("layersSizes", "Layer sizes", "Legacy layer size entries", "", "")),
    ("layerTypesList", l("layerTypesList", "Layer types", "Legacy layer type codes", "", "")),
    ("layers_functions", l("layers_functions", "Layer functions", "Legacy activation / method codes", "", "")),
    ("lossMethod", l("lossMethod", "Loss function", "Legacy loss code", "", "")),
    ("lossArgs", l("lossArgs", "Loss options", "Regularisation and loss options", "", "reg=L2")),
    ("optimizerArgs", l("optimizerArgs", "Optimizer options", "Extra optimizer options", "", "")),
    // ---- experiment flow
    ("experimentName", l("experimentName", "Experiment name", "Name of the experiment", "", "my_experiment")),
    ("experimentType", l("experimentType", "Experiment type", "Drives the statistics the API server computes", "", "classification")),
    // experiment flow (`piece.*` = one data slice of a source in a phase)
    ("piece.rows", l("rows", "Rows streamed", "Computed: first sample … first sample + number of batches × batch size − 1", "rows", "")),
    ("piece.workers", l("workers", "Target workers", "Workers that receive this slice (stored as a comma separated list)", "", "w1,w2")),
    ("apply_to", l("apply_to", "Apply to", "Which phases inherit the data split", "", "training")),
    ("keep_order", l("keep_order", "Keep row order", "Each source keeps its rows in CSV order instead of shuffling them", "", "")),
    ("partitioning", l("partitioning", "Data split", "Optional: divide the rows of a phase between its sources", "", "")),
    ("Phases", l("Phases", "Phases", "Training and prediction phases, run in order", "", "")),
    ("sourcePieces", l("sourcePieces", "Data slices", "Which source streams which rows to which workers", "", "")),
    ("csvFilePath", l("csvFilePath", "Dataset file (CSV)", "CSV file on the machine running the API server", "", "/data/train.csv")),
    ("numOfFeatures", l("numOfFeatures", "Features per sample", "Number of feature columns", "", "5")),
    ("numOfLabels", l("numOfLabels", "Labels per sample", "Number of label columns", "", "3")),
    ("headersNames", l("headersNames", "Label column names", "Comma separated label names", "", "cat,dog,bird")),
    ("phaseName", l("phaseName", "Phase name", "Name of the phase", "", "training_phase")),
    ("phaseType", l("phaseType", "Phase type", "Training or prediction", "", "")),
    ("sourceName", l("sourceName", "Source", "Source that streams this slice", "", "")),
    ("startingSample", l("startingSample", "First sample (row)", "Row of the dataset where this slice starts", "", "0")),
    ("numOfBatches", l("numOfBatches", "Number of batches", "Batches the source streams for this slice", "", "100")),
    ("nerltensorType", l("nerltensorType", "Transmission precision", "Numeric type of tensors on the wire", "", "float")),
    // ---- partitioning
    ("method", l("method", "Data split", "How the dataset is divided between sources", "", "iid")),
    ("alpha", l("alpha", "Dirichlet α (heterogeneity)", "Small α = highly non-IID label mix", "", "0.5")),
    ("shards_per_source", l("shards_per_source", "Shards per source", "Label shards each source receives", "", "2")),
    ("label_columns", l("label_columns", "Label columns", "'auto' = the last 'labels per sample' columns", "", "auto")),
    ("seed", l("seed", "Random seed", "Seed for reproducible results", "", "7")),
    // ---- collaborations
    ("paradigm", l("paradigm", "Collaboration type", "Federated, hierarchical, gossip or fusion", "", "")),
    ("token", l("token", "Group token", "Identifies the collaboration's messages (auto from the name)", "", "")),
    ("strategy", l("strategy", "Aggregation strategy", "How updates are combined", "", "fedavg")),
    ("local_steps", l("local_steps", "Local training steps per round", "Batches trained between synchronisations", "steps", "50")),
    ("weighting", l("weighting", "Client weighting", "How client models are weighted when combined", "", "")),
    ("final_sync", l("final_sync", "Final synchronisation", "Synchronise once more when the phase ends", "", "")),
    ("on_wait", l("on_wait", "While waiting", "What clients do while waiting for the global model", "", "")),
    ("buffer_batches", l("buffer_batches", "Buffered batches", "Batches kept while waiting", "batches", "64")),
    // round.mode buffered (FedBuff); "round.mode" is namespaced (privacy.mode is "mode")
    ("round.mode", l("mode", "Round mode", "Synchronous rounds or asynchronous buffered aggregation (FedBuff)", "", "sync")),
    ("buffer_size", l("buffer_size", "Buffer size", "Client updates aggregated together (buffered mode)", "updates", "2")),
    ("max_staleness", l("max_staleness", "Maximum staleness", "Updates older than this many model versions are dropped", "", "20")),
    ("staleness_weighting", l("staleness_weighting", "Staleness weighting", "How much an older update counts", "", "polynomial")),
    ("staleness_alpha", l("staleness_alpha", "Staleness exponent", "Polynomial exponent or hinge slope", "", "0.5")),
    ("staleness_hinge", l("staleness_hinge", "Staleness hinge", "Staleness (model versions) up to which an update counts fully", "", "4")),
    ("fraction", l("fraction", "Client participation (fraction)", "Fraction of clients sampled each round", "", "1.0")),
    ("min_clients", l("min_clients", "Minimum clients per round", "Clients needed before aggregating", "clients", "1")),
    ("deadline_ms", l("deadline_ms", "Round deadline", "Late clients are skipped after this time", "ms", "30000")),
    ("mode", l("mode", "Differential privacy", "None, central (server noise) or local (client noise)", "", "")),
    ("clip_norm", l("clip_norm", "Clipping norm", "L2 norm each update is clipped to", "", "1.0")),
    ("noise_multiplier", l("noise_multiplier", "Noise multiplier (DP)", "Gaussian noise relative to the clipping norm", "", "1.1")),
    ("uplink", l("uplink", "Client → server compression", "Precision of updates sent to the server", "", "")),
    ("downlink", l("downlink", "Server → client compression", "Precision of the global model sent to clients", "", "")),
    ("delta", l("delta", "Send weight deltas", "Send changes instead of full weights", "", "")),
    ("graph", l("graph", "Neighbour graph", "Who gossips with whom", "", "")),
    ("degree", l("degree", "Neighbours per peer", "Degree of a k-regular graph", "peers", "2")),
    ("mix_every_steps", l("mix_every_steps", "Steps between exchanges", "Local steps between gossip rounds", "steps", "20")),
    ("final_consensus", l("final_consensus", "Final consensus", "Average exactly when the data ends, so every peer ends with the same model", "", "none")),
    ("consensus_tol", l("consensus_tol", "Consensus tolerance", "Relative disagreement left before the peers agree, in (0, 1)", "", "0.001")),
    ("consensus_max_rounds", l("consensus_max_rounds", "Maximum consensus rounds", "Averaging rounds at most", "rounds", "100")),
    ("consensus_timeout_ms", l("consensus_timeout_ms", "Consensus timeout", "Wait for a silent neighbour", "ms", "60000")),
    ("eval_model", l("eval_model", "Evaluate with", "The global or the local model", "", "")),
    ("server_lr", l("server_lr", "Server learning rate", "Step size of the server optimizer", "", "0.01")),
    ("strategy.momentum", l("momentum", "Server momentum", "Momentum of the server update, in [0, 1)", "", "0.9")),
    ("strategy.server_lr", l("server_lr", "Server learning rate", "Step size of the server optimizer (> 0)", "", "0.01")),
    ("strategy.mu", l("mu", "Proximal term μ", "Weight of the FedProx proximal term, >= 0 (torch workers)", "", "0.01")),
    ("strategy.beta1", l("beta1", "β1 (first moment)", "Decay of the first moment, in [0, 1)", "", "0.9")),
    ("strategy.beta2", l("beta2", "β2 (second moment)", "Decay of the second moment, in [0, 1)", "", "0.99")),
    ("strategy.tau", l("tau", "Adaptivity τ", "Adaptivity of adaptive server optimizers (> 0)", "", "0.001")),
    ("strategy.beta", l("beta", "Trim ratio", "Fraction trimmed at each end, in [0, 0.5)", "", "0.1")),
    ("strategy.f", l("f", "Tolerated faulty clients", "Byzantine clients Krum tolerates (integer >= 0)", "clients", "1")),
    ("strategy.m", l("m", "Selected updates", "Updates Multi-Krum averages (integer >= 1)", "updates", "2")),
    ("mu", l("mu", "Proximal term μ", "Weight of the FedProx proximal term (torch workers)", "", "0.01")),
    ("beta1", l("beta1", "β1 (first moment)", "Decay of the first moment", "", "0.9")),
    ("beta2", l("beta2", "β2 (second moment)", "Decay of the second moment", "", "0.99")),
    ("tau", l("tau", "Adaptivity τ", "Adaptivity of adaptive server optimizers", "", "0.001")),
    ("f", l("f", "Tolerated faulty clients", "Byzantine clients Krum tolerates", "clients", "1")),
    // ---- sensor drivers
    ("driver", l("driver", "Driver", "How the source obtains samples on its device", "", "")),
    ("shape", l("shape", "Sample shape", "Shape of one sample", "", "1x5x1")),
    ("dtype", l("dtype", "Sample type", "Numeric type produced by the driver", "", "float")),
    ("file", l("file", "CSV file", "Path of the file on the source device", "", "/data/stream.csv")),
    ("delimiter", l("delimiter", "Column delimiter", "Character separating CSV columns", "", ",")),
    ("skip_header", l("skip_header", "Skip header row", "Ignore the first row", "", "")),
    ("start_row", l("start_row", "First row", "First row to stream", "", "0")),
    ("rows", l("rows", "Rows to stream", "0 = all rows", "rows", "0")),
    ("loop", l("loop", "Loop", "Restart at the end of the file", "", "")),
    ("sample_size", l("sample_size", "Values per sample", "0 = row width", "", "0")),
    ("features", l("features", "Features", "Features per sample", "", "5")),
    ("classes", l("classes", "Classes", "Number of classes", "", "3")),
    ("pattern", l("pattern", "Pattern", "Shape of the generated data", "", "gaussian")),
    ("noise", l("noise", "Noise", "Noise amplitude", "", "0.05")),
    ("spread", l("spread", "Class spread", "Distance between class centres", "", "1.0")),
    ("count", l("count", "Samples to generate", "0 = endless", "samples", "0")),
    ("rate_hz", l("rate_hz", "Generation rate", "Samples generated per second", "Hz", "100")),
    ("labels", l("labels", "Append labels", "Append one-hot labels to every sample", "", "")),
    ("bind", l("bind", "Listen address", "Network interface to listen on", "", "0.0.0.0")),
    ("max_clients", l("max_clients", "Concurrent producers", "Maximum simultaneous senders", "", "16")),
    ("max_frame_mb", l("max_frame_mb", "Largest frame", "Largest accepted frame", "MiB", "64")),
    ("inbox", l("inbox", "Inbox capacity", "Samples kept in memory", "samples", "4096")),
    ("overflow", l("overflow", "When full", "drop_oldest | drop_newest | block", "", "drop_oldest")),
    ("width", l("width", "Frame width", "Pixels", "px", "64")),
    ("height", l("height", "Frame height", "Pixels", "px", "64")),
    ("gray", l("gray", "Grayscale", "Convert frames to grayscale", "", "")),
    ("flip", l("flip", "Mirror", "Mirror frames horizontally", "", "")),
    ("normalize", l("normalize", "Normalize pixels", "Scale pixels to [0, 1]", "", "")),
    ("layout", l("layout", "Channel layout", "chw (channels first) or hwc", "", "chw")),
    ("path", l("path", "Plugin library", "Path of the sensor plugin (.so / .dylib)", "", "")),
    // ---- torch layer parameters (DSL)
    ("dsl.in", l("in", "Input size", "Input features / channels", "", "")),
    ("dsl.out", l("out", "Output size", "Output features / channels (recurrent: return sequence or last step)", "", "")),
    ("dsl.k", l("k", "Kernel size", "n or AxB", "", "3")),
    ("dsl.stride", l("stride", "Stride", "Step of the window", "", "1")),
    ("dsl.padding", l("padding", "Padding", "Zero padding", "", "0")),
    ("dsl.dilation", l("dilation", "Dilation", "Spacing between kernel elements", "", "1")),
    ("dsl.groups", l("groups", "Groups", "Grouped / depthwise convolution", "", "1")),
    ("dsl.bias", l("bias", "Learn bias", "Add a learnable bias", "", "")),
    ("dsl.output_padding", l("output_padding", "Output padding", "Extra size added to one side", "", "0")),
    ("dsl.features", l("features", "Features / channels", "Normalised features", "", "")),
    ("dsl.eps", l("eps", "Epsilon", "Numerical stability term", "", "1e-5")),
    ("dsl.momentum", l("momentum", "Running-stats momentum", "Momentum of the running statistics", "", "0.1")),
    ("dsl.shape", l("shape", "Shape", "Target / normalised shape", "", "")),
    ("dsl.channels", l("channels", "Channels", "Number of channels", "", "")),
    ("dsl.p", l("p", "Drop probability", "Probability of zeroing an element", "", "0.5")),
    ("dsl.start", l("start", "First dimension", "First dim to flatten (incl. batch)", "", "1")),
    ("dsl.end", l("end", "Last dimension", "Last dim to flatten", "", "-1")),
    ("dsl.dim", l("dim", "Dimension", "Model / embedding dimension, or the axis for softmax", "", "")),
    ("dsl.dims", l("dims", "Dimension order", "Permutation incl. batch", "", "0x2x1")),
    ("dsl.num", l("num", "Vocabulary size", "Number of tokens", "", "10000")),
    ("dsl.padding_idx", l("padding_idx", "Padding token", "-1 = none", "", "-1")),
    ("dsl.hidden", l("hidden", "Hidden size", "Units of the recurrent cell", "", "64")),
    ("dsl.layers", l("layers", "Stacked layers", "Number of stacked layers", "", "1")),
    ("dsl.bidirectional", l("bidirectional", "Bidirectional", "Run in both directions", "", "")),
    ("dsl.dropout", l("dropout", "Dropout", "Dropout probability", "", "0")),
    ("dsl.nonlinearity", l("nonlinearity", "Nonlinearity", "Cell activation", "", "tanh")),
    ("dsl.heads", l("heads", "Attention heads", "Number of heads", "", "4")),
    ("dsl.max_len", l("max_len", "Maximum length", "Longest sequence", "", "5000")),
    ("dsl.d_model", l("d_model", "Model dimension", "Embedding size of the encoder", "", "64")),
    ("dsl.nhead", l("nhead", "Attention heads", "Number of heads", "", "4")),
    ("dsl.ff", l("ff", "Feed-forward size", "Hidden size of the feed-forward block", "", "2048")),
    ("dsl.activation", l("activation", "Activation", "Feed-forward activation", "", "relu")),
    ("dsl.norm_first", l("norm_first", "Pre-normalization", "Normalise before attention", "", "")),
    ("dsl.mode", l("mode", "Reduction", "How the sequence is reduced", "", "mean")),
    ("dsl.slope", l("slope", "Negative slope", "Slope for negative inputs", "", "0.01")),
    ("dsl.params", l("params", "Learnable slopes", "Number of learnable slopes", "", "1")),
    ("dsl.alpha", l("alpha", "Alpha", "Activation alpha", "", "1")),
    ("dsl.approx", l("approx", "Approximation", "none or tanh", "", "none")),
    ("dsl.min", l("min", "Minimum", "Lower clamp", "", "-1")),
    ("dsl.max", l("max", "Maximum", "Upper clamp", "", "1")),
    ("dsl.beta", l("beta", "Beta", "Smoothness", "", "1")),
    ("dsl.in1", l("in1", "First input size", "Features of the first input", "", "")),
    ("dsl.in2", l("in2", "Second input size", "Features of the second input", "", "")),
];

fn find(key: &str) -> Option<&'static Label> {
    FIELDS.iter().find(|(k, _)| *k == key).map(|(_, l)| l)
}

fn bare(key: &str) -> &str {
    key.rsplit_once('.').map(|x| x.1).unwrap_or(key)
}

/// Label of a (possibly namespaced) key; unknown keys give an empty label.
pub fn field(key: &str) -> Label {
    find(key).or_else(|| find(bare(key))).copied().unwrap_or(Label { key: "", title: "", help: "", unit: "", example: "" })
}

/// Whether a key has an explicit label (no raw key would leak).
pub fn has(key: &str) -> bool {
    find(key).is_some() || find(bare(key)).is_some()
}

/// The display title of a key (humanised when unknown).
pub fn title(key: &str) -> String {
    let l = field(key);
    if l.title.is_empty() {
        humanize(bare(key))
    } else {
        l.title.to_string()
    }
}

/// Tooltip: help, unit, and the technical key for power users.
pub fn tooltip(key: &str) -> String {
    let l = field(key);
    let mut t = String::new();
    if !l.help.is_empty() {
        t.push_str(l.help);
    }
    if !l.unit.is_empty() {
        t.push_str(&format!(" ({})", l.unit));
    }
    if !t.is_empty() {
        t.push('\n');
    }
    t.push_str(&format!("JSON key: {}", bare(key)));
    t
}

/// Friendly name for messages: `Learning rate (lr)`.
pub fn named(key: &str) -> String {
    format!("{} ({})", title(key), bare(key))
}

/// `camelCase` / `snake_case` → `Sentence case`.
pub fn humanize(key: &str) -> String {
    let mut words: Vec<String> = Vec::new();
    let mut cur = String::new();
    for ch in key.chars() {
        if ch == '_' || ch == '-' || ch == ' ' {
            if !cur.is_empty() {
                words.push(std::mem::take(&mut cur));
            }
        } else if ch.is_uppercase() && !cur.is_empty() && !cur.chars().last().is_some_and(char::is_uppercase) {
            words.push(std::mem::take(&mut cur));
            cur.push(ch.to_ascii_lowercase());
        } else {
            cur.push(ch.to_ascii_lowercase());
        }
    }
    if !cur.is_empty() {
        words.push(cur);
    }
    let mut s = words.join(" ");
    if let Some(f) = s.get_mut(0..1) {
        f.make_ascii_uppercase();
    }
    s
}

/// `(field, raw value, label)` for enumerations.
const VALUES: &[(&str, &str, &str)] = &[
    ("router.policy", "0", "Shortest path (routing table)"),
    ("router.policy", "1", "Equal-cost multipath (ECMP)"),
    ("settings.routing.failover.revert", "never", "Never (until the next deployment)"),
    ("settings.routing.failover.revert", "auto", "Automatically when the link is back"),
    ("qos.dropPolicy", "tail", "Drop the newest (tail)"),
    ("qos.dropPolicy", "head", "Drop the oldest (head)"),
    ("source.policy", "0", "Broadcast to all workers"),
    ("source.policy", "1", "Round robin"),
    ("source.policy", "2", "Random"),
    ("source.type", "0", "CSV file"),
    ("source.type", "1", "Synthetic stream"),
    ("source.type", "2", "Live sensor"),
    ("infraType", "0", "Legacy OpenNN format"),
    ("infraType", "1", "Legacy Wolfram format"),
    ("infraType", "2", "libtorch"),
    ("infraType", "torch", "libtorch"),
    ("infraType", "3", "ONNX Runtime"),
    ("infraType", "onnx", "ONNX Runtime"),
    ("distributedSystemType", "0", "None (independent)"),
    ("distributedSystemType", "1", "Federated client (FedAvg)"),
    ("distributedSystemType", "2", "Federated server (FedAvg)"),
    ("distributedSystemType", "3", "Federated client (weighted, classification)"),
    ("distributedSystemType", "4", "Federated server (weighted, classification)"),
    ("distributedSystemType", "5", "Federated autoencoder client"),
    ("distributedSystemType", "6", "Federated autoencoder server"),
    ("distributedSystemType", "7", "Tiles"),
    ("optimizer", "sgd", "Stochastic gradient descent (SGD)"),
    ("optimizer", "adam", "Adam"),
    ("optimizer", "adamw", "AdamW"),
    ("optimizer", "rmsprop", "RMSprop"),
    ("optimizer", "adagrad", "Adagrad"),
    ("optimizer", "lbfgs", "L-BFGS"),
    ("optimizer", "adamax", "Adamax"),
    ("optimizer", "nadam", "NAdam"),
    ("optimizer", "radam", "RAdam"),
    ("optimizer", "adadelta", "Adadelta"),
    ("optimizer", "lion", "Lion"),
    ("loss", "mse", "Mean squared error (MSE)"),
    ("loss", "l1", "Mean absolute error (L1)"),
    ("loss", "smooth_l1", "Smooth L1"),
    ("loss", "huber", "Huber"),
    ("loss", "cross_entropy", "Cross-entropy"),
    ("loss", "bce", "Binary cross-entropy"),
    ("loss", "bce_logits", "Binary cross-entropy (with logits)"),
    ("loss", "nll", "Negative log-likelihood"),
    ("loss", "kl_div", "KL divergence"),
    ("device", "auto", "Auto"),
    ("device", "cpu", "CPU"),
    ("device", "cuda", "CUDA GPU"),
    ("device", "cuda:0", "CUDA GPU 0"),
    ("device", "cuda:1", "CUDA GPU 1"),
    ("device", "mps", "Apple GPU (MPS)"),
    ("execution_provider", "auto", "Auto"),
    ("execution_provider", "cpu", "CPU"),
    ("execution_provider", "coreml", "Apple CoreML"),
    ("execution_provider", "cuda", "NVIDIA CUDA"),
    ("execution_provider", "tensorrt", "NVIDIA TensorRT"),
    ("graph_optimization", "all", "All optimizations"),
    ("graph_optimization", "extended", "Extended"),
    ("graph_optimization", "basic", "Basic"),
    ("graph_optimization", "disabled", "Disabled"),
    ("experimentType", "classification", "Classification"),
    ("experimentType", "regression", "Regression"),
    ("experimentType", "autoencoder", "Autoencoder"),
    ("experimentType", "ae_classifier", "Autoencoder classifier"),
    ("experimentType", "forecasting", "Forecasting"),
    ("experimentType", "approximation", "Function approximation"),
    ("apply_to", "training", "Training phases only"),
    ("apply_to", "all", "All phases"),
    ("model_dtype", "auto", "Auto"),
    ("model_dtype", "float32", "Float32"),
    ("model_dtype", "float16", "Float16 (half)"),
    ("model_dtype", "bfloat16", "BFloat16"),
    ("model_dtype", "match_input", "Match the incoming data"),
    ("nerltensorType", "float", "Float32"),
    ("nerltensorType", "double", "Float64"),
    ("nerltensorType", "int32", "Int32"),
    ("nerltensorType", "int16", "Int16"),
    ("nerltensorType", "float16", "Float16 (half)"),
    ("nerltensorType", "bfloat16", "BFloat16"),
    ("nerltensorType", "uint8", "UInt8"),
    ("nerltensorType", "int8", "Int8"),
    ("w_init_rand", "True", "Yes"),
    ("w_init_rand", "False", "No"),
    ("lr_scheduler", "none", "Constant"),
    ("lr_scheduler", "step", "Step decay"),
    ("lr_scheduler", "multistep", "Multi-step decay"),
    ("lr_scheduler", "exponential", "Exponential decay"),
    ("lr_scheduler", "cosine", "Cosine annealing"),
    ("lr_scheduler", "cosine_warm_restarts", "Cosine with warm restarts"),
    ("lr_scheduler", "onecycle", "One-cycle"),
    ("lr_scheduler", "plateau", "Reduce on plateau"),
    ("lr_scheduler", "linear_warmup", "Linear warm-up only"),
    ("init", "default", "Framework default"),
    ("init", "xavier_uniform", "Xavier (uniform)"),
    ("init", "xavier_normal", "Xavier (normal)"),
    ("init", "kaiming_uniform", "Kaiming / He (uniform)"),
    ("init", "kaiming_normal", "Kaiming / He (normal)"),
    ("init", "orthogonal", "Orthogonal"),
    ("init", "zeros", "Zeros"),
    ("line_search_fn", "none", "None"),
    ("line_search_fn", "strong_wolfe", "Strong Wolfe"),
    ("lr_scheduler_step", "batch", "Every batch"),
    ("lr_scheduler_step", "epoch", "Every epoch"),
    ("method", "contiguous", "Contiguous slices"),
    ("method", "iid", "IID shuffle"),
    ("method", "dirichlet", "Non-IID (Dirichlet)"),
    ("method", "shards", "Label shards"),
    ("paradigm", "federated", "Federated"),
    ("paradigm", "hierarchical", "Hierarchical"),
    ("paradigm", "gossip", "Gossip (decentralised)"),
    ("paradigm", "fusion", "Fusion (ensemble)"),
    ("strategy", "fedavg", "FedAvg"),
    ("strategy", "fedavgm", "FedAvg with momentum"),
    ("strategy", "fedprox", "FedProx"),
    ("strategy", "fedadam", "FedAdam"),
    ("strategy", "fedyogi", "FedYogi"),
    ("strategy", "fedadagrad", "FedAdagrad"),
    ("strategy", "median", "Coordinate-wise median"),
    ("strategy", "trimmed_mean", "Trimmed mean"),
    ("strategy", "krum", "Krum"),
    ("strategy", "multi_krum", "Multi-Krum"),
    ("strategy", "sum_prob", "Soft voting (mean probability)"),
    ("strategy", "majority", "Majority vote"),
    ("weighting", "num_samples", "By number of samples"),
    ("weighting", "uniform", "Equal weights"),
    ("weighting", "label_counts", "By label counts"),
    ("on_wait", "buffer", "Buffer incoming batches"),
    ("on_wait", "block", "Pause"),
    ("on_wait", "continue", "Keep training"),
    ("round.mode", "sync", "Synchronous rounds"),
    ("round.mode", "buffered", "Buffered, asynchronous (FedBuff)"),
    ("staleness_weighting", "polynomial", "Polynomial (1+s)^-alpha"),
    ("staleness_weighting", "constant", "Constant (no discount)"),
    ("staleness_weighting", "hinge", "Hinge"),
    ("mode", "none", "Off"),
    ("mode", "central", "Central (server adds noise)"),
    ("mode", "local", "Local (clients add noise)"),
    ("uplink", "none", "Full precision"),
    ("uplink", "float16", "Float16 (half the traffic)"),
    ("uplink", "bfloat16", "BFloat16 (half the traffic)"),
    ("uplink", "int8", "Int8 (a quarter of the traffic)"),
    ("uplink", "int8_stochastic", "Int8, stochastic rounding (a quarter of the traffic)"),
    ("uplink", "topk", "Top-k coordinates of the change"),
    ("uplink", "randk", "Random k coordinates of the change"),
    ("uplink", "delta_int8", "Int8 change (a quarter of the traffic)"),
    ("downlink", "none", "Full precision"),
    ("downlink", "float16", "Float16 (half the traffic)"),
    ("downlink", "bfloat16", "BFloat16 (half the traffic)"),
    ("downlink", "delta_int8", "Int8 change, exact on clients (a quarter of the traffic)"),
    ("final_consensus", "none", "Off (each peer keeps its model)"),
    ("final_consensus", "average", "Average (same model everywhere)"),
    ("graph", "ring", "Ring"),
    ("graph", "full", "Everyone with everyone"),
    ("graph", "k_regular", "k-regular"),
    ("graph", "connection_map", "Follow the connection map"),
    ("eval_model", "global", "Global model"),
    ("eval_model", "local", "Local model"),
    ("phaseType", "training", "Training"),
    ("phaseType", "prediction", "Prediction"),
    ("pt_format", "torchscript", "TorchScript"),
    ("pt_format", "state_dict", "State dict"),
    ("pt_format", "onnx", "ONNX"),
    ("settings.transport.wire", "legacy", "Legacy (HTTP per message)"),
    ("settings.transport.wire", "frame", "Frames (chunked, traffic classes)"),
    ("settings.results.format", "auto", "Automatic"),
    ("settings.results.format", "json", "JSON"),
    ("settings.results.format", "nres1", "Binary (NRES v1)"),
    ("link.lossClasses", "control", "Control"),
    ("link.lossClasses", "fl", "Federated updates"),
    ("link.lossClasses", "data", "Data batches"),
    ("link.lossClasses", "bulk", "Bulk transfers"),
];

/// Friendly label of an enum value (`raw` unchanged when unknown).
pub fn value(field: &str, raw: &str) -> String {
    VALUES
        .iter()
        .find(|(f, r, _)| *f == field && *r == raw)
        .or_else(|| VALUES.iter().find(|(f, r, _)| *f == bare(field) && *r == raw))
        .map(|(_, _, l)| l.to_string())
        .unwrap_or_else(|| raw.to_string())
}

/// Friendly name of a torch DSL layer (empty when unknown).
pub fn layer(name: &str) -> &'static str {
    match name {
        "linear" => "Fully connected (Linear)",
        "bilinear" => "Bilinear",
        "conv1d" => "1D convolution",
        "conv2d" => "2D convolution",
        "conv3d" => "3D convolution",
        "conv_transpose1d" => "1D transposed convolution",
        "conv_transpose2d" => "2D transposed convolution",
        "maxpool1d" => "1D max pooling",
        "maxpool2d" => "Max pooling",
        "maxpool3d" => "3D max pooling",
        "avgpool1d" => "1D average pooling",
        "avgpool2d" => "Average pooling",
        "avgpool3d" => "3D average pooling",
        "adaptive_avgpool1d" => "Adaptive average pooling (1D)",
        "adaptive_avgpool2d" => "Adaptive average pooling",
        "adaptive_maxpool1d" => "Adaptive max pooling (1D)",
        "adaptive_maxpool2d" => "Adaptive max pooling",
        "batchnorm1d" => "Batch normalization (1D)",
        "batchnorm2d" => "Batch normalization",
        "batchnorm3d" => "Batch normalization (3D)",
        "layernorm" => "Layer normalization",
        "groupnorm" => "Group normalization",
        "instancenorm1d" => "Instance normalization (1D)",
        "instancenorm2d" => "Instance normalization",
        "dropout" => "Dropout",
        "dropout2d" => "Channel dropout",
        "alpha_dropout" => "Alpha dropout",
        "flatten" => "Flatten",
        "unflatten" => "Unflatten",
        "reshape" => "Reshape",
        "permute" => "Permute",
        "embedding" => "Embedding",
        "lstm" => "LSTM",
        "gru" => "GRU",
        "rnn" => "Recurrent (RNN)",
        "multihead_attention" => "Multi-head attention",
        "positional_encoding" => "Positional encoding",
        "transformer_encoder" => "Transformer encoder",
        "seq_pool" => "Sequence pooling",
        "relu" => "ReLU",
        "relu6" => "ReLU6",
        "leaky_relu" => "Leaky ReLU",
        "prelu" => "PReLU",
        "elu" => "ELU",
        "selu" => "SELU",
        "celu" => "CELU",
        "gelu" => "GELU",
        "silu" => "SiLU / Swish",
        "mish" => "Mish",
        "sigmoid" => "Sigmoid",
        "tanh" => "Tanh",
        "hardtanh" => "Hard tanh",
        "hardswish" => "Hard swish",
        "hardsigmoid" => "Hard sigmoid",
        "softplus" => "Softplus",
        "softsign" => "Softsign",
        "tanhshrink" => "Tanh shrink",
        "softmax" => "Softmax",
        "log_softmax" => "Log-softmax",
        "identity" => "Identity",
        _ => "",
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{collab, defs, sensor, torch_spec};

    /// Every key a form shows has an explicit friendly label (no raw key leaks).
    #[test]
    fn every_form_key_has_a_label() {
        let mut missing = Vec::new();
        let mut check = |k: &str| {
            if !has(k) {
                missing.push(k.to_string());
            }
        };
        for (k, _, _) in defs::TORCH_TRAIN_PARAMS.iter().chain(defs::ONNX_TRAIN_PARAMS) {
            check(k);
        }
        for (k, _) in defs::ONNX_TRAINING_ARTIFACTS {
            check(k);
        }
        for s in crate::nerl_settings::SPECS {
            check(&s.label_key());
        }
        for p in crate::links::LINK_PROPS {
            check(&format!("link.{p}"));
        }
        check("onnx_fp16_path");
        check("onnx_training_artifacts.directory");
        for (_, fields) in collab::SECTIONS {
            for f in *fields {
                check(f.key);
            }
        }
        for s in collab::STRATEGIES.iter().chain(collab::FUSION_METHODS) {
            for (k, _, _) in collab::strategy_params(s) {
                check(&format!("strategy.{k}"));
            }
        }
        for d in sensor::DRIVERS {
            for (k, _, _) in d.fields.iter().chain(sensor::COMMON_FIELDS) {
                check(k);
            }
        }
        for d in torch_spec::CATALOG {
            assert!(!layer(d.name).is_empty(), "layer {} has no friendly name", d.name);
            for p in d.params {
                check(&format!("dsl.{}", p.key));
            }
        }
        for k in [
            "settings.frequency",
            "settings.batchSize",
            "port",
            "server.args",
            "mainServer",
            "apiServer",
            "api.port",
            "api.args",
            "ipv4",
            "entities",
            "router.policy",
            "router.failover",
            "router.qos",
            "qos.classWeights",
            "qos.classWeights.control",
            "qos.classWeights.fl",
            "qos.classWeights.data",
            "qos.classWeights.bulk",
            "qos.dropPolicy",
            "qos.dropPolicy.data",
            "qos.dropPolicy.bulk",
            "qos.maxQueueDelayMs",
            "qos.maxQueueDelayMs.data",
            "qos.maxQueueDelayMs.bulk",
            "routing.linkCosts",
            "routing.staticRoutes",
            "routing.nextHopWeights",
            "link.cost",
            "route.destination",
            "route.nextHop",
            "source.policy",
            "source.frequency",
            "source.epochs",
            "source.type",
            "source.args",
            "workers",
            "model_sha",
            "infraType",
            "distributedSystemType",
            "distributedSystemToken",
            "distributedSystemArgs",
            "pt_path",
            "pt_format",
            "pt_checksum",
            "pt_description",
            "torch_model_spec",
            "onnx_path",
            "onnx_checksum",
            "onnx_training_artifacts",
            "modelType",
            "modelArgs",
            "lossMethod",
            "lossArgs",
            "optimizerArgs",
            "experimentName",
            "experimentType",
            "csvFilePath",
            "numOfFeatures",
            "numOfLabels",
            "headersNames",
            "startingSample",
            "numOfBatches",
            "nerltensorType",
            "method",
            "alpha",
            "shards_per_source",
            "label_columns",
            "seed",
            "paradigm",
            "token",
            "strategy",
        ] {
            check(k);
        }
        assert!(missing.is_empty(), "keys without a friendly label: {missing:?}");
    }

    #[test]
    fn values_and_titles() {
        assert_eq!(title("lr"), "Learning rate");
        assert_eq!(title("source.policy"), "Sending policy");
        assert_eq!(value("source.policy", "0"), "Broadcast to all workers");
        assert_eq!(value("router.policy", "0"), "Shortest path (routing table)");
        assert_eq!(value("router.policy", "1"), "Equal-cost multipath (ECMP)");
        for (_, code) in defs::ROUTER_POLICIES {
            assert!(VALUES.iter().any(|(f, raw, _)| *f == "router.policy" && raw == code), "router policy {code} has no friendly value");
        }
        assert_eq!(value("settings.routing.failover.revert", "auto"), "Automatically when the link is back");
        assert_eq!(value("optimizer", "unknown_opt"), "unknown_opt");
        assert!(tooltip("lr").ends_with("JSON key: lr"));
        assert_eq!(named("train.epochs"), "Local epochs per batch (epochs)");
        assert_eq!(humanize("numOfBatches"), "Num of batches");
        // context-qualified keys win over the bare key
        assert_eq!(title("workers"), "Hosted workers");
        assert_eq!(title("piece.workers"), "Target workers");
        assert!(tooltip("piece.workers").ends_with("JSON key: workers"));
        assert_eq!(value("experimentType", "ae_classifier"), "Autoencoder classifier");
        assert_eq!(value("apply_to", "all"), "All phases");
        for t in defs::TORCH_OPTIMIZERS {
            assert_ne!(value("optimizer", t), *t, "{t} has no friendly value");
        }
        for t in defs::TORCH_LOSSES {
            assert_ne!(value("loss", t), *t, "{t} has no friendly value");
        }
        for t in defs::NERLTENSOR_TYPES {
            assert_ne!(value("nerltensorType", t), *t);
        }
    }
}
