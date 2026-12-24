/* ==========================================================================
   architecture.js — the interactive architecture explorer of the landing page.

   Entities are the apps' bubble spheres joined by glassy tubes (js/bubbles.js).
   Two views: the whole cluster, and (new in 1.7.3) NerlWorld on your computer
   driving a main server on another host over SSH. A walk-through animates
   what happens when you press Run; clicking an entity explains it.
   Keyboard: Tab / arrow keys move between entities, Enter or Space selects.
   Reduced motion: no travelling pulses; the routes of each step light up.
   Facts are taken from the repository (src_erl, src_py, src_rs, docs/RemoteController.md).
   Author: David Leon
   ========================================================================== */

import { ensureDefs, bubble, tube, esc } from './bubbles.js';

export const ENTITIES = {
  designer: {
    title: 'NerlDesigner', plain: 'Where you draw your cluster: which machines take part, what runs on each, and what every model looks like.',
    tags: [['Rust', ''], ['desktop app', 'new']],
    body: 'Native desktop app for designing clusters: devices, entities and router links on a canvas, worker models with a layer designer, the experiment flow, federated collaborations and per-link network emulation, validated live. It writes the same JSON files the platform reads; "Run in NerlWorld" hands the project over to its sibling app.',
    where: ['src_rs/nerl_designer/', 'src_rs/nerl_model/'],
    config: 'Produces dc_*.json, conn_*.json, exp_*.json',
    talks: 'JSON configs',
  },
  json: {
    title: 'JSON configs', plain: 'Three plain files describe a whole experiment. Everything else reads them.',
    tags: [['JSON', '']],
    body: 'The distributed configuration (devices, entities, ports, workers and model definitions), the connection map (the links between entities) and the experiment flow (dataset, phases and which source feeds which workers).',
    where: ['inputJsonsFiles/DistributedConfig/', 'inputJsonsFiles/ConnectionMap/', 'inputJsonsFiles/experimentsFlow/'],
    config: 'A workspace folder, or ~/.nerlnet/settings.json "json_dirs"',
    talks: 'NerlWorld or Jupyter, which send them through the main server\'s API endpoint',
  },
  world: {
    title: 'NerlWorld', plain: 'The control room: it checks your setup, starts the experiment, shows it live and keeps every run so you can compare.',
    tags: [['Rust', ''], ['desktop app', 'new']],
    body: 'Prepare, run, monitor and compare experiments. It checks the workspace, brings devices up on this machine or over SSH, finds Nerlnet hosts on the LAN, drives the main server through its API endpoint and keeps every run with its configuration. New in 1.7.3: the main server can run on another host, reached over SSH.',
    where: ['src_rs/nerl_world/', 'src_rs/nerl_model/'],
    config: 'A workspace folder with a dc_ / conn_ / exp_ set (nerlworld.json)',
    talks: 'The API endpoint (directly, or through nerlnet bridge over SSH); devices over SSH; LAN discovery',
  },
  python: {
    title: 'Python API · Jupyter', plain: 'The same control from code, for scripts and notebooks.',
    tags: [['Python', ''], ['scripts & notebooks', '']],
    body: 'ApiServer.initialization() picks the three JSON files, send_jsons_to_devices() deploys them and run_all_experiment_phases() runs every phase and returns statistics for loss, confusion matrices, communication and federated rounds.',
    where: ['src_py/apiServer/', 'examples/'],
    config: 'ApiServer.initialization(name, dc, conn, exp, csv)',
    talks: 'The main server, through its API endpoint',
  },
  api: {
    title: 'API endpoint', plain: 'The front door of the main server: experiments come in here and results go out here.',
    tags: [['Python', ''], ['part of the main server', '']],
    body: 'The Python ApiServer, a process with its own port on the main server\'s device. It parses the JSONs, sends them to every device, ships dataset pieces to sources, steps through the phases and receives results to build statistics.',
    where: ['src_py/apiServer/apiServer.py', 'src_py/apiServer/transmitter.py', 'src_py/apiServer/receiver.py'],
    config: '"apiServer": { "port": … }, listed on the main server\'s device',
    talks: 'The main server and every device over HTTP; NerlWorld, Jupyter and scripts',
  },
  main: {
    title: 'Main server', plain: 'The conductor: it tells everyone when to start, when to stop and when to report.',
    tags: [['Erlang', ''], ['gen_server', '']],
    body: 'Relays the API endpoint\'s commands (set phase, start casting, collect statistics) to the entities, keeps a list of who has not answered yet, forwards losses and predictions in chunks and aggregates communication statistics.',
    where: ['src_erl/NerlnetApp/src/MainServer/mainGenserver.erl'],
    config: '"mainServer": { "port": … }',
    talks: 'Its API endpoint, and every entity through the routers',
  },
  router: {
    title: 'Router', plain: 'The post office: it passes every message one hop closer to where it is going.',
    tags: [['Erlang', ''], ['gen_server', '']],
    body: 'Routers link to each other; each keeps a table of next hops from the connection map. Policy "0" takes the shortest path, policy "1" (ECMP) spreads destinations over equally short paths. With failover on, traffic is detoured around a dead link.',
    where: ['src_erl/NerlnetApp/src/Router/routerGenserver.erl', 'src_erl/NerlnetApp/src/nerlLinkSender.erl', 'docs/Routing.md'],
    config: '"routers": [{ "name", "port", "policy": "0" | "1" }] + connectionsMap',
    talks: 'Neighbouring routers, sources, clients, the main server',
  },
  source: {
    title: 'Source', plain: 'It turns a dataset or a live feed into a steady stream of batches.',
    tags: [['Erlang', ''], ['gen_statem', '']],
    body: 'Cuts its piece of the data into batches (NerlTensors) and sends them to its workers at a set frequency, for a number of epochs, by the casting, round-robin or random policy. Source types are CSV files, a synthetic stream and live sensors.',
    where: ['src_erl/NerlnetApp/src/Source/sourceStatem.erl', 'src_erl/NerlnetApp/src/Source/sourceSendingPolicies.erl'],
    config: '"sources": [{ "name", "port", "frequency", "policy", "epochs", "type" }]',
    talks: 'Workers, through routers and clients',
  },
  sensors: {
    title: 'Live sensors', plain: 'Real-time inputs: cameras, robots, anything that produces readings.',
    tags: [['source type 2', ''], ['live', 'new']],
    body: 'Live producers feed Nerlnet sources over TCP, UDP, HTTP, an in-process C plugin API or the Python SDK, so routing, sending policies and statistics apply to real-time inputs too.',
    where: ['src_cpp/source/', 'src_erl/NerlnetApp/src/Source/'],
    config: 'Attached to a source entity',
    talks: 'Sources',
  },
  client: {
    title: 'Client', plain: 'A team lead on one machine: it hosts workers and keeps them in step.',
    tags: [['Erlang', ''], ['gen_statem', '']],
    body: 'Switches its workers between training and prediction (and waits until every one has switched), hands each batch to the addressed worker, and sends losses, predictions and statistics back towards the main server.',
    where: ['src_erl/NerlnetApp/src/Client/clientStatem.erl'],
    config: '"clients": [{ "name", "port", "workers": "w1,w2" }]',
    talks: 'Its workers, routers',
  },
  worker: {
    title: 'Worker', plain: 'A neural network that learns from each batch it receives.',
    tags: [['Erlang', ''], ['gen_statem', ''], ['NIF', '']],
    body: 'Moves between training and prediction. The Erlang state machine receives batches and calls the C++ model through the NIF bridge; a batch that arrives while it is busy is dropped or buffered, and counted, one of the effects Nerlnet lets you measure.',
    where: ['src_erl/NerlnetApp/src/Bridge/onnWorkers/workerGeneric.erl'],
    config: '"workers": [{ "name", "model_sha" }] + "model_sha": { … }',
    talks: 'Its client; other workers via w2wCom',
  },
  ps: {
    title: 'Federated server', plain: 'In federated learning, the worker that blends everyone\'s updates into one shared model.',
    tags: [['collaborations', 'cyan'], ['w2wCom', '']],
    body: 'One worker is the server and the others are clients: after a number of local steps each client sends its update, the server aggregates them (FedAvg, FedProx, FedAdam, median, Krum …) in rounds and sends the new weights back, or, in buffered mode (FedBuff), every few updates without waiting for anyone. The way back can be int8 deltas that every client rebuilds exactly. Hierarchical, gossip and fusion paradigms are declared the same way.',
    where: ['src_erl/NerlnetApp/src/Bridge/Federated/nerlFedServer.erl', 'src_erl/NerlnetApp/src/Bridge/Common/w2wCom.erl'],
    config: '"collaborations": [{ "paradigm": "federated", "roles": { "server", "clients" }, "strategy": … }]',
    talks: 'Federated client workers',
  },
  nif: {
    title: 'NIF bridge', plain: 'The bridge between Erlang and C++: batches and model weights cross here.',
    tags: [['Erlang', ''], ['C++', '']],
    body: 'A worker calls native functions (train, predict, get and set weights) loaded into the Erlang VM as NIFs. Batches and weights cross the boundary as NerlTensors, including float16, bfloat16, uint8 and int8.',
    where: ['src_cpp/torchBridge/', 'src_cpp/onnxBridge/', 'src_cpp/nerltensor/', 'src_erl/NerlnetApp/src/Bridge/'],
    config: '"infraType" per model selects the bridge (torch | onnx)',
    talks: 'Worker state machines and the C++ engines',
  },
  cpp: {
    title: 'C++ engines', plain: 'The engines that actually train and predict: libtorch or ONNX Runtime.',
    tags: [['C++', ''], ['libtorch', ''], ['ONNX Runtime', '']],
    body: 'libtorch workers (the default) build models from a layer spec or load TorchScript and run on CPU, CUDA or Apple MPS; ONNX Runtime workers load ONNX models on CPU, CoreML or CUDA, with on-device training on training builds.',
    where: ['src_cpp/torchBridge/', 'src_cpp/onnxBridge/'],
    config: '"infraType" (torch | onnx), torch_model_spec or a model file',
    talks: 'The NIF bridge',
  },
  bridge: {
    title: 'nerlnet bridge', plain: 'NerlWorld\'s helper on the remote host, started over SSH for each run.',
    tags: [['Python', ''], ['new in 1.7.3', 'new']],
    body: 'NerlWorld logs in with your SSH keys (BatchMode, never a password) and starts nerlnet bridge on the main server\'s host. Only protocol lines (events of a few hundred bytes) and the inputs cross the SSH connection; inputs are uploaded once into a cache keyed by sha256 and verified on the host.',
    where: ['src_py/nerlWorldBridge/', 'scripts/nerlnet_bridge.sh', 'docs/RemoteController.md'],
    config: 'Doctor › Main server connection › SSH host ("controller" in nerlworld.json), or --controller ssh://user@host:port',
    talks: 'NerlWorld over ssh (NDJSON on stdin/stdout); the run host and the API endpoint on the host',
  },
  runhost: {
    title: 'Run host', plain: 'It owns the remote run, apart from the SSH login, so the run keeps going when the connection drops.',
    tags: [['Python', ''], ['new in 1.7.3', 'new']],
    body: 'Started detached from the SSH login for each run. It numbers and keeps every event in events.ndjson and never cancels the run because NerlWorld went away. When NerlWorld reconnects (it retries after 2, 4, 8 … 60 s, for 30 minutes) or you press Reattach, the host replays what was missed. One run per host at a time.',
    where: ['src_py/nerlWorldBridge/runhost.py', 'docs/RemoteController.md'],
    config: '"detach": true (default), "idle_exit_min" in the controller settings',
    talks: 'The bridge (NerlWorld attaches through it) and the API endpoint',
  },
  results: {
    title: 'Run folder', plain: 'Your local copy of every run: results come back here, so Results, Compare and Export work as usual.',
    tags: [['workspace', '']],
    body: 'For a remote run, results.json and the phase CSV files are copied back and verified by sha256. The manifest records the host, the run id and the remote Nerlnet and Python versions; remote.json lets you reattach after NerlWorld restarts (Runs › Remote runs).',
    where: ['<workspace>/results/<run>/', 'src_rs/nerl_world/'],
    config: 'results_dir in nerlworld.json',
    talks: 'NerlWorld',
  },
};

/* ------------------------------------------------------------ layouts: wide (desktop) and tall (phones) */
const N = (id, key, x, y, r, kind, label, sub, extra = {}) => ({ id, key, x, y, r, kind, label, sub, ...extra });

const CLUSTER = {
  wide: {
    w: 1000, h: 720,
    zones: [
      { x: 14, y: 12, w: 972, h: 150, label: 'Your computer' },
      { x: 14, y: 184, w: 760, h: 526, label: 'Nerlnet cluster · Erlang/OTP · one machine or many' },
      { x: 790, y: 184, w: 196, h: 526, label: 'Inside a worker', cls: 'zone--inset' },
    ],
    nodes: [
      N('designer', 'designer', 110, 84, 26, 'app', 'NerlDesigner', 'design', { icon: 'designer' }),
      N('json', 'json', 316, 84, 22, 'device', 'JSON configs', 'dc_ · conn_ · exp_', { icon: 'file' }),
      N('world', 'world', 540, 84, 28, 'app', 'NerlWorld', 'run & compare', { lp: 'right' }),
      N('python', 'python', 800, 84, 22, 'device', 'Python · Jupyter', 'scripts & notebooks', { icon: 'py' }),
      N('main', 'main', 170, 300, 30, 'main', 'Main server', 'mainGenserver'),
      N('api', 'api', 286, 254, 17, 'api', 'API endpoint', 'part of the main server', { lp: 'right' }),
      N('r1', 'router', 400, 310, 20, 'router', 'router_1', '', { lp: 'right' }),
      N('r2', 'router', 300, 424, 20, 'router', 'router_2', '', { lp: 'left' }),
      N('r4', 'router', 500, 424, 20, 'router', 'router_4', '', { lp: 'right' }),
      N('r3', 'router', 400, 530, 20, 'router', 'router_3', '', { lp: 'right' }),
      N('source', 'source', 590, 270, 24, 'source', 'source_1', 'batches'),
      N('sensors', 'sensors', 712, 270, 19, 'sensor', 'Live sensors', 'TCP · UDP · HTTP'),
      N('c1', 'client', 250, 600, 22, 'client', 'client_1', '', { lp: 'left' }),
      N('c2', 'client', 560, 600, 22, 'client', 'client_2', '', { lp: 'right' }),
      N('w1', 'worker', 120, 650, 17, 'worker', 'worker_1', '', { lp: 'left' }),
      N('w2', 'worker', 250, 668, 17, 'worker', 'worker_2', '', { lp: 'below-r' }),
      N('w3', 'worker', 560, 668, 17, 'worker', 'worker_3', '', { lp: 'below-r' }),
      N('fed', 'ps', 690, 650, 19, 'fed', 'fed_server', 'a worker', { lp: 'right' }),
      N('iw', 'worker', 838, 280, 24, 'worker', 'workerGeneric', 'Erlang state machine', { lp: 'below' }),
      N('nif', 'nif', 838, 430, 24, 'nif', 'NIF bridge', 'NerlTensors cross here', { lp: 'below' }),
      N('cpp', 'cpp', 838, 580, 26, 'engine', 'C++ engine', 'libtorch · ONNX Runtime', { lp: 'below' }),
    ],
    links: [['designer', 'json'], ['json', 'world'], ['world', 'api'], ['python', 'api'], ['api', 'main'], ['main', 'r1'],
      ['r1', 'source'], ['source', 'sensors'], ['r1', 'r2'], ['r2', 'r3'], ['r3', 'r4'], ['r4', 'r1'],
      ['r3', 'c1'], ['r3', 'c2'], ['c1', 'w1'], ['c1', 'w2'], ['c2', 'w3'], ['c2', 'fed'], ['iw', 'nif'], ['nif', 'cpp']],
    zoom: ['w3', 'iw'],
    notes: [[404, 176, 'HTTP', 'end'], [452, 380, 'ECMP: two equal paths', 'start'], [880, 360, 'NIF calls', 'start'], [880, 510, 'train · predict', 'start']],
  },
  tall: {
    w: 420, h: 1240,
    zones: [
      { x: 8, y: 8, w: 404, h: 262, label: 'Your computer' },
      { x: 8, y: 292, w: 404, h: 690, label: 'Nerlnet cluster' },
      { x: 8, y: 1000, w: 404, h: 232, label: 'Inside a worker', cls: 'zone--inset' },
    ],
    nodes: [
      N('designer', 'designer', 100, 80, 24, 'app', 'NerlDesigner', 'design', { icon: 'designer' }),
      N('json', 'json', 310, 80, 22, 'device', 'JSON configs', 'dc_ · conn_ · exp_', { icon: 'file' }),
      N('world', 'world', 100, 196, 26, 'app', 'NerlWorld', 'run & compare'),
      N('python', 'python', 310, 196, 22, 'device', 'Python · Jupyter', 'notebooks', { icon: 'py' }),
      N('main', 'main', 110, 380, 28, 'main', 'Main server', 'mainGenserver'),
      N('api', 'api', 210, 340, 15, 'api', 'API endpoint', '', { lp: 'right' }),
      N('r1', 'router', 210, 500, 19, 'router', 'router_1', '', { lp: 'left' }),
      N('r2', 'router', 110, 610, 19, 'router', 'router_2', '', { lp: 'left' }),
      N('r4', 'router', 310, 610, 19, 'router', 'router_4', '', { lp: 'right' }),
      N('r3', 'router', 210, 720, 19, 'router', 'router_3', '', { lp: 'left' }),
      N('source', 'source', 340, 470, 22, 'source', 'source_1', ''),
      N('sensors', 'sensors', 368, 392, 16, 'sensor', 'Live sensors', ''),
      N('c1', 'client', 110, 800, 20, 'client', 'client_1', '', { lp: 'left' }),
      N('c2', 'client', 310, 800, 20, 'client', 'client_2', '', { lp: 'right' }),
      N('w1', 'worker', 50, 900, 16, 'worker', 'worker_1', ''),
      N('w2', 'worker', 150, 900, 16, 'worker', 'worker_2', ''),
      N('w3', 'worker', 260, 900, 16, 'worker', 'worker_3', ''),
      N('fed', 'ps', 360, 900, 17, 'fed', 'fed_server', ''),
      N('iw', 'worker', 90, 1066, 20, 'worker', 'workerGeneric', '', { lp: 'right' }),
      N('nif', 'nif', 90, 1130, 20, 'nif', 'NIF bridge', '', { lp: 'right' }),
      N('cpp', 'cpp', 90, 1196, 21, 'engine', 'C++ engine', 'libtorch · ONNX Runtime', { lp: 'right' }),
    ],
    links: [['designer', 'json'], ['json', 'world'], ['world', 'api'], ['python', 'api'], ['api', 'main'], ['main', 'r1'],
      ['r1', 'source'], ['source', 'sensors'], ['r1', 'r2'], ['r2', 'r3'], ['r3', 'r4'], ['r4', 'r1'],
      ['r3', 'c1'], ['r3', 'c2'], ['c1', 'w1'], ['c1', 'w2'], ['c2', 'w3'], ['c2', 'fed'], ['iw', 'nif'], ['nif', 'cpp']],
    zoom: null,
    notes: [],
  },
};

const REMOTE = {
  wide: {
    w: 1000, h: 600,
    zones: [
      { x: 14, y: 12, w: 270, h: 576, label: 'Your computer' },
      { x: 360, y: 12, w: 390, h: 576, label: 'Main server host · reached over SSH', cls: 'zone--host' },
      { x: 770, y: 12, w: 216, h: 576, label: 'The other devices' },
    ],
    nodes: [
      N('world', 'world', 150, 150, 32, 'app', 'NerlWorld', 'on your laptop'),
      N('results', 'results', 150, 440, 24, 'device', 'Run folder', 'Results · Compare · Export', { icon: 'folder' }),
      N('bridge', 'bridge', 470, 150, 26, 'host', 'nerlnet bridge', 'started over SSH', { lp: 'below-r' }),
      N('runhost', 'runhost', 470, 330, 26, 'host', 'Run host', 'events.ndjson', { icon: 'server', lp: 'below-r' }),
      N('api', 'api', 650, 250, 18, 'api', 'API endpoint', 'ApiServer'),
      N('main', 'main', 650, 440, 30, 'main', 'Main server', 'mainGenserver'),
      N('r1', 'router', 840, 300, 20, 'router', 'router_1', '', { lp: 'right' }),
      N('source', 'source', 900, 170, 22, 'source', 'source_1', ''),
      N('c1', 'client', 860, 450, 21, 'client', 'client_1', '', { lp: 'right' }),
      N('w1', 'worker', 900, 540, 16, 'worker', 'worker_1', '', { lp: 'right' }),
    ],
    links: [['world', 'bridge', 'ssh'], ['world', 'results'], ['bridge', 'runhost'], ['runhost', 'api'], ['api', 'main'], ['main', 'r1'], ['r1', 'source'], ['r1', 'c1'], ['c1', 'w1']],
    notes: [[312, 128, 'ssh · keys only', 'middle'], [312, 182, 'events · commands', 'middle']],
    lock: [312, 150],
  },
  tall: {
    w: 420, h: 1000,
    zones: [
      { x: 8, y: 8, w: 404, h: 220, label: 'Your computer' },
      { x: 8, y: 300, w: 404, h: 400, label: 'Main server host · SSH', cls: 'zone--host' },
      { x: 8, y: 720, w: 404, h: 272, label: 'The other devices' },
    ],
    nodes: [
      N('world', 'world', 110, 110, 28, 'app', 'NerlWorld', 'your laptop'),
      N('results', 'results', 310, 110, 22, 'device', 'Run folder', 'results', { icon: 'folder' }),
      N('bridge', 'bridge', 110, 380, 24, 'host', 'nerlnet bridge', '', { lp: 'right' }),
      N('runhost', 'runhost', 110, 520, 24, 'host', 'Run host', 'events.ndjson', { icon: 'server', lp: 'right' }),
      N('api', 'api', 300, 470, 16, 'api', 'API endpoint', ''),
      N('main', 'main', 300, 620, 26, 'main', 'Main server', '', { lp: 'left' }),
      N('r1', 'router', 210, 800, 19, 'router', 'router_1', '', { lp: 'left' }),
      N('source', 'source', 340, 780, 20, 'source', 'source_1', ''),
      N('c1', 'client', 130, 900, 20, 'client', 'client_1', '', { lp: 'left' }),
      N('w1', 'worker', 300, 920, 16, 'worker', 'worker_1', ''),
    ],
    links: [['world', 'bridge', 'ssh'], ['world', 'results'], ['bridge', 'runhost'], ['runhost', 'api'], ['api', 'main'], ['main', 'r1'], ['r1', 'source'], ['r1', 'c1'], ['c1', 'w1']],
    notes: [[124, 266, 'ssh · keys only', 'start']],
    lock: [110, 266],
  },
};

/* ------------------------------------------------------------ the walk-throughs ("press Run") */
const RUN_CLUSTER = [
  { title: 'Deploy', text: 'You press Run in NerlWorld. It hands the three JSON files to the API endpoint, which sends them to every device. Each device starts its entities: a session begins.',
    routes: [['ctl', ['world', 'api', 'main']], ['ctl', ['api', 'main', 'r1', 'r2', 'r3', 'c1']], ['ctl', ['api', 'main', 'r1', 'source']], ['ctl', ['api', 'main', 'r1', 'r4', 'r3', 'c2']]] },
  { title: 'Phase', text: 'The main server announces the phase, "training". Each client switches its workers and waits until every one has really switched before it answers "ready".',
    routes: [['ctl', ['main', 'r1', 'r2', 'r3', 'c1', 'w1']], ['ctl', ['main', 'r1', 'r4', 'r3', 'c2', 'w3']], ['res', ['c1', 'r3', 'r2', 'r1', 'main']]] },
  { title: 'Data', text: 'The API endpoint ships source_1 its piece of the dataset; the source cuts it into batches. When everyone is ready, the main server says "start casting".',
    routes: [['ctl', ['api', 'main', 'r1', 'source']], ['dat', ['sensors', 'source']]] },
  { title: 'Stream', text: 'Batches flow from source_1 through the routers to the workers. With ECMP, batches for client_1 go round one side of the ring and those for client_2 round the other. Each worker trains through the NIF bridge on its C++ engine.',
    routes: [['dat', ['source', 'r1', 'r2', 'r3', 'c1', 'w1']], ['dat', ['source', 'r1', 'r4', 'r3', 'c2', 'w3']], ['dat', ['iw', 'nif', 'cpp']], ['fed', ['w2', 'c1', 'r3', 'c2', 'fed']]], loop: true },
  { title: 'Results', text: 'Losses and predictions travel back to the main server while the phase runs; at the end every entity reports its statistics. NerlWorld shows loss curves, accuracy and every message, byte and drop.',
    routes: [['res', ['w1', 'c1', 'r3', 'r2', 'r1', 'main', 'api', 'world']], ['res', ['w3', 'c2', 'r3', 'r4', 'r1', 'main']]] },
];

const RUN_REMOTE = [
  { title: 'Connect', text: 'NerlWorld logs in to the main server\'s host with your SSH key (never a password) and starts nerlnet bridge there. Nothing new listens on either computer.',
    routes: [['ctl', ['world', 'bridge']]], link: 'up' },
  { title: 'Upload inputs', text: 'Model files and the dataset are uploaded once, in chunks, into a cache on the host keyed by sha256 and verified there. A sweep of ten variants uploads them once.',
    routes: [['dat', ['world', 'bridge']], ['dat', ['world', 'bridge']]], link: 'up', badge: 'Uploading inputs', loop: true },
  { title: 'Run on the host', text: 'A run host, detached from the SSH login, owns the run. It drives the ApiServer and the main server, which run the cluster exactly as in a local run. Every event is numbered and kept, and streamed back to NerlWorld.',
    routes: [['ctl', ['bridge', 'runhost', 'api', 'main', 'r1', 'c1', 'w1']], ['dat', ['source', 'r1', 'c1', 'w1']], ['res', ['runhost', 'bridge', 'world']]], link: 'up', loop: true, seq: true },
  { title: 'Connection drops', text: 'The Wi-Fi goes, or you close the laptop. The run goes on: the run host never cancels a run because NerlWorld went away, and keeps numbering its events. NerlWorld shows "Connection lost – reconnecting" and tries again after 2, 4, 8 … 60 s.',
    routes: [['dat', ['source', 'r1', 'c1', 'w1']], ['res', ['w1', 'c1', 'r1', 'main', 'api', 'runhost']]], link: 'down', loop: true, seq: true, badge: 'Connection lost – reconnecting' },
  { title: 'Reattach', text: 'The connection is back (or you press Reattach, even from another computer). NerlWorld attaches from the last event it has; the host replays what was missed, then the live stream continues. Commands are resent with their ids and never run twice.',
    routes: [['res', ['runhost', 'bridge', 'world']], ['res', ['runhost', 'bridge', 'world']], ['res', ['runhost', 'bridge', 'world']], ['dat', ['source', 'r1', 'c1', 'w1']]], link: 'up', loop: true, seq: true, badge: 'Replaying missed events' },
  { title: 'Results', text: 'The result files are copied into the local run folder and verified by sha256. Results, Compare and Export work as for any run; the manifest records the host and the remote versions.',
    routes: [['res', ['runhost', 'bridge', 'world', 'results']]], link: 'up' },
];

const VIEWS = { cluster: { layout: CLUSTER, run: RUN_CLUSTER }, remote: { layout: REMOTE, run: RUN_REMOTE } };

/* ------------------------------------------------------------ rendering */
function labelFor(n) {
  const below = n.lp === undefined || n.lp === 'below' || n.lp === 'below-r';
  let x = n.x; let y = n.y + n.r + 17; let anchor = 'middle';
  if (n.lp === 'right') { x = n.x + n.r + 10; y = n.y + 1; anchor = 'start'; }
  if (n.lp === 'left') { x = n.x - n.r - 10; y = n.y + 1; anchor = 'end'; }
  if (n.lp === 'above') { y = n.y - n.r - (n.sub ? 22 : 10); }
  if (n.lp === 'below-r') { x = n.x + n.r * 0.2; }
  let s = `<text class="ax-name" x="${x}" y="${y}" text-anchor="${anchor}">${esc(n.label)}</text>`;
  if (n.sub) s += `<text class="ax-sub" x="${x}" y="${y + 14}" text-anchor="${anchor}">${esc(n.sub)}</text>`;
  return below || n.lp ? s : s;
}

function renderSVG(view, L) {
  const pos = Object.fromEntries(L.nodes.map((n) => [n.id, n]));
  let s = `<svg class="ax-svg" viewBox="0 0 ${L.w} ${L.h}" role="group" aria-label="${view === 'remote' ? 'NerlWorld on your computer driving a main server on another host over SSH' : 'The entities of a Nerlnet cluster and how they connect'}">`;
  L.zones.forEach((z) => {
    s += `<g class="zone ${z.cls || ''}" aria-hidden="true"><rect x="${z.x}" y="${z.y}" width="${z.w}" height="${z.h}" rx="18"/><text x="${z.x + 16}" y="${z.y + 24}">${esc(z.label)}</text></g>`;
  });
  s += '<g class="ax-links" aria-hidden="true">';
  L.links.forEach(([a, b, cls]) => {
    const A = pos[a]; const B = pos[b];
    s += tube(`M${A.x} ${A.y}L${B.x} ${B.y}`, cls || '', `${a}-${b}`);
  });
  if (L.zoom) {
    const A = pos[L.zoom[0]]; const B = pos[L.zoom[1]];
    s += `<path class="ax-zoom" d="M${A.x + A.r + 4} ${A.y - 6}C${A.x + 140} ${A.y - 60} ${B.x - 120} ${B.y + 140} ${B.x - B.r - 6} ${B.y + 8}"/>`;
  }
  s += '</g>';
  (L.notes || []).forEach(([x, y, t, a]) => { s += `<text class="ax-note" x="${x}" y="${y}" text-anchor="${a}" aria-hidden="true">${esc(t)}</text>`; });
  if (L.lock) {
    const [x, y] = L.lock;
    s += `<g class="ax-lock" aria-hidden="true"><circle cx="${x}" cy="${y}" r="13"/><g transform="translate(${x - 8} ${y - 8}) scale(.667)"><rect x="4.5" y="10.5" width="15" height="10" rx="2.4"/><path d="M8 10.5V7.8a4 4 0 0 1 8 0v2.7"/></g></g>`;
  }
  s += '<g class="ax-nodes">';
  L.nodes.forEach((n) => {
    const e = ENTITIES[n.key];
    s += `<g class="ax-node" data-entity="${n.key}" data-id="${n.id}" tabindex="0" role="button" aria-pressed="false" aria-label="${esc(n.label)}${n.sub ? ` ${esc(n.sub)}` : ''}: ${esc(e.plain)}">`;
    s += `<circle class="ax-ring" cx="${n.x}" cy="${n.y}" r="${n.r + 7}"/>`;
    s += bubble(n.x, n.y, n.r, n.kind, { icon: n.icon });
    s += labelFor(n);
    s += '</g>';
  });
  s += '</g><g class="ax-fx" aria-hidden="true"></g>';
  if (view === 'remote') {
    const W = pos.world;
    s += `<g class="ax-badge" aria-hidden="true" transform="translate(${W.x} ${W.y - W.r - 22})"><rect x="-110" y="-14" width="220" height="26" rx="13"/><text x="0" y="4" text-anchor="middle"></text></g>`;
    const R = pos.runhost;
    s += `<g class="ax-seq" aria-hidden="true" transform="translate(${R.x} ${R.y - R.r - 18})"><text x="0" y="0" text-anchor="middle"></text></g>`;
  }
  return `${s}</svg>`;
}

function renderPanel(panel, key) {
  const e = ENTITIES[key];
  if (!e) return;
  const tags = e.tags.map(([t, kind]) => `<span class="tag${kind ? ` tag--${kind}` : ''}">${esc(t)}</span>`).join('');
  panel.innerHTML = `
    <div class="arch__lead">
      <span class="arch__hint">Selected</span>
      <h3>${esc(e.title)}</h3>
      <p class="arch__plain">${esc(e.plain)}</p>
      <div class="lang">${tags}</div>
      <p>${esc(e.body)}</p>
    </div>
    <dl>
      <div><dt>In the source tree</dt><dd><ul>${e.where.map((w) => `<li><code>${esc(w)}</code></li>`).join('')}</ul></dd></div>
      <div><dt>Configured by</dt><dd><code>${esc(e.config)}</code></dd></div>
      <div><dt>Talks to</dt><dd>${esc(e.talks)}</dd></div>
    </dl>`;
}

/* ------------------------------------------------------------ the explorer */
export function initArchitecture(root, { reduceMotion } = {}) {
  if (!root) return;
  ensureDefs();
  const stage = root.querySelector('.ax__stage');
  const panel = root.querySelector('#arch-panel');
  const caption = root.querySelector('.ax__caption');
  const stepsEl = root.querySelector('.ax__steps');
  const playBtn = root.querySelector('[data-ax="play"]');
  const prevBtn = root.querySelector('[data-ax="prev"]');
  const nextBtn = root.querySelector('[data-ax="next"]');
  const viewBtns = [...root.querySelectorAll('[data-view]')];
  const reduce = () => !!reduceMotion?.matches;

  const st = { view: 'cluster', shape: '', step: -1, selected: 'main', playing: false, timer: 0, loop: 0, seq: 1180, inView: false };

  const pathOf = (ids) => {
    const L = VIEWS[st.view].layout[st.shape];
    const pos = Object.fromEntries(L.nodes.map((n) => [n.id, n]));
    return ids.filter((id) => pos[id]).map((id, i) => `${i ? 'L' : 'M'}${pos[id].x} ${pos[id].y}`).join('');
  };

  const highlight = () => {
    const svg = stage.querySelector('svg');
    if (!svg) return;
    const step = VIEWS[st.view].run[st.step];
    svg.querySelectorAll('.tube').forEach((t) => t.classList.remove('is-lit', 'is-ctl', 'is-fed', 'is-res'));
    svg.querySelectorAll('.ax-node').forEach((n) => n.classList.remove('is-hot'));
    if (step) {
      step.routes.forEach(([kind, ids]) => {
        ids.forEach((id, i) => {
          svg.querySelector(`.ax-node[data-id="${id}"]`)?.classList.add('is-hot');
          if (!i) return;
          const a = ids[i - 1];
          const t = svg.querySelector(`.tube[data-link="${a}-${id}"], .tube[data-link="${id}-${a}"]`);
          if (t) t.classList.add('is-lit', `is-${kind}`);
        });
      });
      const ssh = svg.querySelector('.tube[data-link="world-bridge"]');
      if (ssh) ssh.classList.toggle('is-broken', step.link === 'down');
      if (ssh && step.link === 'down') ssh.classList.remove('is-lit');
      svg.querySelector('.ax-lock')?.classList.toggle('is-broken', step.link === 'down');
    } else {
      svg.querySelector('.tube[data-link="world-bridge"]')?.classList.remove('is-broken');
      svg.querySelector('.ax-lock')?.classList.remove('is-broken');
    }
    const badge = svg.querySelector('.ax-badge');
    if (badge) {
      badge.classList.toggle('is-on', !!step?.badge);
      badge.classList.toggle('is-warn', step?.link === 'down');
      badge.querySelector('text').textContent = step?.badge || '';
    }
    const seq = svg.querySelector('.ax-seq');
    if (seq) {
      seq.classList.toggle('is-on', !!step?.seq);
      seq.querySelector('text').textContent = step?.seq ? `event seq ${st.seq}` : '';
    }
  };

  const pulses = () => {
    const svg = stage.querySelector('svg');
    const step = VIEWS[st.view].run[st.step];
    if (!svg || !step || reduce() || !st.inView) return;
    const fx = svg.querySelector('.ax-fx');
    step.routes.forEach(([kind, ids], k) => {
      const d = pathOf(ids);
      const p = document.createElementNS('http://www.w3.org/2000/svg', 'path');
      p.setAttribute('d', d);
      const len = Math.max(1, ids.length - 1);
      setTimeout(() => {
        if (!p) return;
        fx.appendChild(p);
        p.setAttribute('class', 'ax-route');
        const dot = document.createElementNS('http://www.w3.org/2000/svg', 'circle');
        dot.setAttribute('r', kind === 'dat' ? '5' : '4.5');
        dot.setAttribute('class', `pulse pulse--${kind}`);
        fx.appendChild(dot);
        const total = p.getTotalLength();
        const ms = 420 * len + 300;
        const t0 = performance.now();
        const tick = (now) => {
          const t = Math.min(1, (now - t0) / ms);
          const pt = p.getPointAtLength(t * total);
          dot.setAttribute('cx', pt.x); dot.setAttribute('cy', pt.y);
          if (t < 1 && dot.isConnected) requestAnimationFrame(tick);
          else { dot.remove(); p.remove(); }
        };
        requestAnimationFrame(tick);
      }, k * 260);
    });
    if (step.seq) { st.seq += 3 + Math.floor(Math.random() * 4); highlight(); }
  };

  const renderSteps = () => {
    const run = VIEWS[st.view].run;
    stepsEl.innerHTML = run.map((s, i) => `<li><button type="button" data-step="${i}" aria-pressed="${i === st.step}"><span class="n">${i + 1}</span>${esc(s.title)}</button></li>`).join('');
    stepsEl.querySelectorAll('button').forEach((b) => b.addEventListener('click', () => { pause(); go(Number(b.dataset.step)); }));
  };

  const go = (i) => {
    const run = VIEWS[st.view].run;
    st.step = Math.max(-1, Math.min(run.length - 1, i));
    stepsEl.querySelectorAll('button').forEach((b) => b.setAttribute('aria-pressed', String(Number(b.dataset.step) === st.step)));
    const step = run[st.step];
    caption.innerHTML = step ? `<b>${st.step + 1}. ${esc(step.title)}.</b> ${esc(step.text)}` : (st.view === 'remote'
      ? 'NerlWorld stays on your computer; the main server, its API endpoint and the bridge run on another host you reach over SSH. Press <b>Play</b> to watch a run, a dropped connection and a reattach.'
      : 'Every entity is a small program that passes messages to the others. Press <b>Play</b> to watch what happens when you press Run, or click any bubble to meet it.');
    prevBtn.disabled = st.step <= 0;
    nextBtn.disabled = st.step >= run.length - 1;
    highlight();
    clearInterval(st.loop);
    if (step) {
      pulses();
      if (step.loop) st.loop = setInterval(pulses, 1500);
    }
  };

  const setPlayUi = () => {
    playBtn.setAttribute('aria-pressed', String(st.playing));
    playBtn.querySelector('span').textContent = st.playing ? 'Pause' : 'Play';
    playBtn.querySelector('[data-icon="play"]').hidden = st.playing;
    playBtn.querySelector('[data-icon="pause"]').hidden = !st.playing;
  };
  const pause = () => { st.playing = false; clearInterval(st.timer); setPlayUi(); };
  const play = () => {
    const run = VIEWS[st.view].run;
    st.playing = true; setPlayUi();
    if (st.step >= run.length - 1 || st.step < 0) go(0); else go(st.step + 1);
    clearInterval(st.timer);
    st.timer = setInterval(() => {
      if (st.step >= VIEWS[st.view].run.length - 1) { pause(); return; }
      go(st.step + 1);
    }, 5200);
  };

  const select = (key) => {
    st.selected = key;
    stage.querySelectorAll('.ax-node').forEach((n) => {
      const on = n.dataset.entity === key;
      n.classList.toggle('is-active', on);
      n.setAttribute('aria-pressed', String(on));
    });
    renderPanel(panel, key);
  };

  const draw = () => {
    const shape = stage.clientWidth < 640 ? 'tall' : 'wide';
    st.shape = shape;
    st.drawn = true;
    stage.innerHTML = renderSVG(st.view, VIEWS[st.view].layout[shape]);
    const nodes = [...stage.querySelectorAll('.ax-node')];
    nodes.forEach((n, i) => {
      n.addEventListener('click', () => select(n.dataset.entity));
      n.addEventListener('keydown', (ev) => {
        if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); select(n.dataset.entity); }
        let j = null;
        if (ev.key === 'ArrowRight' || ev.key === 'ArrowDown') j = (i + 1) % nodes.length;
        if (ev.key === 'ArrowLeft' || ev.key === 'ArrowUp') j = (i - 1 + nodes.length) % nodes.length;
        if (j !== null) { ev.preventDefault(); nodes[j].focus(); }
      });
    });
    const has = nodes.some((n) => n.dataset.entity === st.selected);
    select(has ? st.selected : (st.view === 'remote' ? 'runhost' : 'main'));
    highlight();
  };

  const setView = (v) => {
    if (v === st.view && st.drawn) return;
    pause();
    st.view = v;
    viewBtns.forEach((b) => { const on = b.dataset.view === v; b.setAttribute('aria-checked', String(on)); b.tabIndex = on ? 0 : -1; });
    draw();
    renderSteps();
    go(-1);
  };

  viewBtns.forEach((b, i) => {
    b.addEventListener('click', () => setView(b.dataset.view));
    b.addEventListener('keydown', (ev) => {
      if (['ArrowDown', 'ArrowUp', 'ArrowLeft', 'ArrowRight'].includes(ev.key)) {
        ev.preventDefault();
        const j = (i + (ev.key === 'ArrowDown' || ev.key === 'ArrowRight' ? 1 : viewBtns.length - 1)) % viewBtns.length;
        viewBtns[j].focus(); setView(viewBtns[j].dataset.view);
      }
    });
  });
  playBtn.addEventListener('click', () => (st.playing ? pause() : play()));
  prevBtn.addEventListener('click', () => { pause(); go(st.step - 1); });
  nextBtn.addEventListener('click', () => { pause(); go(st.step + 1); });

  let lastShape = '';
  new ResizeObserver(() => {
    const shape = stage.clientWidth < 640 ? 'tall' : 'wide';
    if (shape !== lastShape) { lastShape = shape; draw(); }
  }).observe(stage);
  if ('IntersectionObserver' in window) {
    new IntersectionObserver((en) => en.forEach((e) => { st.inView = e.isIntersecting; }), { threshold: 0.15 }).observe(stage);
  } else st.inView = true;
  document.addEventListener('visibilitychange', () => { if (document.hidden) pause(); });

  const hash = location.hash === '#remote' ? 'remote' : 'cluster';
  setView(hash);
  window.__nerlArch = { go, setView, select, play, pause, st };
}
