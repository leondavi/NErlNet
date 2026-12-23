/* ==========================================================================
   architecture.js — interactive architecture explorer (SVG + details panel)
   Facts below are taken from the repository source tree.
   ========================================================================== */

export const ENTITIES = {
  designer: {
    title: 'NerlDesigner',
    tags: [['Rust', ''], ['desktop app', 'new']],
    body: 'Native desktop app for designing clusters: devices, entities and router links on a canvas, worker models with a layer designer, the experiment flow, federated collaborations and per-link network emulation — validated live. It writes the same JSON files the platform consumes; "Run in NerlWorld" hands the project over to its sibling app.',
    where: ['src_rs/nerl_designer/', 'src_rs/nerl_model/'],
    config: 'Produces dc_*.json, conn_*.json, exp_*.json',
    talks: 'JSON configs',
  },
  json: {
    title: 'JSON configs',
    tags: [['JSON', '']],
    body: 'Three files define an experiment: the distributed configuration (devices, entities, ports, workers and model definitions), the connection map (the graph of links between entities) and the experiment flow (dataset, phases and which source feeds which workers).',
    where: ['inputJsonsFiles/DistributedConfig/', 'inputJsonsFiles/ConnectionMap/', 'inputJsonsFiles/experimentsFlow/'],
    config: 'JSON directories: ~/.nerlnet/settings.json "json_dirs" (defaults inputJsonsFiles/ and ~/.nerlnet/json)',
    talks: 'NerlWorld or Jupyter, which send them through the main server\'s API endpoint (ApiServer.setJsons / getUserJsons)',
  },
  control: {
    title: 'NerlWorld · Jupyter',
    tags: [['Rust', ''], ['Python', ''], ['experiment control', '']],
    body: 'Where experiments are driven: NerlWorld, the desktop app that brings clusters up, runs them and compares results, or Jupyter notebooks and scripts. Both reach the cluster through the main server\'s API endpoint, on the machine that hosts the main server.',
    where: ['src_rs/nerl_world/', 'src_py/apiServer/', 'examples/'],
    config: 'Pick a dc_ / conn_ / exp_ set (NerlWorld workspace or ApiServer.initialization)',
    talks: 'The main server, through its API endpoint',
  },
  api: {
    title: 'API endpoint (part of the Main Server)',
    tags: [['Python', ''], ['Flask', ''], ['main server', '']],
    body: 'The way to communicate with the main server. It is the Python ApiServer — a separate process with its own port, placed on the main server\'s device — driven from NerlWorld, Jupyter or scripts. It parses the JSONs, sends them to every device, ships dataset pieces to sources, steps through experiment phases, and receives results through a Flask receiver to build statistics objects.',
    where: ['src_py/apiServer/apiServer.py', 'src_py/apiServer/transmitter.py', 'src_py/apiServer/receiver.py', 'src_py/apiServer/stats.py'],
    config: '"apiServer": { "port": … } in the distributed configuration, listed on the main server\'s device',
    talks: 'Main server over HTTP; NerlWorld, Jupyter and scripts',
  },
  main: {
    title: 'Main Server',
    tags: [['Erlang', ''], ['gen_server', '']],
    body: 'Orchestrates the cluster. Experiments reach it through its API endpoint (the Python ApiServer, part of the main server): it relays those commands — set phase, start casting, collect statistics — to the entities, tracks acknowledgements, forwards prediction results and aggregates communication statistics.',
    where: ['src_erl/NerlnetApp/src/MainServer/mainGenserver.erl', 'src_erl/NerlnetApp/src/MainServer/actionHandler.erl', 'src_erl/NerlnetApp/src/MainServer/ackHandler.erl'],
    config: '"mainServer": { "port": … }',
    talks: 'Its API endpoint, and every entity through routers',
  },
  router: {
    title: 'Router',
    tags: [['Erlang', ''], ['gen_server', '']],
    body: 'Forwards messages between entities. Routes are derived from the connection map (routing-table policy), so the topology — and therefore the number of hops a batch travels — is part of the experiment.',
    where: ['src_erl/NerlnetApp/src/Router/routerGenserver.erl', 'src_erl/NerlnetApp/src/Router/routingHandler.erl'],
    config: '"routers": [{ "name", "port", "policy": "0" }] + connectionsMap',
    talks: 'Neighbouring routers, sources, clients, main server',
  },
  source: {
    title: 'Source',
    tags: [['Erlang', ''], ['gen_statem', ''], ['C++ NIF', '']],
    body: 'Turns data into a stream: splits its dataset piece into batches (nerlTensors) and sends them to its workers at a configured frequency, for a number of epochs, using the casting, round-robin or random policy. Source types are CSV files, a synthetic stream and live sensors.',
    where: ['src_erl/NerlnetApp/src/Source/sourceStatem.erl', 'src_erl/NerlnetApp/src/Source/sourceSendingPolicies.erl', 'src_cpp/source/'],
    config: '"sources": [{ "name", "port", "frequency", "policy", "epochs", "type" }]',
    talks: 'Workers (via routers and clients)',
  },
  sensors: {
    title: 'Live sensors',
    tags: [['source type 2', ''], ['live', 'new']],
    body: 'Live sensors — cameras, robots, any producer — feed Nerlnet sources over TCP, UDP, HTTP, an in-process C plugin API or the Python SDK, so routing, sending policies and statistics apply to real-time inputs too.',
    where: ['src_cpp/source/', 'src_erl/NerlnetApp/src/Source/'],
    config: 'Attached to a source entity',
    talks: 'Sources',
  },
  client: {
    title: 'Client',
    tags: [['Erlang', ''], ['gen_statem', '']],
    body: 'A host of workers on a device. It switches its workers between the training and prediction phases, hands incoming batches to the addressed worker, and sends prediction results and statistics back towards the main server.',
    where: ['src_erl/NerlnetApp/src/Client/clientStatem.erl', 'src_erl/NerlnetApp/src/Client/clientWorkersFunctions.erl'],
    config: '"clients": [{ "name", "port", "workers": "w1,w2" }]',
    talks: 'Its workers, routers',
  },
  worker: {
    title: 'Worker',
    tags: [['Erlang', ''], ['gen_statem', ''], ['NIF', '']],
    body: 'A neural-network model that moves between training and prediction. The Erlang state machine receives batches and calls the C++ model through a NIF; batches that arrive while it is busy are counted as dropped — one of the effects Nerlnet lets you measure.',
    where: ['src_erl/NerlnetApp/src/Bridge/onnWorkers/workerGeneric.erl', 'src_erl/NerlnetApp/src/Bridge/onnWorkers/workerNN.erl'],
    config: '"workers": [{ "name", "model_sha" }] + "model_sha": { … }',
    talks: 'Its client; other workers via w2wCom',
  },
  ps: {
    title: 'Federated server',
    tags: [['collaborations', 'cyan'], ['w2wCom', '']],
    body: 'In a federated collaboration one worker is the server and the others are clients: after a number of local steps each client sends its update, the server aggregates them with the chosen strategy (FedAvg, FedProx, FedAdam, median, Krum …) and sends the new weights back. Hierarchical, gossip and fusion paradigms are declared the same way.',
    where: ['src_erl/NerlnetApp/src/Bridge/Federated/nerlFedServer.erl', 'src_erl/NerlnetApp/src/Bridge/Federated/nerlFedClient.erl', 'src_erl/NerlnetApp/src/Bridge/Common/w2wCom.erl'],
    config: '"collaborations": [{ "paradigm": "federated", "roles": { "server", "clients" }, "strategy": … }] (legacy: distributedSystemType 1 / 2)',
    talks: 'Federated client workers',
  },
  nif: {
    title: 'C++ NIF bridge',
    tags: [['C++', ''], ['nifpp', '']],
    body: 'Native worker implementations loaded into the Erlang VM as NIFs. LibTorch workers (default) build models from a layer spec or load TorchScript files and run on CPU, CUDA or Apple MPS; ONNX Runtime workers load ONNX models; a Wolfram Engine bridge is an optional extension. Tensors cross the boundary as nerlTensors, including quantized float16/bfloat16/uint8/int8.',
    where: ['src_cpp/torchBridge/', 'src_cpp/onnxBridge/', 'src_cpp/nerltensor/', 'src_cpp/common/'],
    config: '"infraType" per model (torch | onnx | wolfengine; legacy opennn converts to torch)',
    talks: 'Worker state machines',
  },
};

const esc = (s) => String(s).replace(/[&<>"]/g, (c) => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;' }[c]));

function renderPanel(panel, key) {
  const e = ENTITIES[key];
  if (!e) return;
  const tags = e.tags.map(([t, kind]) => `<span class="tag${kind ? ` tag--${kind}` : ''}">${esc(t)}</span>`).join('');
  panel.innerHTML = `
    <div class="arch__lead">
      <span class="arch__hint">Selected entity</span>
      <h3>${esc(e.title)}</h3>
      <div class="lang">${tags}</div>
      <p>${esc(e.body)}</p>
    </div>
    <dl>
      <div><dt>In the source tree</dt><dd><ul>${e.where.map((w) => `<li><code>${esc(w)}</code></li>`).join('')}</ul></dd></div>
      <div><dt>Configured by</dt><dd><code>${esc(e.config)}</code></dd></div>
      <div><dt>Talks to</dt><dd>${esc(e.talks)}</dd></div>
    </dl>`;
}

export function initArchitecture(svg, panel) {
  if (!svg || !panel) return;
  const nodes = [...svg.querySelectorAll('.ad-node')];
  const edges = [...svg.querySelectorAll('.ad-edge[data-edge]')];

  const select = (key, focusNode) => {
    nodes.forEach((n) => {
      const on = n.dataset.entity === key;
      n.classList.toggle('is-active', on);
      n.setAttribute('aria-pressed', on ? 'true' : 'false');
    });
    edges.forEach((ed) => ed.classList.toggle('is-lit', ed.dataset.edge.split(' ').includes(key)));
    renderPanel(panel, key);
    if (focusNode) focusNode.focus();
  };

  nodes.forEach((n) => {
    n.addEventListener('click', () => select(n.dataset.entity));
    n.addEventListener('keydown', (ev) => {
      if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); select(n.dataset.entity); }
    });
  });

  select('main');
}
