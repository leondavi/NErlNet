/* ==========================================================================
   hero-sim.js — interactive, illustrative model of a Nerlnet cluster.

   What it shows (mirrors the real control flow in src_erl/NerlnetApp):
     1. The main server sets the phase on clients and tells sources to start.
     2. Sources split data into batches and send them, by policy
        (casting / round-robin / random), through routers to workers. Three
        routers are linked in a chain and sources and clients hang off
        different routers, so routes are multi-hop.
     3. A worker that receives a batch while it is still busy (or waiting for
        federated weights) drops it — exactly what Nerlnet counts as dropped.
     4. Federated mode: every SYNC_MAX_COUNT trained batches, fedClientAvg
        workers send weights to the fedServerAvg worker ("ws"), wait, and get
        the averaged weights back.
     5. Entities report statistics to the main server, which reports out
        through its API endpoint (the Python ApiServer, drawn docked to the
        main server: it is part of it). Then the next phase (training ⇄
        prediction) begins.

   Entities are drawn as the apps' half-transparent bubble spheres joined by
   glassy tubes (the style of NerlDesigner, NerlWorld and the wiki figures).
   Numbers are simulated for illustration only.
   ========================================================================== */

const COLORS = {
  amber: '#f4b24a',
  cyan: '#6fd2f5',
  crimson: '#a90533',
  crimsonGlow: '#e0365f',
  mint: '#86e3b0',
  stat: '#8c8a95',
  text: '#eeebe6',
  text2: '#c9c6c1',
  muted: '#a19fa8',
  faint: '#6f6d77',
  node: '#14141c',
  nodeHi: '#1d1218',
};

const SYNC_MAX_COUNT = 2;          // fed clients sync every N trained batches
const BATCHES_PER_PHASE = 18;      // per source
const TRAIN_TIME = 0.6;            // seconds a worker is busy per batch
const PREDICT_TIME = 0.4;
const AVG_TIME = 0.9;              // parameter-server averaging animation
const MAX_WORKERS_PER_CLIENT = 4;

/** Static description of each entity type (shown in the inspector). */
const ROLES = {
  apiServer: {
    type: 'API endpoint · part of the main server', tag: 'Python',
    role: 'How experiments reach the main server. The Python ApiServer (its own process and port, on the main server\'s device), driven from NerlWorld or Jupyter, sends the JSONs and dataset pieces, runs experiment phases, receives results and builds statistics.',
    file: 'src_py/apiServer/apiServer.py',
  },
  mainServer: {
    type: 'Main server', tag: 'gen_server',
    role: 'Orchestrates the cluster: relays phase and start-casting commands, collects acknowledgements, prediction results and statistics.',
    file: 'src_erl/NerlnetApp/src/MainServer/mainGenserver.erl',
  },
  router: {
    type: 'Router', tag: 'gen_server',
    role: 'Forwards every message one hop closer to its destination, using routes derived from the connection map. Routers link to each other, so a batch may cross several of them on its way to a worker.',
    file: 'src_erl/NerlnetApp/src/Router/routerGenserver.erl',
  },
  source: {
    type: 'Source', tag: 'gen_statem',
    role: 'Splits its data into batches and streams them to its workers at a set frequency, following its sending policy.',
    file: 'src_erl/NerlnetApp/src/Source/sourceSendingPolicies.erl',
  },
  client: {
    type: 'Client', tag: 'gen_statem',
    role: 'Hosts workers on a device: switches them between training and prediction and hands each batch to the addressed worker.',
    file: 'src_erl/NerlnetApp/src/Client/clientStatem.erl',
  },
  worker: {
    type: 'Worker', tag: 'NIF model',
    role: 'A neural network that trains or predicts on each batch through a C++ NIF. Batches arriving while it is busy are dropped.',
    file: 'src_erl/NerlnetApp/src/Bridge/onnWorkers/workerGeneric.erl',
  },
  ps: {
    type: 'Parameter server', tag: 'fedServerAvg',
    role: 'Federated server worker: collects model updates from its federated clients, computes a sample-weighted average (FedAvg; FedAdam, robust median/Krum and others are configurable), and broadcasts the new global model.',
    file: 'src_erl/NerlnetApp/src/Bridge/onnWorkers/workerFederatedServer.erl',
  },
};

const DEVICES = {
  gw: 'gateway',
  sa: 'sensor-a',
  sb: 'sensor-b',
  hub: 'edge-hub-a',
  hub2: 'edge-hub-b',
  d1: 'rpi-1',
  d2: 'rpi-2',
  d3: 'rpi-3',
};

const lerp = (a, b, t) => a + (b - a) * t;
const clamp = (v, lo, hi) => Math.max(lo, Math.min(hi, v));
const easeInOut = (t) => (t < 0.5 ? 2 * t * t : 1 - (-2 * t + 2) ** 2 / 2);
const hexRgb = (h) => [parseInt(h.slice(1, 3), 16), parseInt(h.slice(3, 5), 16), parseInt(h.slice(5, 7), 16)];
/** The apps' entity colours (src_rs/nerl_theme/src/palette.rs), drawn as bubble spheres. */
const SPHERE = { main: '#a90533', router: '#94a3b8', source: '#22d3ee', client: '#1f5be0', worker: '#f59e0b', fed: '#8b5cf6' };

export class NerlnetSim {
  /**
   * @param {HTMLCanvasElement} canvas
   * @param {object} hooks  callbacks into the page UI:
   *   onNarrate(html), onPhase(text), onCounters(obj), onSelect(info|null),
   *   onNodesChanged(list), onRunningChanged(bool)
   */
  constructor(canvas, hooks = {}) {
    this.canvas = canvas;
    this.ctx = canvas.getContext('2d');
    this.hooks = hooks;
    this.dpr = 1;
    this.W = 0;
    this.H = 0;
    this.policy = 'roundRobin';
    this.mode = 'local';
    this.freq = 2;
    this.speed = 1;
    this.playing = true;
    this.inView = true;
    this.pageVisible = true;
    this.selected = null;
    this.hovered = null;
    this.drag = null;
    this.time = 0;
    this.lastTs = 0;
    this.raf = 0;
    this.gridCache = null;
    this._tick = this._tick.bind(this);
    this._bindPointer();
    this.reset();
  }

  /* ------------------------------------------------------------ model */

  reset() {
    this.nodes = new Map();
    this.packets = [];
    this.effects = [];
    this.counters = { sent: 0, done: 0, drop: 0, sync: 0 };
    this.addedWorkers = [];
    this.nextWorkerIdx = 6;
    this.phaseType = 'training';

    const add = (id, kind, x, y, device, extra = {}) => {
      this.nodes.set(id, { id, kind, x, y, device, pulse: 0, flash: 0, ...extra });
    };
    add('mainServer', 'mainServer', 0.34, 0.07, 'gw');
    // the API endpoint is part of the main server: docked to it, on its device
    add('apiServer', 'apiServer', 0.34, 0.07, 'gw', { dock: 'mainServer' });
    // three routers on separate devices, linked in a chain: sources and clients
    // hang off different routers, so most routes cross two or three routers
    add('r1', 'router', 0.34, 0.47, 'gw', { forwarded: 0 });
    add('s1', 'source', 0.05, 0.40, 'sa', { sent: 0, budget: 0, acc: 0, rr: 0 });
    add('s2', 'source', 0.05, 0.86, 'sb', { sent: 0, budget: 0, acc: 0, rr: 0 });
    add('r2', 'router', 0.58, 0.30, 'hub', { forwarded: 0 });
    add('r3', 'router', 0.47, 0.82, 'hub2', { forwarded: 0 });
    add('c1', 'client', 0.80, 0.11, 'd1');
    add('c2', 'client', 0.80, 0.50, 'd2');
    add('c3', 'client', 0.80, 0.88, 'd3');
    this.edges = [
      ['mainServer', 'r1'], ['s1', 'r1'],
      ['r1', 'r2'], ['r2', 'c1'], ['r2', 'c2'],
      ['r2', 'r3'], ['s2', 'r3'], ['r3', 'c3'],
    ];
    [['w1', 'c1'], ['w2', 'c1'], ['w3', 'c2'], ['w4', 'c2'], ['w5', 'c3']].forEach(([w, c]) => this._addWorker(w, c));
    if (this.mode === 'federated') this._addPs();
    this._assignSources();
    this._layoutWorkers();
    this._rebuildAdjacency();
    this.selected = this.selected && this.nodes.has(this.selected) ? this.selected : null;
    this._startPhase('setup');
    this._emitCounters();
    this.hooks.onNodesChanged?.(this.listNodes());
    this._emitSelect();
    this.draw();
  }

  _addWorker(id, client) {
    const c = this.nodes.get(client);
    this.nodes.set(id, {
      id, kind: 'worker', client, device: c.device, x: c.x, y: c.y, dx: 0, dy: 0, custom: false,
      busy: 0, busyMax: 1, waiting: false, syncCount: 0, trained: 0, dropped: 0, pulse: 0, flash: 0, dropFlash: 0, source: null,
    });
  }

  _addPs() {
    if (this.nodes.has('ws')) return;
    this.nodes.set('ws', {
      id: 'ws', kind: 'ps', client: 'c3', device: 'd3', x: 0, y: 0, dx: 0, dy: 0, custom: false,
      inbox: new Set(), avg: 0, pulse: 0, flash: 0, spin: 0,
    });
  }

  _removePs() {
    this.nodes.delete('ws');
    this.packets = this.packets.filter((p) => p.kind !== 'weights');
    this.workers().forEach((w) => { w.waiting = false; w.syncCount = 0; });
  }

  workers() { return [...this.nodes.values()].filter((n) => n.kind === 'worker'); }
  sources() { return [...this.nodes.values()].filter((n) => n.kind === 'source'); }
  clients() { return [...this.nodes.values()].filter((n) => n.kind === 'client'); }
  workersOf(clientId) { return [...this.nodes.values()].filter((n) => (n.kind === 'worker' || n.kind === 'ps') && n.client === clientId); }

  /** Alternate workers between sources, like two sourcePieces in an experiment flow. */
  _assignSources() {
    const srcs = this.sources().map((s) => s.id);
    this.workers()
      .sort((a, b) => parseInt(a.id.slice(1), 10) - parseInt(b.id.slice(1), 10))
      .forEach((w, i) => { w.source = srcs[i % srcs.length]; });
  }

  sourceWorkers(srcId) {
    return this.workers().filter((w) => w.source === srcId).sort((a, b) => parseInt(a.id.slice(1), 10) - parseInt(b.id.slice(1), 10));
  }

  /** Fan each client's workers out to the right of the client. */
  _layoutWorkers() {
    this.clients().forEach((c) => {
      const ws = this.workersOf(c.id).sort((a, b) => (a.kind === 'ps') - (b.kind === 'ps') || a.id.localeCompare(b.id, undefined, { numeric: true }));
      // columns of two, to the right of the client
      const cols = Math.ceil(ws.length / 2);
      ws.forEach((w, i) => {
        if (w.custom) return;
        const col = Math.floor(i / 2);
        const inCol = col === cols - 1 && ws.length % 2 === 1 ? 1 : 2;
        const row = i % 2;
        w.dx = 0.085 + col * 0.068;
        w.dy = (row - (inCol - 1) / 2) * 0.082;
      });
    });
  }

  _rebuildAdjacency() {
    this.adj = new Map();
    const link = (a, b) => {
      if (!this.adj.has(a)) this.adj.set(a, []);
      if (!this.adj.has(b)) this.adj.set(b, []);
      this.adj.get(a).push(b);
      this.adj.get(b).push(a);
    };
    this.edges.forEach(([a, b]) => link(a, b));
    this.nodes.forEach((n) => { if (n.client) link(n.id, n.client); if (n.dock) link(n.id, n.dock); });
    this.pathCache = new Map();
  }

  /** Shortest path (BFS). Workers/ps are leaves: never relay through them. */
  route(from, to) {
    const key = `${from}>${to}`;
    if (this.pathCache.has(key)) return this.pathCache.get(key);
    const prev = new Map([[from, null]]);
    const q = [from];
    while (q.length) {
      const cur = q.shift();
      if (cur === to) break;
      const curNode = this.nodes.get(cur);
      if (cur !== from && curNode && (curNode.kind === 'worker' || curNode.kind === 'ps' || curNode.kind === 'source')) continue;
      for (const nb of this.adj.get(cur) || []) {
        if (!prev.has(nb)) { prev.set(nb, cur); q.push(nb); }
      }
    }
    if (!prev.has(to)) return null;
    const path = [];
    for (let c = to; c !== null; c = prev.get(c)) path.unshift(c);
    this.pathCache.set(key, path);
    return path;
  }

  /* ------------------------------------------------------------ public API */

  setPolicy(p) { this.policy = p; this.sources().forEach((s) => { s.rr = 0; }); this._emitSelect(); }

  setFrequency(f) { this.freq = f; this._emitSelect(); }

  setMode(m) {
    if (m === this.mode) return;
    this.mode = m;
    if (m === 'federated') this._addPs(); else this._removePs();
    this._layoutWorkers();
    this._rebuildAdjacency();
    if (this.selected && !this.nodes.has(this.selected)) this.selected = null;
    this.hooks.onNodesChanged?.(this.listNodes());
    this._emitPhase();
    this._emitSelect();
    if (!this.isRunning()) this.draw();
  }

  addWorker() {
    const clients = this.clients().filter((c) => this.workersOf(c.id).filter((w) => w.kind === 'worker').length < MAX_WORKERS_PER_CLIENT);
    if (!clients.length) return false;
    clients.sort((a, b) => this.workersOf(a.id).length - this.workersOf(b.id).length);
    const id = `w${this.nextWorkerIdx++}`;
    this._addWorker(id, clients[0].id);
    this.addedWorkers.push(id);
    // assign to the source with fewer workers
    const srcs = this.sources().sort((a, b) => this.sourceWorkers(a.id).length - this.sourceWorkers(b.id).length);
    this.nodes.get(id).source = srcs[0].id;
    this.nodes.get(id).flash = 1;
    this._layoutWorkers();
    this._rebuildAdjacency();
    this.selected = id;
    this.hooks.onNodesChanged?.(this.listNodes());
    this._emitSelect();
    if (!this.isRunning()) this.draw();
    return true;
  }

  removeWorker() {
    const id = this.addedWorkers.pop();
    if (!id) return false;
    this.nodes.delete(id);
    this.packets = this.packets.filter((p) => !p.path.includes(id));
    const ps = this.nodes.get('ws');
    if (ps) ps.inbox.delete(id);
    if (this.selected === id) this.selected = null;
    this._layoutWorkers();
    this._rebuildAdjacency();
    this.hooks.onNodesChanged?.(this.listNodes());
    this._emitSelect();
    if (!this.isRunning()) this.draw();
    return true;
  }

  canAdd() { return this.clients().some((c) => this.workersOf(c.id).filter((w) => w.kind === 'worker').length < MAX_WORKERS_PER_CLIENT); }
  canRemove() { return this.addedWorkers.length > 0; }

  select(id) { this.selected = this.nodes.has(id) ? id : null; this._emitSelect(); if (!this.isRunning()) this.draw(); }

  listNodes() {
    const order = { apiServer: 0, mainServer: 1, source: 2, router: 3, client: 4, worker: 5, ps: 6 };
    return [...this.nodes.values()]
      .sort((a, b) => order[a.kind] - order[b.kind] || a.id.localeCompare(b.id, undefined, { numeric: true }))
      .map((n) => ({ id: n.id, label: this._label(n) }));
  }

  setPlaying(on) { this.playing = on; this._schedule(); this.hooks.onRunningChanged?.(this.isRunning()); }
  setInView(v) { this.inView = v; this._schedule(); }
  setPageVisible(v) { this.pageVisible = v; this._schedule(); }
  isRunning() { return this.playing && this.inView && this.pageVisible; }

  /* ------------------------------------------------------------ phases */

  _startPhase(stage) {
    this.stage = stage;
    this.stageT = 0;
    if (stage === 'setup') {
      this.pendingCtl = 0;
      const targets = [...this.clients(), ...this.sources()];
      targets.forEach((t, i) => {
        this._spawn('ctl', 'mainServer', t.id, { delay: i * 0.08, onArrive: () => { this.pendingCtl--; t.flash = 1; } });
        this.pendingCtl++;
      });
      this.sources().forEach((s) => { s.budget = BATCHES_PER_PHASE; s.acc = 0.6; s.rr = 0; });
      this._narrate(this.phaseType === 'training'
        ? 'The <b>main server</b> sets the phase to <b>training</b> on every client and tells the sources to start casting.'
        : 'Next phase: the <b>main server</b> switches clients to <b>prediction</b> and restarts the sources.');
    } else if (stage === 'casting') {
      const pol = { casting: 'casting — every batch to every one of their workers', roundRobin: 'round-robin — batches cycle across their workers', random: 'random — each batch to a random worker' }[this.policy];
      this._narrate(`<b>Sources</b> stream data batches by ${pol}; each batch hops from <b>router</b> to router until it reaches its worker.`);
    } else if (stage === 'stats') {
      this.pendingStats = 0;
      const reporters = [...this.sources(), ...this.clients(), ...[...this.nodes.values()].filter((n) => n.kind === 'router')];
      reporters.forEach((r, i) => {
        this.pendingStats++;
        this._spawn('stat', r.id, 'mainServer', { delay: i * 0.07, onArrive: () => { this.pendingStats--; } });
      });
      this._narrate('Phase done. Every entity reports <b>statistics</b> to the main server, which hands them out through its <b>API endpoint</b>.');
    } else if (stage === 'report') {
      this._spawn('stat', 'mainServer', 'apiServer', { onArrive: () => { this.reportDone = true; } });
      this.reportDone = false;
    }
    this._emitPhase();
  }

  _emitPhase() {
    const m = this.mode === 'federated' ? ' · federated' : '';
    this.hooks.onPhase?.(`${this.phaseType}${m}`);
  }

  _narrate(html) { this.narration = html; this.hooks.onNarrate?.(html); }

  _stepPhase(dt) {
    this.stageT += dt;
    if (this.stage === 'setup') {
      if (this.pendingCtl <= 0 && this.stageT > 0.4) this._startPhase('casting');
    } else if (this.stage === 'casting') {
      this._emitBatches(dt);
      this._fedCheck();
      const sourcesDone = this.sources().every((s) => s.budget <= 0);
      const dataInFlight = this.packets.some((p) => p.kind === 'data' || p.kind === 'weights' || p.kind === 'pred');
      const busy = this.workers().some((w) => w.busy > 0 || w.waiting);
      const ps = this.nodes.get('ws');
      const psBusy = ps && (ps.avg > 0 || ps.inbox.size > 0);
      if (sourcesDone && !dataInFlight && !busy && !psBusy) this._startPhase('stats');
    } else if (this.stage === 'stats') {
      if (this.pendingStats <= 0) this._startPhase('report');
    } else if (this.stage === 'report') {
      if (this.reportDone) {
        this.reportDone = false;
        this.stage = 'pause';
        this.stageT = 0;
      }
    } else if (this.stage === 'pause') {
      if (this.stageT > 0.9) {
        this.phaseType = this.phaseType === 'training' ? 'prediction' : 'training';
        this._startPhase('setup');
      }
    }
  }

  _emitBatches(dt) {
    this.sources().forEach((s) => {
      if (s.budget <= 0) return;
      s.acc += dt * this.freq;
      while (s.acc >= 1 && s.budget > 0) {
        s.acc -= 1;
        s.budget--;
        const ws = this.sourceWorkers(s.id);
        if (!ws.length) continue;
        let targets;
        if (this.policy === 'casting') targets = ws;
        else if (this.policy === 'roundRobin') { targets = [ws[s.rr % ws.length]]; s.rr++; }
        else targets = [ws[Math.floor(Math.random() * ws.length)]];
        targets.forEach((w) => {
          this._spawn('data', s.id, w.id, { onArrive: () => this._deliver(w.id) });
          this.counters.sent++;
          s.sent = (s.sent || 0) + 1;
        });
        s.pulse = 1;
      }
    });
  }

  _deliver(wid) {
    const w = this.nodes.get(wid);
    if (!w) return;
    if (w.busy > 0 || w.waiting) {
      w.dropped++;
      w.dropFlash = 1;
      this.counters.drop++;
      this.effects.push({ kind: 'drop', id: wid, t: 0 });
      return;
    }
    w.busyMax = this.phaseType === 'training' ? TRAIN_TIME : PREDICT_TIME;
    w.busy = w.busyMax;
  }

  _workerFinished(w) {
    w.trained++;
    this.counters.done++;
    w.pulse = 1;
    if (this.phaseType === 'prediction') {
      this._spawn('pred', w.id, 'mainServer', {});
      return;
    }
    if (this.mode === 'federated' && this.nodes.has('ws')) {
      w.syncCount++;
      if (w.syncCount >= SYNC_MAX_COUNT) {
        w.syncCount = 0;
        w.waiting = true;
        this._spawn('weights', w.id, 'ws', { onArrive: () => { const ps = this.nodes.get('ws'); if (ps) { ps.inbox.add(w.id); ps.pulse = 1; } } });
        this._narrate(`<b>${w.id}</b> reached SyncMaxCount=${SYNC_MAX_COUNT}: it sends its weights to the parameter server <b>ws</b> and waits — batches arriving meanwhile are dropped.`);
      }
    }
  }

  /** Parameter-server logic: average when every fed client reported (or the stream is over). */
  _fedCheck() {
    const ps = this.nodes.get('ws');
    if (!ps || ps.avg > 0 || ps.inbox.size === 0) return;
    const fedClients = this.workers();
    const all = fedClients.every((w) => ps.inbox.has(w.id));
    const streamOver = this.sources().every((s) => s.budget <= 0)
      && !this.packets.some((p) => p.kind === 'data' || p.kind === 'weights')
      && !fedClients.some((w) => w.busy > 0);
    if (all || streamOver) {
      ps.avg = AVG_TIME;
      ps.avgSet = [...ps.inbox];
      this._narrate(`The parameter server <b>ws</b> computes a sample-weighted average of the updates from ${ps.avgSet.length} client${ps.avgSet.length > 1 ? 's' : ''}, then broadcasts the new global model.`);
    }
  }

  _finishAveraging(ps) {
    ps.inbox.clear();
    this.counters.sync++;
    ps.flash = 1;
    (ps.avgSet || []).forEach((wid) => {
      this._spawn('weights', 'ws', wid, {
        onArrive: () => { const w = this.nodes.get(wid); if (w) { w.waiting = false; w.flash = 1; } },
      });
    });
    ps.avgSet = [];
  }

  _spawn(kind, from, to, { delay = 0, onArrive = null } = {}) {
    const path = this.route(from, to);
    if (!path || path.length < 2) { onArrive?.(); return; }
    this.packets.push({ kind, path, seg: 0, t: 0, delay, onArrive, jitter: Math.random() * 2 - 1 });
  }

  /* ------------------------------------------------------------ simulation step */

  step(dt) {
    this.time += dt;
    this._stepPhase(dt);

    // workers
    this.workers().forEach((w) => {
      if (w.busy > 0) {
        w.busy -= dt;
        if (w.busy <= 0) { w.busy = 0; this._workerFinished(w); }
      }
    });
    const ps = this.nodes.get('ws');
    if (ps) {
      ps.spin += dt * (ps.avg > 0 ? 6 : 0.6);
      if (ps.avg > 0) { ps.avg -= dt; if (ps.avg <= 0) { ps.avg = 0; this._finishAveraging(ps); } }
    }

    // packets
    const S = this.S || 400;
    const speedPx = { data: 0.8, weights: 0.7, ctl: 1.0, pred: 0.8, stat: 0.9 };
    const done = [];
    for (const p of this.packets) {
      if (p.delay > 0) { p.delay -= dt; continue; }
      const a = this._pos(p.path[p.seg]);
      const b = this._pos(p.path[p.seg + 1]);
      if (!a || !b) { done.push(p); continue; }
      const len = Math.max(1, Math.hypot(b.x - a.x, b.y - a.y));
      p.t += (dt * speedPx[p.kind] * S) / len;
      while (p.t >= 1) {
        p.t -= 1;
        p.seg++;
        const hop = this.nodes.get(p.path[p.seg]);
        if (hop && hop.kind === 'router') { hop.forwarded++; hop.pulse = Math.min(1, hop.pulse + 0.6); }
        if (p.seg >= p.path.length - 1) { done.push(p); break; }
      }
    }
    if (done.length) {
      this.packets = this.packets.filter((p) => !done.includes(p));
      done.forEach((p) => p.onArrive?.());
    }

    // decay visual states
    this.nodes.forEach((n) => {
      n.pulse = Math.max(0, n.pulse - dt * 2.2);
      n.flash = Math.max(0, n.flash - dt * 1.6);
      if (n.dropFlash) n.dropFlash = Math.max(0, n.dropFlash - dt * 2.5);
    });
    this.effects.forEach((e) => { e.t += dt; });
    this.effects = this.effects.filter((e) => e.t < 0.8);

    this._uiTimer = (this._uiTimer || 0) + dt;
    if (this._uiTimer > 0.2) { this._uiTimer = 0; this._emitCounters(); this._emitSelect(true); }
  }

  _emitCounters() { this.hooks.onCounters?.({ ...this.counters }); }

  _emitSelect(liveOnly = false) {
    if (!this.hooks.onSelect) return;
    const n = this.selected && this.nodes.get(this.selected);
    if (!n) { if (!liveOnly) this.hooks.onSelect(null); return; }
    const r = ROLES[n.kind];
    let state = '';
    if (n.kind === 'worker') {
      const st = n.waiting ? 'wait (federated sync)' : n.busy > 0 ? (this.phaseType === 'training' ? 'train' : 'predict') : 'idle';
      state = `state ${st} · ${this.phaseType === 'training' ? 'trained' : 'processed'} ${n.trained} · dropped ${n.dropped} · fed by ${this._name(n.source)}`;
      if (this.mode === 'federated') state += ` · fedClientAvg · sync ${n.syncCount}/${SYNC_MAX_COUNT}`;
    } else if (n.kind === 'source') {
      const ws = this.sourceWorkers(n.id).map((w) => this._name(w.id)).join(', ');
      state = `policy ${this.policy} · ${this.freq.toFixed(1)} batches/s · ${BATCHES_PER_PHASE - Math.max(0, n.budget)}/${BATCHES_PER_PHASE} batches · workers ${ws || '—'}`;
    } else if (n.kind === 'router') {
      state = `forwarded ${n.forwarded} messages · neighbours ${(this.adj.get(n.id) || []).map((x) => this._name(x)).join(', ')}`;
    } else if (n.kind === 'client') {
      state = `device ${DEVICES[n.device]} · phase ${this.phaseType} · workers ${this.workersOf(n.id).map((w) => this._name(w.id)).join(', ')}`;
    } else if (n.kind === 'ps') {
      state = `SyncMaxCount=${SYNC_MAX_COUNT} · weights received ${n.inbox.size}/${this.workers().length} · syncs ${this.counters.sync}`;
    } else if (n.kind === 'mainServer') {
      state = `device ${DEVICES[n.device]} · phase ${this.phaseType} · stage ${this.stage}`;
    } else if (n.kind === 'apiServer') {
      state = `part of mainServer · device ${DEVICES[n.device]} · runs phases, collects statistics`;
    }
    this.hooks.onSelect({ id: n.id, label: this._label(n), type: r.type, tag: r.tag, role: r.role, file: r.file, state }, liveOnly);
  }

  _label(n) {
    if (n.kind === 'apiServer') return 'mainServer · API';
    return this._name(n.id);
  }

  /** Readable entity names, as in the examples (s1 → source_1, w3 → worker_3);
   *  the canvas keeps the short ids inside the small shapes. */
  _name(id) {
    if (id === 'ws') return 'fed_server';
    const m = /^([srcw])(\d+)$/.exec(id || '');
    if (!m) return id;
    return `${{ s: 'source', r: 'router', c: 'client', w: 'worker' }[m[1]]}_${m[2]}`;
  }

  /* ------------------------------------------------------------ geometry */

  resize() {
    const rect = this.canvas.getBoundingClientRect();
    const dpr = Math.min(window.devicePixelRatio || 1, 2);
    this.dpr = dpr;
    this.W = Math.max(10, rect.width);
    this.H = Math.max(10, rect.height);
    this.canvas.width = Math.round(this.W * dpr);
    this.canvas.height = Math.round(this.H * dpr);
    this.S = Math.min(this.W, this.H * 1.25);
    this.R = clamp(this.S * 0.034, 11, 20);
    this.font = clamp(this.S * 0.024, 10.5, 12); // readable on phones too
    this.pad = { l: this.R * 2.2, r: this.S * 0.17 + this.R * 1.2, t: this.R * 2.4, b: this.R * 2.6 };
    this.gridCache = null;
    this.spriteCache = null;
    this.draw();
  }

  /** normalised (0..1) → px */
  _toPx(nx, ny) {
    const { l, r, t, b } = this.pad;
    return { x: l + nx * (this.W - l - r), y: t + ny * (this.H - t - b) };
  }

  _fromPx(x, y) {
    const { l, r, t, b } = this.pad;
    return { x: (x - l) / (this.W - l - r), y: (y - t) / (this.H - t - b) };
  }

  /** Size of the main server box and of its docked API endpoint pill. */
  _serverBoxes() {
    const r = this.R * 1.45;
    return { mw: r * 2, mh: r * 2, aw: this.R * 1.8, ah: this.R * 1.8 };
  }

  _pos(id) {
    const n = this.nodes.get(id);
    if (!n) return null;
    if (n.dock) {
      const m = this._pos(n.dock);
      const { mw, aw } = this._serverBoxes();
      return { x: m.x - mw / 2 - aw / 2 + 4, y: m.y };
    }
    if (n.client) {
      const c = this._toPx(this.nodes.get(n.client).x, this.nodes.get(n.client).y);
      return { x: clamp(c.x + n.dx * this.S, 8, this.W - 8), y: clamp(c.y + n.dy * this.S, 8, this.H - 8) };
    }
    return this._toPx(n.x, n.y);
  }

  _radius(n) {
    const R = this.R;
    switch (n.kind) {
      case 'mainServer': return R * 1.45;
      case 'apiServer': return R * 0.9;
      case 'client': return R * 1.1;
      case 'router': return R * 1.05;
      case 'source': return R;
      case 'ps': return R * 0.82;
      default: return R * 0.62;
    }
  }

  _hit(x, y) {
    let best = null;
    let bestD = Infinity;
    this.nodes.forEach((n) => {
      const p = this._pos(n.id);
      const d = Math.hypot(p.x - x, p.y - y);
      const r = this._radius(n) + 8;
      if (d < r && d < bestD) { best = n; bestD = d; }
    });
    return best;
  }

  /* ------------------------------------------------------------ pointer interaction */

  _bindPointer() {
    const cv = this.canvas;
    const local = (ev) => { const r = cv.getBoundingClientRect(); return { x: ev.clientX - r.left, y: ev.clientY - r.top }; };

    // Prevent page scroll only when a touch starts on a node (so it can be dragged).
    cv.addEventListener('touchstart', (ev) => {
      const t = ev.touches[0];
      if (!t) return;
      const r = cv.getBoundingClientRect();
      if (this._hit(t.clientX - r.left, t.clientY - r.top)) ev.preventDefault();
    }, { passive: false });

    cv.addEventListener('pointerdown', (ev) => {
      const p = local(ev);
      const n = this._hit(p.x, p.y);
      if (!n) { this.select(null); return; }
      // dragging the API endpoint moves the main server it belongs to
      const dragId = n.dock || n.id;
      const np = this._pos(dragId);
      this.drag = { id: dragId, ox: p.x - np.x, oy: p.y - np.y, moved: false, sx: p.x, sy: p.y };
      cv.setPointerCapture?.(ev.pointerId);
      this.select(n.id);
      cv.style.cursor = 'grabbing';
    });

    cv.addEventListener('pointermove', (ev) => {
      const p = local(ev);
      if (this.drag) {
        const n = this.nodes.get(this.drag.id);
        if (!n) { this.drag = null; return; }
        if (Math.hypot(p.x - this.drag.sx, p.y - this.drag.sy) > 3) this.drag.moved = true;
        const tx = clamp(p.x - this.drag.ox, 10, this.W - 10);
        const ty = clamp(p.y - this.drag.oy, 10, this.H - 10);
        if (n.client) {
          const c = this._pos(n.client);
          n.dx = (tx - c.x) / this.S;
          n.dy = (ty - c.y) / this.S;
          n.custom = true;
        } else {
          const q = this._fromPx(tx, ty);
          n.x = q.x;
          n.y = q.y;
        }
        if (!this.isRunning()) this.draw();
        return;
      }
      const h = this._hit(p.x, p.y);
      const id = h ? h.id : null;
      if (id !== this.hovered) {
        this.hovered = id;
        cv.style.cursor = id ? 'grab' : 'default';
        if (!this.isRunning()) this.draw();
      }
    });

    const end = (ev) => {
      if (this.drag) cv.releasePointerCapture?.(ev.pointerId);
      this.drag = null;
      cv.style.cursor = this.hovered ? 'grab' : 'default';
    };
    cv.addEventListener('pointerup', end);
    cv.addEventListener('pointercancel', end);
    cv.addEventListener('pointerleave', () => { if (!this.drag && this.hovered) { this.hovered = null; if (!this.isRunning()) this.draw(); } });
  }

  /* ------------------------------------------------------------ loop */

  _schedule() {
    if (this.isRunning()) {
      if (!this.raf) { this.lastTs = 0; this.raf = requestAnimationFrame(this._tick); }
    } else if (this.raf) {
      cancelAnimationFrame(this.raf);
      this.raf = 0;
      this.draw();
    }
  }

  _tick(ts) {
    this.raf = 0;
    if (!this.isRunning()) return;
    const dt = this.lastTs ? Math.min(0.05, (ts - this.lastTs) / 1000) : 0.016;
    this.lastTs = ts;
    this.step(dt * this.speed);
    this.draw();
    this.raf = requestAnimationFrame(this._tick);
  }

  start() { this._schedule(); }

  /* ------------------------------------------------------------ rendering */

  _grid() {
    if (this.gridCache) return this.gridCache;
    const off = document.createElement('canvas');
    off.width = this.canvas.width;
    off.height = this.canvas.height;
    const g = off.getContext('2d');
    g.scale(this.dpr, this.dpr);
    const step = 22;
    g.fillStyle = 'rgba(255,255,255,0.055)';
    for (let x = step / 2; x < this.W; x += step) {
      for (let y = step / 2; y < this.H; y += step) {
        g.fillRect(x - 0.6, y - 0.6, 1.2, 1.2);
      }
    }
    this.gridCache = off;
    return off;
  }

  draw() {
    const { ctx } = this;
    if (!ctx || !this.W) return;
    ctx.setTransform(1, 0, 0, 1, 0, 0);
    ctx.clearRect(0, 0, this.canvas.width, this.canvas.height);
    ctx.drawImage(this._grid(), 0, 0);
    ctx.setTransform(this.dpr, 0, 0, this.dpr, 0, 0);

    this._drawDevices();
    this._drawEdges();
    this._drawDeviceLabels();
    this._drawPackets();
    this._drawNodes();
    this._drawEffects();
    this._drawHover();
  }

  _roundRect(x, y, w, h, r) {
    const { ctx } = this;
    ctx.beginPath();
    ctx.moveTo(x + r, y);
    ctx.arcTo(x + w, y, x + w, y + h, r);
    ctx.arcTo(x + w, y + h, x, y + h, r);
    ctx.arcTo(x, y + h, x, y, r);
    ctx.arcTo(x, y, x + w, y, r);
    ctx.closePath();
  }

  _drawDevices() {
    const { ctx } = this;
    const groups = new Map();
    const labels = [];
    this.nodes.forEach((n) => {
      if (!groups.has(n.device)) groups.set(n.device, []);
      groups.get(n.device).push(n);
    });
    ctx.save();
    ctx.font = `${this.font * 0.9}px ui-monospace, SFMono-Regular, Menlo, monospace`;
    groups.forEach((members, dev) => {
      let x0 = Infinity; let y0 = Infinity; let x1 = -Infinity; let y1 = -Infinity;
      members.forEach((n) => {
        const p = this._pos(n.id);
        const r = this._radius(n) * (n.kind === 'apiServer' ? 1.3 : n.kind === 'mainServer' ? 1.35 : n.kind === 'client' ? 1.25 : 1) + 4;
        x0 = Math.min(x0, p.x - r); y0 = Math.min(y0, p.y - r);
        x1 = Math.max(x1, p.x + r); y1 = Math.max(y1, p.y + r + (n.kind === 'worker' || n.kind === 'ps' ? this.font + 2 : this.font * 1.2));
      });
      const padX = 10; const padTop = this.font + 10; const padB = 6;
      const x = x0 - padX; const y = y0 - padTop; const w = x1 - x0 + padX * 2; const h = y1 - y0 + padTop + padB;
      this._roundRect(x, y, w, h, 12);
      ctx.fillStyle = 'rgba(255,255,255,0.018)';
      ctx.fill();
      ctx.setLineDash([3, 4]);
      ctx.strokeStyle = 'rgba(255,255,255,0.11)';
      ctx.lineWidth = 1;
      ctx.stroke();
      ctx.setLineDash([]);
      labels.push([DEVICES[dev], x + 8, y + 5]);
    });
    ctx.restore();
    this._devLabels = labels;
  }

  /** Device names, drawn over the tubes on a small plate so they stay readable. */
  _drawDeviceLabels() {
    const { ctx } = this;
    ctx.save();
    ctx.font = `${this.font * 0.9}px ui-monospace, SFMono-Regular, Menlo, monospace`;
    ctx.textBaseline = 'top';
    ctx.textAlign = 'left';
    (this._devLabels || []).forEach(([t, x, y]) => {
      const w = ctx.measureText(t).width;
      ctx.fillStyle = 'rgba(11,11,16,0.85)';
      this._roundRect(x - 3, y - 2, w + 6, this.font + 3, 4);
      ctx.fill();
      ctx.fillStyle = COLORS.faint;
      ctx.fillText(t, x, y);
    });
    ctx.restore();
  }

  /* ------------------------------------------------------------ bubble spheres (the apps' entity style) */

  /** A cached sprite of a half-transparent bubble sphere of radius r (css px) in colour col. */
  _sprite(r, col) {
    if (!this.spriteCache) this.spriteCache = new Map();
    const key = `${col}|${Math.round(r * 10)}|${this.dpr}`;
    let c = this.spriteCache.get(key);
    if (c) return c;
    const dpr = this.dpr;
    const pad = r * 2.3;
    const size = Math.ceil(pad * 2 * dpr);
    c = document.createElement('canvas');
    c.width = size; c.height = size;
    const g = c.getContext('2d');
    g.scale(dpr, dpr);
    const cx = pad; const cy = pad;
    const [R, G, B] = hexRgb(col);
    const rgba = (a, m = 0) => `rgba(${Math.round(R + (255 - R) * m)},${Math.round(G + (255 - G) * m)},${Math.round(B + (255 - B) * m)},${a})`;
    const disc = (x, y, rr) => { g.beginPath(); g.arc(x, y, rr, 0, Math.PI * 2); };
    let gr = g.createRadialGradient(cx, cy, 0, cx, cy, r * 2.2);
    gr.addColorStop(0, rgba(0.9 * 0.38)); gr.addColorStop(0.35, rgba(0.35 * 0.38)); gr.addColorStop(1, rgba(0));
    g.fillStyle = gr; disc(cx, cy, r * 2.2); g.fill();
    g.save(); g.translate(cx, cy + r * 0.98); g.scale(1, 0.26);
    gr = g.createRadialGradient(0, 0, 0, 0, 0, r * 0.85); gr.addColorStop(0, 'rgba(0,0,0,0.5)'); gr.addColorStop(1, 'rgba(0,0,0,0)');
    g.fillStyle = gr; disc(0, 0, r * 0.85); g.fill(); g.restore();
    g.fillStyle = 'rgba(14,16,21,0.55)'; disc(cx, cy, r); g.fill();
    gr = g.createRadialGradient(cx, cy, 0, cx, cy, r);
    gr.addColorStop(0, rgba(0.24)); gr.addColorStop(0.7, rgba(0.32)); gr.addColorStop(1, rgba(0.62, 0.12));
    g.fillStyle = gr; disc(cx, cy, r); g.fill();
    gr = g.createRadialGradient(cx, cy + r * 0.76, 0, cx, cy + r * 0.76, r * 0.84);
    gr.addColorStop(0, rgba(0.22, 0.55)); gr.addColorStop(1, rgba(0, 0.55));
    g.fillStyle = gr; disc(cx, cy, r); g.fill();
    gr = g.createRadialGradient(cx, cy, 0, cx, cy, r);
    gr.addColorStop(0.72, 'rgba(255,255,255,0)'); gr.addColorStop(0.95, 'rgba(255,255,255,0.55)'); gr.addColorStop(1, 'rgba(255,255,255,0)');
    g.fillStyle = gr; disc(cx, cy, r); g.fill();
    gr = g.createLinearGradient(cx - r, cy - r, cx + r, cy + r);
    gr.addColorStop(0, 'rgba(34,211,238,0.34)'); gr.addColorStop(0.5, 'rgba(255,255,255,0.12)'); gr.addColorStop(1, 'rgba(167,139,250,0.34)');
    g.strokeStyle = gr; g.lineWidth = Math.max(1.2, r * 0.07); disc(cx, cy, r * 0.92); g.stroke();
    g.save(); g.translate(cx - r * 0.36, cy - r * 0.5); g.rotate(-32 * Math.PI / 180);
    gr = g.createLinearGradient(0, -r * 0.16, 0, r * 0.16); gr.addColorStop(0, 'rgba(255,255,255,0.8)'); gr.addColorStop(1, 'rgba(255,255,255,0.03)');
    g.fillStyle = gr; g.beginPath(); g.ellipse(0, 0, r * 0.38, r * 0.16, 0, 0, Math.PI * 2); g.fill(); g.restore();
    g.save(); g.translate(cx + r * 0.55, cy + r * 0.52); g.rotate(-42 * Math.PI / 180);
    g.fillStyle = 'rgba(255,255,255,0.55)'; g.beginPath(); g.ellipse(0, 0, r * 0.11, r * 0.055, 0, 0, Math.PI * 2); g.fill(); g.restore();
    g.fillStyle = rgba(0.9); disc(cx, cy, r * 0.56); g.fill();
    g.strokeStyle = rgba(0.7, 0.38); g.lineWidth = 1.1; disc(cx, cy, r - 0.5); g.stroke();
    this.spriteCache.set(key, c);
    return c;
  }

  _sphere(x, y, r, col) {
    const c = this._sprite(r, col);
    const s = c.width / this.dpr;
    this.ctx.drawImage(c, x - s / 2, y - s / 2, s, s);
  }

  _drawEdges() {
    const { ctx } = this;
    const sel = this.selected;
    const tw = clamp(this.R * 0.3, 3.5, 6);
    const tubeLine = (pa, pb, w, lit) => {
      ctx.lineWidth = w + 5; ctx.strokeStyle = lit ? 'rgba(224,54,95,0.32)' : 'rgba(0,0,0,0)';
      if (lit) { ctx.beginPath(); ctx.moveTo(pa.x, pa.y); ctx.lineTo(pb.x, pb.y); ctx.stroke(); }
      ctx.lineWidth = w; ctx.strokeStyle = lit ? 'rgba(122,40,62,0.95)' : '#2a303d';
      ctx.beginPath(); ctx.moveTo(pa.x, pa.y); ctx.lineTo(pb.x, pb.y); ctx.stroke();
      ctx.lineWidth = 1; ctx.strokeStyle = lit ? 'rgba(255,140,170,0.55)' : 'rgba(59,67,84,0.9)';
      ctx.beginPath(); ctx.moveTo(pa.x, pa.y); ctx.lineTo(pb.x, pb.y); ctx.stroke();
    };
    ctx.save();
    ctx.lineCap = 'round';
    this.edges.forEach(([a, b]) => {
      const pa = this._pos(a); const pb = this._pos(b);
      if (!pa || !pb) return;
      tubeLine(pa, pb, tw, !!sel && (a === sel || b === sel));
    });
    this.nodes.forEach((n) => {
      if (!n.client) return;
      tubeLine(this._pos(n.client), this._pos(n.id), tw * 0.6, !!sel && (n.id === sel || n.client === sel));
    });
    ctx.restore();
  }

  _packetColor(kind) {
    return { data: COLORS.amber, weights: COLORS.cyan, ctl: COLORS.crimsonGlow, pred: COLORS.mint, stat: COLORS.stat }[kind];
  }

  _drawPackets() {
    const { ctx } = this;
    ctx.save();
    for (const p of this.packets) {
      if (p.delay > 0) continue;
      const a = this._pos(p.path[p.seg]);
      const b = this._pos(p.path[p.seg + 1]);
      if (!a || !b) continue;
      const t = easeInOut(clamp(p.t, 0, 1)) * 0.85 + clamp(p.t, 0, 1) * 0.15;
      // small perpendicular offset so parallel packets don't overlap perfectly
      const dx = b.x - a.x; const dy = b.y - a.y; const len = Math.hypot(dx, dy) || 1;
      const off = p.jitter * 2.2;
      const x = lerp(a.x, b.x, t) + (-dy / len) * off;
      const y = lerp(a.y, b.y, t) + (dx / len) * off;
      const col = this._packetColor(p.kind);
      const size = p.kind === 'data' ? 3.4 : p.kind === 'weights' ? 4.2 : p.kind === 'stat' ? 2.6 : 3;

      // trail
      const tx = x - (dx / len) * size * 4.5;
      const ty = y - (dy / len) * size * 4.5;
      const grad = ctx.createLinearGradient(tx, ty, x, y);
      grad.addColorStop(0, 'rgba(0,0,0,0)');
      grad.addColorStop(1, col);
      ctx.strokeStyle = grad;
      ctx.globalAlpha = 0.55;
      ctx.lineWidth = size * 1.1;
      ctx.lineCap = 'round';
      ctx.beginPath();
      ctx.moveTo(tx, ty);
      ctx.lineTo(x, y);
      ctx.stroke();

      // glow
      ctx.globalAlpha = 0.18;
      ctx.fillStyle = col;
      ctx.beginPath();
      ctx.arc(x, y, size * 2.6, 0, Math.PI * 2);
      ctx.fill();
      ctx.globalAlpha = 1;

      ctx.fillStyle = col;
      if (p.kind === 'weights') {
        ctx.beginPath();
        ctx.moveTo(x, y - size * 1.25);
        ctx.lineTo(x + size * 1.25, y);
        ctx.lineTo(x, y + size * 1.25);
        ctx.lineTo(x - size * 1.25, y);
        ctx.closePath();
        ctx.fill();
      } else {
        ctx.beginPath();
        ctx.arc(x, y, size, 0, Math.PI * 2);
        ctx.fill();
      }
    }
    ctx.restore();
  }

  _drawNodes() {
    const { ctx } = this;
    const order = ['client', 'router', 'source', 'mainServer', 'apiServer', 'worker', 'ps'];
    const list = [...this.nodes.values()].sort((a, b) => order.indexOf(a.kind) - order.indexOf(b.kind));
    const mono = (w, k = 1) => `${w} ${this.font * k}px ui-monospace, SFMono-Regular, Menlo, monospace`;
    const ring = (p, rr, style, width = 1.3) => { ctx.beginPath(); ctx.arc(p.x, p.y, rr, 0, Math.PI * 2); ctx.strokeStyle = style; ctx.lineWidth = width; ctx.stroke(); };
    ctx.save();
    ctx.textAlign = 'center';
    ctx.textBaseline = 'middle';
    for (const n of list) {
      const p = this._pos(n.id);
      const r = this._radius(n);
      const isSel = this.selected === n.id;
      const isHov = this.hovered === n.id;

      // selection halo
      if (isSel || n.flash > 0) {
        ctx.save();
        ctx.globalAlpha = isSel ? 0.9 : n.flash * 0.8;
        ctx.strokeStyle = isSel ? COLORS.crimsonGlow : (n.kind === 'worker' && this.mode === 'federated' ? COLORS.cyan : COLORS.text);
        ctx.lineWidth = 1.5;
        ctx.beginPath();
        ctx.arc(p.x, p.y, r + 6 + (1 - n.flash) * (isSel ? 0 : 6), 0, Math.PI * 2);
        ctx.stroke();
        ctx.restore();
      }

      switch (n.kind) {
        case 'mainServer': {
          this._sphere(p.x, p.y, r, SPHERE.main);
          ctx.fillStyle = '#ffffff';
          ctx.font = mono(600, 0.8);
          ctx.fillText('main', p.x, p.y + 0.5);
          this._caption('main server + API', p.x, p.y + r + this.font * 0.9);
          break;
        }
        case 'apiServer': {
          this._sphere(p.x, p.y, r, SPHERE.main);
          ctx.fillStyle = '#ffffff';
          ctx.font = mono(600, 0.62);
          ctx.fillText('API', p.x, p.y + 0.5);
          break;
        }
        case 'router': {
          this._sphere(p.x, p.y, r, SPHERE.router);
          if (n.pulse > 0) ring(p, r + 2.5, `rgba(255,255,255,${n.pulse * 0.55})`);
          ctx.fillStyle = '#0a0b10';
          ctx.font = mono(700, 0.86);
          ctx.fillText(n.id.slice(1), p.x, p.y + 0.5);
          this._caption(this._name(n.id), p.x, p.y + r + this.font * 0.85, true);
          break;
        }
        case 'source': {
          if (n.pulse > 0) {
            ctx.save();
            ctx.globalAlpha = n.pulse * 0.6;
            ring(p, r + (1 - n.pulse) * r * 1.4, SPHERE.source, 1.2);
            ctx.restore();
          }
          this._sphere(p.x, p.y, r, SPHERE.source);
          const frac = clamp(n.budget / BATCHES_PER_PHASE, 0, 1);
          if (frac > 0) {
            ctx.beginPath();
            ctx.arc(p.x, p.y, r + 3, -Math.PI / 2, -Math.PI / 2 + frac * Math.PI * 2);
            ctx.strokeStyle = 'rgba(34,211,238,0.5)';
            ctx.lineWidth = 2;
            ctx.stroke();
          }
          ctx.fillStyle = '#0a0b10';
          ctx.font = mono(700, 0.86);
          ctx.fillText(n.id.slice(1), p.x, p.y + 0.5);
          this._caption(this._name(n.id), p.x, p.y + r + this.font * 0.85, true);
          break;
        }
        case 'client': {
          this._sphere(p.x, p.y, r, SPHERE.client);
          ctx.fillStyle = '#ffffff';
          ctx.font = mono(700, 0.86);
          ctx.fillText(n.id.slice(1), p.x, p.y + 0.5);
          this._caption(this._name(n.id), p.x, p.y + r + this.font * 0.85, true);
          break;
        }
        case 'worker': {
          const fed = this.mode === 'federated';
          this._sphere(p.x, p.y, r, SPHERE.worker);
          if (n.dropFlash > 0) ring(p, r + 1.5, `rgba(255,122,147,${0.5 + n.dropFlash * 0.5})`, 1.6);
          if (n.busy > 0) {
            const frac = 1 - n.busy / n.busyMax;
            ctx.beginPath();
            ctx.arc(p.x, p.y, r + 3, -Math.PI / 2, -Math.PI / 2 + frac * Math.PI * 2);
            ctx.strokeStyle = this.phaseType === 'training' ? COLORS.amber : COLORS.mint;
            ctx.lineWidth = 2;
            ctx.stroke();
            ctx.beginPath();
            ctx.arc(p.x, p.y, r * 0.3, 0, Math.PI * 2);
            ctx.fillStyle = '#fff7e6';
            ctx.fill();
          } else if (n.waiting) {
            ctx.save();
            ctx.setLineDash([2.5, 3]);
            ctx.lineDashOffset = -this.time * 14;
            ring(p, r + 3.5, COLORS.cyan, 1.4);
            ctx.restore();
          }
          if (fed && this.phaseType === 'training') {
            for (let i = 0; i < SYNC_MAX_COUNT; i++) {
              const a = -Math.PI * 0.75 + (i / (SYNC_MAX_COUNT - 1)) * Math.PI * 0.5;
              ctx.beginPath();
              ctx.arc(p.x + Math.cos(a) * (r + 7), p.y + Math.sin(a) * (r + 7), 1.4, 0, Math.PI * 2);
              ctx.fillStyle = i < n.syncCount ? COLORS.cyan : 'rgba(255,255,255,0.15)';
              ctx.fill();
            }
          }
          ctx.fillStyle = COLORS.muted;
          ctx.font = mono(400, 0.8);
          ctx.fillText(this._name(n.id), p.x, p.y + r + this.font * 0.95);
          break;
        }
        case 'ps': {
          const avg = n.avg > 0;
          this._sphere(p.x, p.y, r, SPHERE.fed);
          ctx.save();
          ctx.translate(p.x, p.y);
          ctx.rotate(n.spin);
          ctx.setLineDash([4, 5]);
          ctx.beginPath();
          ctx.arc(0, 0, r + 5, 0, Math.PI * 2);
          ctx.strokeStyle = `rgba(167,139,250,${avg ? 0.95 : 0.4})`;
          ctx.lineWidth = 1.2;
          ctx.stroke();
          ctx.restore();
          const total = this.workers().length;
          for (let i = 0; i < total; i++) {
            const a = -Math.PI / 2 + (i / total) * Math.PI * 2;
            ctx.beginPath();
            ctx.arc(p.x + Math.cos(a) * (r + 9), p.y + Math.sin(a) * (r + 9), 1.3, 0, Math.PI * 2);
            ctx.fillStyle = i < n.inbox.size ? COLORS.cyan : 'rgba(255,255,255,0.14)';
            ctx.fill();
          }
          ctx.fillStyle = '#ffffff';
          ctx.font = mono(600, 0.72);
          ctx.fillText('avg', p.x, p.y + 0.5);
          ctx.fillStyle = COLORS.muted;
          ctx.font = mono(400, 0.82);
          ctx.fillText('fed_server', p.x, p.y + r + this.font * 1.05);
          break;
        }
        default: break;
      }
      if (isHov) ring(p, r + 2, 'rgba(255,255,255,0.7)', 1.2);
    }
    ctx.restore();
  }

  _caption(text, x, y, strong = false) {
    const { ctx } = this;
    ctx.save();
    ctx.fillStyle = strong ? COLORS.text2 : COLORS.faint;
    ctx.font = `${this.font * 0.82}px ui-monospace, SFMono-Regular, Menlo, monospace`;
    ctx.fillText(text, x, y);
    ctx.restore();
  }

  _drawEffects() {
    const { ctx } = this;
    ctx.save();
    for (const e of this.effects) {
      if (e.kind !== 'drop') continue;
      const p = this._pos(e.id);
      if (!p) continue;
      const k = e.t / 0.8;
      ctx.globalAlpha = 1 - k;
      ctx.strokeStyle = '#ff7a93';
      ctx.lineWidth = 1.6;
      const s = 3.5;
      const x = p.x + this.R * 0.9;
      const y = p.y - this.R * 0.9 - k * 10;
      ctx.beginPath();
      ctx.moveTo(x - s, y - s); ctx.lineTo(x + s, y + s);
      ctx.moveTo(x + s, y - s); ctx.lineTo(x - s, y + s);
      ctx.stroke();
    }
    ctx.restore();
  }

  _drawHover() {
    if (!this.hovered || this.drag) return;
    const n = this.nodes.get(this.hovered);
    if (!n) return;
    const r = ROLES[n.kind];
    const p = this._pos(n.id);
    const { ctx } = this;
    const text = `${this._label(n)} · ${r.type}`;
    ctx.save();
    ctx.font = `600 ${this.font}px ui-sans-serif, system-ui, -apple-system, sans-serif`;
    const w = ctx.measureText(text).width + 16;
    const h = this.font + 12;
    let x = p.x - w / 2;
    let y = p.y - this._radius(n) - h - 12;
    x = clamp(x, 6, this.W - w - 6);
    if (y < 4) y = p.y + this._radius(n) + 16;
    this._roundRect(x, y, w, h, 7);
    ctx.fillStyle = 'rgba(14,14,20,0.95)';
    ctx.fill();
    ctx.strokeStyle = 'rgba(255,255,255,0.16)';
    ctx.lineWidth = 1;
    ctx.stroke();
    ctx.fillStyle = COLORS.text;
    ctx.textAlign = 'left';
    ctx.textBaseline = 'middle';
    ctx.fillText(text, x + 8, y + h / 2 + 0.5);
    ctx.restore();
  }
}
