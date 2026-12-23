################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Validation of linksProperties (conn_*.json) - mirrors src_erl/NerlnetApp/src/nerlLinksProperties.erl.

linksProperties is a sibling of connectionsMap describing per-link network
emulation (latency, jitter, bandwidth, loss, queue):

    "linksProperties": {
        "default": {"latencyMs": 0, "jitterMs": 0, "bandwidthKbps": 0,
                    "lossPct": 0, "queuePkts": 0, "lossClasses": ["data"]},
        "r1->c1":  {"latencyMs": 20},        directed link r1 to c1
        "r1<->r2": {"bandwidthKbps": 1000}   both directions
    }

Endpoints must be adjacent in the communication graph: every connectionsMap
entry is an edge in both directions, and a router connected to mainServer is
also connected to apiServer (as jsonParser builds the graph).  Values are >= 0
(integers, floats or numeric strings), lossPct <= 100, 0 means unlimited for
bandwidthKbps and queuePkts.  lossClasses lists traffic classes
(control | fl | data | bulk) subject to emulated loss.

outages lists the windows during which the link is down, in milliseconds
relative to the moment the transport of the sending entity is configured:

        "r2->r1": {"outages": [[20000, 35000], [60000, 61000]]}

Each window is [startMs, endMs] with 0 <= startMs < endMs (numbers or numeric
strings); windows may be given in any order but must not overlap (parsed:
sorted by start).  While a window is open every request on the link fails
as connect_failed without being sent (emulates a link failure; the router
failover detects it).  Devices running a Nerlnet release older than 1.7.2
reject a conn file that uses outages (unknown property).

    validate(conn_json, dc_json=None) -> list[str]   all errors ([] = valid)
    parse(conn_json, dc_json=None)    -> {"default": props, (from, to): props}  (ValueError on the first error)
"""

import json
import math
import re

CONNECTIONS_MAP_FIELD = "connectionsMap"
LINKS_PROPERTIES_FIELD = "linksProperties"
LINKS_DEFAULT_KEY = "default"
LINK_DIRECTED_SEP = "->"
LINK_BIDIRECTIONAL_SEP = "<->"
MAIN_SERVER_NAME = "mainServer"
API_SERVER_NAME = "apiServer"

LINK_MAX_LOSS_PCT = 100
LINK_TRAFFIC_CLASSES = ["control", "fl", "data", "bulk"]
# numeric property -> maximum value (None = unbounded)
LINK_NUMERIC_PROPS = {"latencyMs": None, "jitterMs": None, "bandwidthKbps": None,
                      "lossPct": LINK_MAX_LOSS_PCT, "queuePkts": None}
LINK_PROPS = list(LINK_NUMERIC_PROPS) + ["lossClasses", "outages"]
LINK_BUILTIN_DEFAULTS = {"latencyMs": 0, "jitterMs": 0, "bandwidthKbps": 0,
                         "lossPct": 0, "queuePkts": 0, "lossClasses": ["data"], "outages": []}


class LinksPropertiesError(ValueError):
    """An invalid linksProperties entry (.key is the entry key)."""

    def __init__(self, key, message: str):
        super().__init__(f"linksProperties[{key!r}]: {message}")
        self.key = key


def builtin_defaults() -> dict:
    return {key: (list(value) if isinstance(value, list) else value) for key, value in LINK_BUILTIN_DEFAULTS.items()}


def _parse_outages(key, value) -> list:
    """[[startMs, endMs], ...] -> windows sorted by start ([start, end] numbers, 0 <= start < end, no overlap)"""
    if not isinstance(value, list):
        raise LinksPropertiesError(key, f"outages must be a list of [startMs, endMs] windows, got {value!r}")
    windows = []
    for window in value:
        if not isinstance(window, list) or len(window) != 2:
            raise LinksPropertiesError(key, f"outages: a window must be [startMs, endMs], got {window!r}")
        start, end = _to_number(window[0]), _to_number(window[1])
        if start is None or end is None:
            raise LinksPropertiesError(key, f"outages: window bounds must be numbers, got {window!r}")
        if start < 0 or end <= start:
            raise LinksPropertiesError(key, f"outages: a window needs 0 <= startMs < endMs, got {window!r}")
        windows.append([start, end])
    windows.sort()
    for (_, previous_end), (start, end) in zip(windows, windows[1:]):
        if start < previous_end:
            raise LinksPropertiesError(key, f"outages: windows overlap at {start} ms")
    return windows


def _load(json_or_path):
    """Accepts a decoded json dict, a json string or a path to a json file."""
    if json_or_path is None or isinstance(json_or_path, dict):
        return json_or_path
    text = str(json_or_path)
    if text.lstrip().startswith("{"):
        return json.loads(text)
    with open(text) as json_file:
        return json.load(json_file)


def _dc_entity_names(dc_json: dict) -> set:
    """Entity names of the devices of a DC json (the vertices of the Erlang graph)."""
    names = set()
    for device in dc_json.get("devices", []) or []:
        entities = device.get("entities", "")
        if isinstance(entities, str):
            entities = entities.split(",")
        names.update(str(entity).strip() for entity in entities if str(entity).strip())
    return names


def communication_graph(conn_json: dict, dc_json: dict = None):
    """
    (vertices, adjacency) of the communication graph as jsonParser builds it:
    adjacency is a set of directed (from, to) edges.
    """
    connections = conn_json.get(CONNECTIONS_MAP_FIELD, {}) or {}
    if not isinstance(connections, dict):
        raise LinksPropertiesError(CONNECTIONS_MAP_FIELD, f"not an object: {connections!r}")
    edges = set()
    vertices = set()
    for router, entities in connections.items():
        router = str(router).strip()
        vertices.add(router)
        if isinstance(entities, str):
            entities = entities.split(",")
        for entity in entities or []:
            entity = str(entity).strip()
            vertices.add(entity)
            edges.update({(router, entity), (entity, router)})
            if entity == MAIN_SERVER_NAME:
                vertices.add(API_SERVER_NAME)
                edges.update({(router, API_SERVER_NAME), (API_SERVER_NAME, router)})
    if dc_json is not None:
        vertices |= _dc_entity_names(dc_json)
    return vertices, edges


# Numeric strings accepted by nerlLinksProperties:to_number/1 (binary_to_integer, then
# binary_to_float): Python's int()/float() also take "1e3", ".5", "1_000", "nan" and "inf",
# which the main server rejects - validate() must not pass a file the cluster refuses.
_ERL_INTEGER_RE = re.compile(r"[+-]?[0-9]+")
_ERL_FLOAT_RE = re.compile(r"[+-]?[0-9]+\.[0-9]+(?:[eE][+-]?[0-9]+)?")


def _to_number(value):
    """int/float or numeric string -> number; None when not numeric (same rules as the Erlang parser)"""
    if isinstance(value, bool):
        return None
    if isinstance(value, int):
        return value
    if isinstance(value, float):
        # NaN / Infinity literals are accepted by Python's json but not by jsx
        return value if math.isfinite(value) else None
    if isinstance(value, str):
        text = value.strip()
        if _ERL_INTEGER_RE.fullmatch(text):
            return int(text)
        if _ERL_FLOAT_RE.fullmatch(text):
            return float(text)
        return None
    return None


def _parse_link_key(key, vertices: set, edges: set) -> list:
    """"A->B" -> [(A, B)]; "A<->B" -> [(A, B), (B, A)]"""
    if not isinstance(key, str):
        raise LinksPropertiesError(key, "bad link key (expected 'A->B' or 'A<->B')")
    if LINK_BIDIRECTIONAL_SEP in key:
        from_name, to_name = key.split(LINK_BIDIRECTIONAL_SEP, 1)
        bidirectional = True
    elif LINK_DIRECTED_SEP in key:
        from_name, to_name = key.split(LINK_DIRECTED_SEP, 1)
        bidirectional = False
    else:
        raise LinksPropertiesError(key, "bad link key (expected 'A->B' or 'A<->B')")
    from_name, to_name = from_name.strip(), to_name.strip()
    if not from_name or not to_name:
        raise LinksPropertiesError(key, "bad link key (expected 'A->B' or 'A<->B')")
    for name in (from_name, to_name):
        if name not in vertices:
            raise LinksPropertiesError(key, f"unknown entity {name}")
    if from_name == to_name:
        raise LinksPropertiesError(key, "self link")
    if (from_name, to_name) not in edges:
        raise LinksPropertiesError(key, f"{from_name} and {to_name} are not adjacent in connectionsMap")
    if bidirectional:
        if (to_name, from_name) not in edges:
            raise LinksPropertiesError(key, f"{to_name} and {from_name} are not adjacent in connectionsMap")
        return [(from_name, to_name), (to_name, from_name)]
    return [(from_name, to_name)]


def _parse_props(key, props, base: dict) -> dict:
    if not isinstance(props, dict):
        raise LinksPropertiesError(key, f"properties must be an object, got {props!r}")
    parsed = dict(base)
    for prop, value in props.items():
        if prop not in LINK_PROPS:
            raise LinksPropertiesError(key, f"unknown property {prop} (known: {', '.join(LINK_PROPS)})")
        if prop == "lossClasses":
            if not isinstance(value, list):
                raise LinksPropertiesError(key, f"lossClasses must be a list, got {value!r}")
            classes = []
            for traffic_class in value:
                normalized = str(traffic_class).strip().lower()
                if normalized not in LINK_TRAFFIC_CLASSES:
                    raise LinksPropertiesError(key, f"lossClasses: unknown class {traffic_class!r} (known: {', '.join(LINK_TRAFFIC_CLASSES)})")
                classes.append(normalized)
            parsed[prop] = classes
            continue
        if prop == "outages":
            parsed[prop] = _parse_outages(key, value)
            continue
        number = _to_number(value)
        if number is None:
            raise LinksPropertiesError(key, f"{prop} must be a number, got {value!r}")
        if number < 0:
            raise LinksPropertiesError(key, f"{prop} must be >= 0, got {value!r}")
        maximum = LINK_NUMERIC_PROPS[prop]
        if maximum is not None and number > maximum:
            raise LinksPropertiesError(key, f"{prop} must be <= {maximum}, got {value!r}")
        parsed[prop] = number
    return parsed


def _parse(conn_json, dc_json, collect_errors: list = None) -> dict:
    """Parses linksProperties; raises on the first error unless collect_errors is a list."""
    def fail(error):
        if collect_errors is None:
            raise error
        collect_errors.append(str(error))

    conn_json = _load(conn_json)
    dc_json = _load(dc_json)
    if not isinstance(conn_json, dict):
        fail(LinksPropertiesError("connectionsJson", f"not an object: {conn_json!r}"))
        return {}
    links = conn_json.get(LINKS_PROPERTIES_FIELD, None)
    if links is None:
        return {LINKS_DEFAULT_KEY: builtin_defaults()}
    if not isinstance(links, dict):
        fail(LinksPropertiesError(LINKS_PROPERTIES_FIELD, f"not an object: {links!r}"))
        return {}
    try:
        vertices, edges = communication_graph(conn_json, dc_json)
    except LinksPropertiesError as error:
        fail(error)
        return {}
    default = builtin_defaults()
    if LINKS_DEFAULT_KEY in links:
        try:
            default = _parse_props(LINKS_DEFAULT_KEY, links[LINKS_DEFAULT_KEY], default)
        except LinksPropertiesError as error:
            fail(error)
    parsed = {LINKS_DEFAULT_KEY: default}
    for key in sorted(k for k in links if k != LINKS_DEFAULT_KEY):
        try:
            directions = _parse_link_key(key, vertices, edges)
            props = _parse_props(key, links[key], default)
            for edge in directions:
                if edge in parsed:
                    raise LinksPropertiesError(key, f"duplicate link {edge[0]}->{edge[1]}")
                parsed[edge] = props
        except LinksPropertiesError as error:
            fail(error)
    return parsed


def parse(conn_json, dc_json=None) -> dict:
    """
    {"default": props, (from, to): props} of a conn json (dict, json string or path).
    Raises LinksPropertiesError (a ValueError) on the first invalid entry.
    """
    return _parse(conn_json, dc_json)


def validate(conn_json, dc_json=None) -> list:
    """All linksProperties errors of a conn json as messages ([] when valid)."""
    errors = []
    try:
        _parse(conn_json, dc_json, errors)
    except (OSError, ValueError) as error: # unreadable file / invalid json
        errors.append(f"cannot read connections json: {error}")
    return errors


def lookup(from_name: str, to_name: str, parsed: dict) -> dict:
    """Properties of the directed link from_name -> to_name (the default when unspecified)."""
    return parsed.get((from_name, to_name), parsed.get(LINKS_DEFAULT_KEY, builtin_defaults()))
