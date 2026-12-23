from collections import OrderedDict

ARGS_TYPE = 0
VALUE_TYPE = 1
IP_TYPE = 2
PORT_TYPE = 3
POLICY_TYPE = 4
DEVICE_TYPE = 5
ROUTER_TYPE = 6
CLIENT_TYPE = 7
SOURCE_TYPE = 8
WORKER_TYPE = 9
MAIN_SERVER_TYPE = 10
API_SERVER_TYPE = 11
SPECIAL_ENTITY_TYPE = 12
INFRA_TYPE = 13
DISTRIBUTED_SYSTEM_TYPE = 14
DISTRIBUTED_SYSTEM_TOKEN_TYPE = 15
OPTIMIZER_TYPE = 16
NONE_TYPE = -1

def comm_entity_type(in_type) -> bool:
    '''
    returns true if the input type is a communication supported type
    '''
    comm_types_list = [ROUTER_TYPE, CLIENT_TYPE, SOURCE_TYPE, MAIN_SERVER_TYPE, API_SERVER_TYPE]
    return True if in_type in comm_types_list else False

# DC router "policy" codes (see docs/Routing.md and src_erl/NerlnetApp/src/nerlRouting.erl)
RouterPolicyDict = {
    "routingTable": '0', # shortest path: one next hop per destination (the routing table of every release)
    "ecmp": '1'          # equal-cost multipath: destinations balanced over the equal-cost next hops
}

SourcePolicyDict = {
    "casting": '0',
    "roundRobin": '1',
    "random": '2'
}

SOURCE_TYPE_DICT_DEFAULT_SOURCE_TYPE = "csv"
SourceTypeDict = {
    "csv" : '0',      # data shipped by the API server (experiment flow CSV)
    "camDummy" : '1', # synthetic stream (test signals / camera stand-in)
    "sensor" : '2'    # live stream from a sensor driver, configured by the source "args" field
}

def get_inv_dict(in_dict):
    Keys = list(in_dict.keys())
    Values = list(in_dict.values())
    newDict = []
    for value, key in zip(Values,Keys):
        newDict.append((value,key))
    return dict(newDict)

