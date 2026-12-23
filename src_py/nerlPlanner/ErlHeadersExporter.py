################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Shim of src_py/autogen/ErlHeadersExporter.py - the single source of truth of these
definitions (the build generates the C++/Erlang headers from autogen).
Every name of the autogen module is re-exported here; edit autogen, not this file.
"""
if __package__:  # imported as nerlPlanner.ErlHeadersExporter
    from ._autogen import reexport_autogen_module
else:            # imported (or run) with src_py/nerlPlanner on sys.path
    from _autogen import reexport_autogen_module

reexport_autogen_module('ErlHeadersExporter', globals())

if __name__ == "__main__":
    main()
