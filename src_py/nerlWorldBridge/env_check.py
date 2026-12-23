################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Environment checks used by the NerlWorld "Environment doctor".

Only the standard library is imported here so that the check works even in an
interpreter where none of the Nerlnet requirements are installed yet.
"""

import importlib.util
import os
import platform
import sys

# (import name, pip requirement name) pairs from src_py/requirements.txt that ApiServer needs.
REQUIRED_PACKAGES = (
    ("comm", "comm"),
    ("flask", "Flask"),
    ("flask_restful", "Flask_RESTful"),
    ("IPython", "ipython"),
    ("matplotlib", "matplotlib"),
    ("numpy", "numpy"),
    ("pandas", "pandas"),
    ("requests", "Requests"),
    ("sklearn", "scikit_learn"),
    ("seaborn", "seaborn"),
    ("huggingface_hub", "huggingface_hub"),
)

# Packages that are nice to have but not needed for running experiments.
OPTIONAL_PACKAGES = (
    ("torch", "torch"),
    ("ipywidgets", "ipywidgets"),
)


def package_status(packages) -> dict:
    """Return {pip_name: bool} telling whether each package is importable."""
    status = {}
    for import_name, pip_name in packages:
        try:
            status[pip_name] = importlib.util.find_spec(import_name) is not None
        except (ImportError, ValueError):
            status[pip_name] = False
    return status


def environment_report(nerlnet_path: str) -> dict:
    """Collect everything the doctor needs to know about this interpreter."""
    required = package_status(REQUIRED_PACKAGES)
    api_server_dir = os.path.join(nerlnet_path, "src_py", "apiServer")
    return {
        "python": sys.executable,
        "python_version": platform.python_version(),
        "in_venv": sys.prefix != getattr(sys, "base_prefix", sys.prefix),
        "venv": sys.prefix,
        "packages": required,
        "optional_packages": package_status(OPTIONAL_PACKAGES),
        "missing": [name for name, ok in required.items() if not ok],
        "api_server_dir": api_server_dir,
        "api_server_found": os.path.isfile(os.path.join(api_server_dir, "apiServer.py")),
    }


if __name__ == "__main__":
    # `python env_check.py [nerlnet_path]` prints the report as one JSON line (used by the NerlWorld doctor).
    import json
    default_path = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
    print(json.dumps(environment_report(sys.argv[1] if len(sys.argv) > 1 else default_path)))
