"""
Puts the Nerlnet Python packages (src_py/apiServer, ...) on sys.path for the
example notebooks: `import set_jupyter_env` before `from apiServer import *`.

The checkout is $NERLNET_HOME (or $NERLNET_PATH) when it points to one, else the
checkout that contains this file (or the notebook's working directory).
Kernels started by ./NerlnetJupyterLaunch.sh already have these paths.
"""
import os
import sys
from pathlib import Path


def _is_checkout(path: Path) -> bool:
    return (path / "src_py" / "apiServer").is_dir()


def nerlnet_home() -> Path:
    for var in ("NERLNET_HOME", "NERLNET_PATH"):
        value = os.environ.get(var, "").strip()
        if value and _is_checkout(Path(value).expanduser()):
            return Path(value).expanduser().resolve()
    for start in (Path(__file__).resolve().parent, Path.cwd().resolve()):
        for candidate in (start, *start.parents):
            if _is_checkout(candidate):
                return candidate
    raise RuntimeError("Nerlnet checkout not found: set NERLNET_HOME=/path/to/NErlNet "
                       "or start Jupyter with ./NerlnetJupyterLaunch.sh")


NERLNET_HOME = nerlnet_home()
for _path in (NERLNET_HOME / "src_py" / "nerlPlanner", NERLNET_HOME / "src_py", NERLNET_HOME / "src_py" / "apiServer"):
    if str(_path) not in sys.path:
        sys.path.insert(0, str(_path))
