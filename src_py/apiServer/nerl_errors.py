################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""
Error hierarchy of the apiServer.

Every error raised by the apiServer protocol layer (events sync, transmitter,
experiment phases) derives from NerlnetError.  The classes also derive from the
builtin exceptions that older callers catch, so existing code keeps working:

    NerlnetError(Exception)
    ├── NerlnetSyncError(AssertionError)          waiting for a main server event failed
    │   ├── NerlnetTimeoutError(TimeoutError)     the event did not arrive in time
    │   ├── NerlnetMainServerError                the main server reported an error  (.reason)
    │   └── NerlnetAbortedError                   the wait was aborted (cancel / NerlWorld)
    ├── NerlnetTransportError(ConnectionError)    an HTTP request could not be delivered  (.url .cause)
    │   └── NerlnetHttpError                      the peer answered with a non 2xx status (.status .body)
    ├── NerlnetPhaseError                         an experiment phase failed  (.phase_name .partial_stats)
    └── NerlnetConfigError(ValueError)            the dc / conn jsons are invalid  (.errors .warnings .infos)

Sync errors subclass AssertionError because EventSync used to assert on errors;
NerlWorld (src_py/nerlWorldBridge) translates AssertionError into a session error.
"""


class NerlnetError(Exception):
    """Base class of every apiServer error."""


class NerlnetSyncError(NerlnetError, AssertionError):
    """Waiting for an event of the main server failed."""

    def __init__(self, message: str = "", event=None):
        super().__init__(message)
        self.event = event


class NerlnetTimeoutError(NerlnetSyncError, TimeoutError):
    """An awaited event did not arrive within its timeout."""

    def __init__(self, message: str = "", event=None, timeout=None):
        super().__init__(message, event)
        self.timeout = timeout


class NerlnetMainServerError(NerlnetSyncError):
    """The main server reported an error while the apiServer was waiting."""

    def __init__(self, message: str = "", event=None, reason: str = ""):
        super().__init__(message, event)
        self.reason = reason


class NerlnetAbortedError(NerlnetSyncError):
    """A wait was aborted on purpose (user cancel, NerlWorld timeout, reset)."""

    def __init__(self, message: str = "", event=None, reason: str = ""):
        super().__init__(message, event)
        self.reason = reason


class NerlnetTransportError(NerlnetError, ConnectionError):
    """An HTTP request to a Nerlnet entity could not be completed."""

    def __init__(self, message: str = "", url: str = "", cause: BaseException = None):
        super().__init__(message)
        self.url = url
        self.cause = cause


class NerlnetHttpError(NerlnetTransportError):
    """A Nerlnet entity answered an HTTP request with a non 2xx status."""

    def __init__(self, message: str = "", url: str = "", status: int = 0, body: str = "", cause: BaseException = None):
        super().__init__(message, url, cause)
        self.status = status
        self.body = body


class NerlnetPhaseError(NerlnetError):
    """An experiment phase failed; partial_stats holds the stats of the phases that completed."""

    def __init__(self, message: str = "", phase_name: str = "", partial_stats: list = None):
        super().__init__(message)
        self.phase_name = phase_name
        self.partial_stats = partial_stats if partial_stats is not None else []


class NerlnetConfigError(NerlnetError, ValueError):
    """The dc / conn jsons are invalid (linksProperties, router policies): the messages the main server reports at deploy."""

    def __init__(self, message: str = "", errors: list = None, warnings: list = None, infos: list = None):
        super().__init__(message)
        self.errors = list(errors or [])
        self.warnings = list(warnings or [])
        self.infos = list(infos or [])
