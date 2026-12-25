################################################
# Nerlnet - 2026 GPL-3.0 license
# Authors: David Leon
################################################
"""Showing the figures drawn by the statistics helpers."""
import matplotlib
import matplotlib.pyplot as plt


# matplotlib's built-in backends that draw to files only (show() displays nothing)
_NON_INTERACTIVE_BACKENDS = {"agg", "cairo", "pdf", "pgf", "ps", "svg", "template"}


def _non_interactive_backend() -> bool:
    return str(matplotlib.get_backend()).lower() in _NON_INTERACTIVE_BACKENDS


def show_figure():
    """
    plt.show() for the current figure. On a non-interactive backend (Agg in scripts, CI, the NerlWorld
    bridge) show() displays nothing and leaves the figure in pyplot's registry, so every plot call kept
    its figure (the confusion matrix grids are tens of MB) for the life of the process: it is closed.
    A figure a caller saved with savefig() before is already written.
    Interactive backends (windows, Jupyter inline and widget) keep their usual behaviour.
    """
    if _non_interactive_backend():
        plt.close(plt.gcf()) # show() would only warn that the figure cannot be shown
    else:
        plt.show()
