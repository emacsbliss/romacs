"""Read cgroup v2 paths and flat keyed counters without failing a run."""
from pathlib import Path

CGROUPS = Path('/sys/fs/cgroup')


def cgroup_path(text, root=CGROUPS):
    """The v2 cgroup under ROOT that /proc/PID/cgroup's TEXT names, or None."""
    names = [line[3:] for line in text.splitlines() if line.startswith('0::')]
    return root / names[0].lstrip('/') if names else None


def counter(text, name):
    """The value of NAME in a flat keyed cgroup file's TEXT, or None."""
    return next((attempt(int, line[len(name):]) for line in text.splitlines() if line.startswith(name + ' ')), None)


def read(path):
    return attempt(path.read_text) or ''


def attempt(action, *args):
    """ACTION's result, or None if it failed: no measurement may fail a run."""
    try:
        return action(*args)
    except Exception:
        return None
