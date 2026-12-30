"""Schedule independent ERT hosts and remember whole-suite durations."""
from concurrent.futures import ThreadPoolExecutor, as_completed
from contextlib import contextmanager, suppress
import json
import math
import os
from pathlib import Path
import signal
import subprocess
import tempfile
from threading import Event
import time
from typing import Callable

from ert_report import SUCCESS

PS_TIMEOUT = 2.0


def descendants(root: int, previous=()) -> list[int]:
    """Include previously observed children still alive after reparenting."""
    out = subprocess.check_output(['ps', '-eo', 'pid=,ppid='], text=True, errors='replace',
                                  stderr=subprocess.DEVNULL, timeout=PS_TIMEOUT)
    children: dict[int, list[int]] = {}
    live = set()
    for line in out.splitlines():
        parts = line.split()
        if len(parts) == 2 and parts[0].isdigit() and parts[1].isdigit():
            pid, parent = map(int, parts)
            children.setdefault(parent, []).append(pid)
            live.add(pid)
    found = dict.fromkeys(pid for pid in previous if pid in live)
    stack = [root, *found]
    while stack:
        for child in children.get(stack.pop(), ()):
            if child not in found:
                found[child] = None
                stack.append(child)
    return list(found)


def tagged(tag: str) -> list[int]:
    """PIDs carrying ROMACS_ERT_RUN=TAG via BSD/procps ps ewwx (catches reparented orphans)."""
    out = subprocess.check_output(['ps', 'ewwx'], text=True, errors='replace', stderr=subprocess.DEVNULL,
                                  timeout=PS_TIMEOUT)
    marker, me, found = f'ROMACS_ERT_RUN={tag}', os.getpid(), []
    for line in out.splitlines():
        if marker in line:
            head = line.split(None, 1)[0]
            if head.isdigit() and (pid := int(head)) != me:
                found.append(pid)
    return found


def _alive(pid: int) -> bool:
    try:
        os.kill(pid, 0)
        return True
    except ProcessLookupError:
        return False
    except PermissionError:
        return True


class ChildWatch:
    """Keep the last live snapshot, avoiding stale PIDs from long-finished children."""

    def __init__(self):
        self.pids: list[int] = []
        self.warnings: set[str] = set()

    @contextmanager
    def scan(self, name):
        try:
            yield
        except (OSError, subprocess.SubprocessError, UnicodeDecodeError) as error:
            self.warnings.add(f'ps scan for {name} failed: {error}')

    def poll(self, pid: int) -> None:
        with self.scan('descendants'):
            self.pids = descendants(pid, self.pids)

    def collect_tagged(self, tag: str) -> None:
        if tag:
            with self.scan('tagged children'):
                self.pids.extend(tagged(tag))


def end_tree(process: subprocess.Popen, tag: str = '', watch: ChildWatch | None = None) -> list[str]:
    """Terminate PROCESS's group and separate sessions, returning cleanup warnings.
    Without Linux's subreaper a detached child clearing ROMACS_ERT_RUN can escape if the host exits before a poll.
    """
    watch = watch or ChildWatch()
    watch.poll(process.pid)
    watch.collect_tagged(tag)
    with suppress(ProcessLookupError, PermissionError):
        os.killpg(process.pid, signal.SIGKILL)
    if process.returncode is None:
        watch.poll(process.pid)
        with suppress(ProcessLookupError, PermissionError):
            process.kill()
        process.wait()
    watch.collect_tagged(tag)
    targets = list(dict.fromkeys(reversed(watch.pids)))
    for pid in targets:
        with suppress(ProcessLookupError, PermissionError):
            os.kill(pid, signal.SIGKILL)
    deadline = time.monotonic() + 1.0
    while targets and time.monotonic() < deadline:
        targets = [pid for pid in targets if _alive(pid)]
        if targets:
            time.sleep(0.01)
    if remaining := [pid for pid in targets if _alive(pid)]:
        watch.warnings.add(f'descendant PIDs still alive after cleanup deadline: {remaining}')
    return sorted(watch.warnings)


def default_jobs() -> int:
    return min(16, os.cpu_count() or 1)


def timings(store: Path) -> dict[str, float]:
    try:
        values = json.loads((store / 'timings.json').read_text(encoding='utf-8'))
        if isinstance(values, dict):
            return {key: value for key, value in values.items()
                    if type(value) in (float, int) and math.isfinite(value) and value > 0}
    except (OSError, ValueError, OverflowError, RecursionError):
        pass
    return {}


def remember(store: Path, durations: dict[str, float]) -> None:
    """Replace the shared hint atomically. Cache failures never change the run."""
    if not durations:
        return
    with suppress(OSError):
        stream = tempfile.NamedTemporaryFile(mode='w', dir=store, delete=False)
        temporary = Path(stream.name)
        try:
            with stream:
                json.dump(timings(store) | durations, stream)
            temporary.replace(store / 'timings.json')
        finally:
            temporary.unlink(missing_ok=True)


def dispatch_order(files: list[Path], jobs: int, known: dict[str, float], shown: Callable) -> list[int]:
    """Longest measured suites first, then unseen suites by decreasing size."""
    order = list(range(len(files)))
    if jobs == 1 or len(files) <= jobs:
        return order

    def priority(index):
        path = files[index]
        if seconds := known.get(str(shown(path))):
            return True, seconds
        try:
            return False, path.stat().st_size
        except OSError:
            return False, 0  # Let the suite's own load report a missing file.

    return sorted(order, key=priority, reverse=True)


def dispatch(jobs: int, files: list[Path], order: list[int], run: Callable,
             report: Callable, fail_fast: bool) -> list[dict]:
    """Report in completion order and return in input order. Close admission
    in the worker itself, before it can take another suite from the queue."""
    stopped = Event()

    def admitted(path):
        if stopped.is_set():
            return None
        result = run(path)
        if fail_fast and result is not None and result['status'] not in SUCCESS:
            stopped.set()
        return result

    results = [None] * len(files)
    with ThreadPoolExecutor(jobs) as pool:
        pending = {pool.submit(admitted, files[i]): i for i in order if not stopped.is_set()}
        for future in pending if jobs == 1 else as_completed(pending):
            if (result := future.result()) is not None:
                results[pending[future]] = result
                report(result)
    return [result for result in results if result is not None]
