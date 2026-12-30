"""Schedule independent ERT hosts and remember whole-suite durations."""
from concurrent.futures import ThreadPoolExecutor, as_completed
from contextlib import suppress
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

SUCCESS = ('pass', 'skip', 'empty')


def descendants(root: int) -> list[int]:
    """Live descendant PIDs of ROOT via POSIX ps (covers separate sessions on macOS)."""
    try:
        out = subprocess.check_output(['ps', '-eo', 'pid=,ppid='], text=True, stderr=subprocess.DEVNULL)
    except (OSError, subprocess.SubprocessError):
        return []
    children: dict[int, list[int]] = {}
    for line in out.splitlines():
        parts = line.split()
        if len(parts) == 2 and parts[0].isdigit() and parts[1].isdigit():
            children.setdefault(int(parts[1]), []).append(int(parts[0]))
    found, stack = [], [root]
    while stack:
        for child in children.get(stack.pop(), ()):
            found.append(child)
            stack.append(child)
    return found


def tagged(tag: str) -> list[int]:
    """PIDs carrying ROMACS_ERT_RUN=TAG via BSD/procps ps ewwx (catches reparented orphans)."""
    try:
        out = subprocess.check_output(['ps', 'ewwx'], text=True, stderr=subprocess.DEVNULL)
    except (OSError, subprocess.SubprocessError):
        return []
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


def end_tree(process: subprocess.Popen, tag: str = '') -> None:
    """Terminate PROCESS's group and any separate-session descendants on non-Linux hosts."""
    seen = descendants(process.pid) + (tagged(tag) if tag else [])
    with suppress(ProcessLookupError, PermissionError):
        os.killpg(process.pid, signal.SIGKILL)
    if process.returncode is None:
        seen.extend(descendants(process.pid))
        with suppress(ProcessLookupError, PermissionError):
            process.kill()
        process.wait()
    if tag:
        seen.extend(tagged(tag))
    targets = list(dict.fromkeys(reversed(seen)))
    for pid in targets:
        with suppress(ProcessLookupError, PermissionError):
            os.kill(pid, signal.SIGKILL)
    deadline = time.monotonic() + 1.0
    while targets and time.monotonic() < deadline:
        targets = [pid for pid in targets if _alive(pid)]
        if targets:
            time.sleep(0.01)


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


def json_summary(results, args, files, counts, elapsed, slow, code, caught, fault,
                 shown, nothing, prefix):
    completed = {r['path'] for r in results}
    unstarted = [str(shown(p)) for p in files if p not in completed]
    rows, failures = [], []
    for result in results:
        path = str(shown(result['path']))
        row = dict(file=path, counts={k: result[k] for k in nothing})
        row.update({k: result[k] for k in ('status', 'reason', 'elapsed', 'log') if k in result})
        if result['status'] not in SUCCESS and 'log' not in row:
            tail = '\n'.join(l for l in result.get('output', '').split('\n') if not l.startswith(prefix)).strip()
            if tail:
                row['output'] = tail[-4000:]
        rows.append(row)
        failures.extend(dict(file=path, **item) for item in result.get('failures', ()))
    verdict = {0: 'passed', 1: 'failed', 2: 'incomplete'}.get(code, 'interrupted')
    if code == 2 and not fault:
        fault = next((r['reason'] for r in results if r.get('log_error')), None)
    return dict(verdict=verdict, exit=code, partial=bool(caught or unstarted), reason=fault, counts=counts, elapsed=elapsed,
                selected_files=len(files), completed_files=len(rows), files=rows, failures=failures,
                unstarted_files=unstarted,
                module_files=getattr(args, 'module_files', {}),
                slow=[dict(file=str(shown(p)), test=name, cpu=cpu) for cpu, name, p in slow])
