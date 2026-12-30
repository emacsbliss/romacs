"""Schedule independent ERT hosts and remember whole-suite durations."""
from concurrent.futures import ThreadPoolExecutor, as_completed
from contextlib import suppress
import json
import math
import os
from pathlib import Path
import tempfile
from threading import Event
from typing import Callable

SUCCESS = ('pass', 'skip', 'empty')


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
