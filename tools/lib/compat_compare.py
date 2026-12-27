"""Judging a candidate's compatibility run against a baseline's (`tools/compat compare`).

Pure: it reads two runs' records and returns the verdicts.

- An ERT test the baseline passed must pass on the candidate.
- A package unit passes when its tests hold, its load check holds (when the
  baseline loaded it), and every journey it names passes.
- A journey runs at least twice on each binary.  It passes when all recorded
  end states agree.  A journey whose
  baseline runs differ is flaky on the baseline: it is reported apart and
  leaves the denominator.  A candidate's flake is a miss.
"""


def base_passed(base, files):
    """The tests in FILES the baseline passed, as (file, test)."""
    return [(f, t) for f in files for t, o in base['ert']['files'].get(f, {}).get('tests', {}).items()
            if o == 'passed']


def cand_outcome(cand, file, test):
    entry = cand['ert']['files'].get(file)
    if entry is None:
        return 'file not run'
    outcome = entry['tests'].get(test)
    if outcome is None:
        return f"not selected ({entry['status']}{': ' + entry['reason'] if entry.get('reason') else ''})"
    return outcome


def test_misses(base, cand, files):
    """Each baseline-passing test in FILES the candidate does not pass."""
    misses = []
    for file, test in base_passed(base, files):
        outcome = cand_outcome(cand, file, test)
        if outcome != 'passed':
            misses.append(f'{file}: {test}: {outcome}')
    return misses


def incomplete(entry):
    """Why ENTRY lacks enough observations to judge stability."""
    if len(entry.get('runs', [])) < 2:
        return 'need at least two completed runs'
    return None


def instability(runs):
    """The first repeat differing from the first run, if any."""
    return next((first_difference(runs[0], run) for run in runs[1:] if run != runs[0]), None)


def journey_verdict(base, cand, key):
    """('pass' | 'miss' | 'base-flaky' | 'missing', reason) for journey KEY."""
    b, c = base.get('journeys', {}).get(key), cand.get('journeys', {}).get(key)
    if b is None:
        return 'missing', 'not in the baseline run'
    if problem := b.get('error') or incomplete(b):
        raise ValueError(f'incomplete baseline journey {key}: {problem}')
    if difference := instability(b['runs']):
        return 'base-flaky', 'baseline runs differ: ' + difference
    if c is None:
        return 'miss', 'not in the candidate run'
    if c.get('error'):
        return 'miss', f"candidate could not run it: {c['error']}"
    if problem := incomplete(c):
        raise ValueError(f'incomplete candidate journey {key}: {problem}')
    if difference := instability(c['runs']):
        return 'miss', 'flaky on the candidate: ' + difference
    if c['runs'][0] != b['runs'][0]:
        return 'miss', first_difference(b['runs'][0], c['runs'][0])
    return 'pass', None


def first_difference(a, b, path=''):
    """Where two end states first differ, with both values, shortened."""
    if isinstance(a, dict) and isinstance(b, dict):
        for key in sorted(set(a) | set(b), key=str):
            if a.get(key) != b.get(key):
                return first_difference(a.get(key), b.get(key), f'{path}.{key}')
    if isinstance(a, list) and isinstance(b, list):
        for i, (x, y) in enumerate(zip(a, b)):
            if x != y:
                return first_difference(x, y, f'{path}[{i}]')
        if len(a) != len(b):
            return f'{path or "state"}: length {len(a)} -> {len(b)}'
    return f'{path or "state"}: {str(a)[:160]!r} -> {str(b)[:160]!r}'


def unit_verdict(base, cand, name, unit):
    """(passed, reasons, vacuous) for package unit NAME."""
    reasons = test_misses(base, cand, unit['files'])
    loaded = base['ert'].get('loads', {}).get(name)
    if loaded and loaded['loaded'] and not cand['ert'].get('loads', {}).get(name, {}).get('loaded'):
        reasons.append(f"(require '{unit.get('require')}) fails")
    flaky = []
    journeys = journey_keys(base, name)
    for key in journeys:
        verdict, why = journey_verdict(base, cand, key)
        if verdict == 'miss':
            reasons.append(f'journey {key}: {why}')
        elif verdict != 'pass':
            flaky.append(f'journey {key}: {verdict}: {why}')
    checked = base_passed(base, unit['files']) or (loaded and loaded['loaded']) or journeys
    return not reasons, reasons + flaky, not checked


def journey_keys(run, unit):
    """The keys in RUN of the journeys of package UNIT, one per display each ran on."""
    return sorted(k for k, entry in run.get('journeys', {}).items() if entry.get('package') == unit)


def compare(base, cand):
    """The verdicts: packages and interface journeys.
    A run of the journeys alone has no ERT part: it reads as empty."""
    empty = dict(units={}, files={}, loads={})
    base, cand = dict(base, ert=base.get('ert') or empty), dict(cand, ert=cand.get('ert') or empty)
    packages, interface = [], []
    units = base['ert']['units']
    packages_run = {entry['package'] for entry in base.get('journeys', {}).values() if entry.get('package')}
    for name in sorted(units.keys() | packages_run):
        unit = units.get(name, {'files': []})
        passed, reasons, vacuous = unit_verdict(base, cand, name, unit)
        packages.append(dict(unit=name, passed=passed, reasons=reasons, vacuous=vacuous))
    for key, entry in sorted(base.get('journeys', {}).items()):
        if entry.get('package'):
            continue
        verdict, why = journey_verdict(base, cand, key)
        interface.append(dict(journey=key, verdict=verdict, reason=why))
    return dict(packages=packages, journeys=interface)


def percent(part, whole):
    return 100.0 * part / whole if whole else 0.0


def render(result):
    """The report `tools/compat compare' prints."""
    lines = []
    packages = result['packages']
    passed = sum(u['passed'] for u in packages)
    lines.append(f'packages: {passed}/{len(packages)} units pass ({percent(passed, len(packages)):.1f}%)')
    journeys = [j for j in result['journeys'] if j['verdict'] != 'base-flaky']
    good = sum(j['verdict'] == 'pass' for j in journeys)
    lines.append(f'interface journeys: {good}/{len(journeys)} pass ({percent(good, len(journeys)):.1f}%)')
    lines.append('')
    for unit in packages:
        if not unit['passed']:
            lines.append(f"MISS unit {unit['unit']}")
            lines += [f'  {r}' for r in unit['reasons']]
    for journey in result['journeys']:
        if journey['verdict'] == 'miss':
            lines.append(f"MISS journey {journey['journey']}: {journey['reason']}")
    flaky = [j for j in result['journeys'] if j['verdict'] == 'base-flaky']
    flaky += [dict(journey=r) for u in packages for r in u['reasons'] if 'base-flaky' in r]
    if flaky:
        lines.append('')
        lines.append('flaky on the baseline (not counted):')
        lines += [f"  {j['journey']}{': ' + j['reason'] if j.get('reason') else ''}" for j in flaky]
    vacuous = [u['unit'] for u in packages if u['vacuous']]
    if vacuous:
        lines.append('')
        lines.append(f'units with nothing the baseline passed (pass vacuously): {" ".join(vacuous)}')
    return '\n'.join(lines)


def run_summary(run):
    """One run's counts, per part: its ERT tests (selected, started, passed,
    failed, skipped, missing), its files' classes, its load checks, and its
    journeys per display (selected, run, stable, flaky, errors)."""
    ert = run.get('ert') or dict(units={}, files={}, loads={})
    units = ert['units']
    lines = []
    files = sorted({f for u in units.values() for f in u['files']})
    entries = [ert['files'][f] for f in files if f in ert['files']]
    outcomes = [o for e in entries for o in e['tests'].values()]
    count = {o: outcomes.count(o) for o in ('passed', 'failed', 'skipped', 'quit', 'missing')}
    classes = {c: sum(e['status'] == c for e in entries) for c in ('pass', 'fail', 'skip', 'timeout', 'incomplete', 'empty')}
    lines.append(f"packages ERT: units={len(units)} files={len(files)} "
                 f"run={len(entries)} tests selected={len(outcomes)} "
                 f"started={len(outcomes) - count['missing']} passed={count['passed']} "
                 f"failed={count['failed'] + count['quit']} skipped={count['skipped']} "
                 f"files: {' '.join(f'{k}={v}' for k, v in classes.items() if v)}")
    loads = ert.get('loads', {})
    lines.append(f"load checks: {len(loads)}, loaded {sum(v['loaded'] for v in loads.values())}")
    journeys = run.get('journeys', {})
    differences = {k: instability(j['runs']) for k, j in journeys.items() if not j.get('error') and not incomplete(j)}
    for display in sorted({k.split(':', 1)[0] for k in journeys}):
        for part, member in (('packages', True), ('interface', False)):
            keys = [k for k in journeys if k.startswith(display + ':')
                    and bool(journeys[k].get('package')) == member]
            ran = [k for k in keys if k in differences]
            stable = [k for k in ran if differences[k] is None]
            lines.append(f'{display} {part} journeys: selected={len(keys)} ran={len(ran)} stable={len(stable)} '
                         f'flaky={len(ran) - len(stable)} errors={len(keys) - len(ran)}')
    for key in sorted(journeys):
        entry = journeys[key]
        if entry.get('error'):
            lines.append(f"  couldn't run {key}: {entry['error'][:300]}")
        elif problem := incomplete(entry):
            lines.append(f'  incomplete {key}: {problem}')
        elif differences[key]:
            lines.append(f"  flaky {key}: {differences[key][:300]}")
    return '\n'.join(lines)
