#!/usr/bin/env python3
"""The native *Romacs* page is still even with motion enabled.
Type immediately, return to the page and edit beside it in a split.
"""

import argparse
import json
from pathlib import Path
import re
import subprocess
import time

import live_oracle as live
import scene_helpers as scenes

WIDTH, HEIGHT = 1600, 1000


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--binary', type=Path, required=True)
    parser.add_argument('--output', type=Path, required=True)
    parser.add_argument('--tools', type=Path)
    parser.add_argument('--timeout', type=float, default=120)
    a = parser.parse_args()
    a.output.mkdir(parents=True)
    report = {'binary': str(a.binary.resolve()), 'checks': [], 'failures': []}

    def check(name, ok, detail=None):
        report['checks'].append({'check': name, 'ok': bool(ok), 'detail': detail})
        if not ok:
            report['failures'].append(name)

    def tool(name):
        return str(a.tools / name) if a.tools else name

    stderr_path = a.output / 'binary.stderr'
    try:
        # *scratch*'s rows are read as text: no line-number column.
        with live.session(a.binary, a.output, prefix='landing-', init=live.NO_LINE_NUMBERS,
                          size=f'{WIDTH}x{HEIGHT}', env={'ROMACS_LAYER_ANIMATION': '1'},
                          tools=a.tools and str(a.tools)) as session:
            env, proc = session.env, session.process

            def rows(since=0):
                return [re.sub(r'^\s*\d+ ', '', r)
                        for r in scenes.rows(stderr_path.read_text(errors='replace')[since:])]

            def home():
                return any('Think of Romacs' in r for r in rows())

            scenes.wait(home, a.timeout, 'the landing', proc)

            def keys(*parts):
                subprocess.run(['wtype', *parts], env=env, check=True, timeout=20, stdin=subprocess.DEVNULL)
                time.sleep(0.3)

            def shot(name):
                path = a.output / f'{name}.png'
                subprocess.run([tool('grim'), str(path)], env=env, check=True, timeout=10)
                return path

            def differ(x, y, region):
                out = subprocess.run([tool('magick'), 'compare', '-metric', 'AE', f'{x}[{region}]', f'{y}[{region}]', 'null:'],
                                     capture_output=True, text=True)
                return float(out.stderr.split()[0] or 0)

            def ink(path, region):
                """The share of REGION's pixels brighter than the background."""
                out = subprocess.run([tool('magick'), str(path), '-crop', region, '-colorspace', 'Gray',
                                      '-threshold', '20%', '-format', '%[fx:mean]', 'info:'],
                                     capture_output=True, text=True, check=True)
                return float(out.stdout)

            whole = f'{WIDTH}x{HEIGHT - 80}+0+0'

            def no_cursor(where):
                """*Romacs* shows no cursor (`cursor-type' nil): the host
                publishes none and the window's first cell stays dark,
                over shots longer than a blink."""
                published = [json.loads(line) for line in stderr_path.read_text(errors='replace').splitlines()
                             if line.startswith('{') and '"cursor-publication"' in line]
                lit = []
                for i in range(5):
                    out = subprocess.run([tool('magick'), str(shot(f'cursor-{where}-{i}')), '-crop', '8x16+15+10',
                                          '-format', '%[fx:mean]', 'info:'], capture_output=True, text=True, check=True)
                    lit.append(float(out.stdout))
                    time.sleep(.4)
                cursors = published[-1]['cursors'] if published else None
                check(f'{where}: the landing shows no cursor', cursors == [] and max(lit) < .1,
                      {'cursors': cursors, 'first cell': lit})

            no_cursor('at start')

            # quick: one wtype run types the whole sequence, so the clock
            # no longer counts the pauses between separate runs (five of
            # them were 1.5 s of the 5 s).  wtype joins adjacent text
            # arguments with a space: "b*scratch*" is one.  The wait is
            # bounded by what a hang takes; the latency check judges.
            started = time.monotonic()
            keys('-M', 'ctrl', 'x', '-m', 'ctrl', 'b*scratch*', '-k', 'Return', 'quick', '-k', 'Return')
            scenes.wait(lambda: any(r.startswith('quick') for r in rows()), a.timeout, 'quick in the scene', proc)
            latency = time.monotonic() - started
            check('typing right after the landing reaches the scene', latency < 5, round(latency, 2))
            keys('-M', 'ctrl', 'x', '-m', 'ctrl', 'b*Romacs*', '-k', 'Return')

            scenes.wait(home, a.timeout, 'back on the landing', proc)
            no_cursor('on return')
            before = shot('welcome')
            time.sleep(1)
            check('the welcome stays still', differ(before, shot('later'), whole) == 0)

            def mark():
                return len(stderr_path.read_text(errors='replace'))

            # away
            keys('-M', 'ctrl', 'x', '-m', 'ctrl')
            keys('b')
            keys('*scratch*')
            keys('-k', 'Return')
            since = mark()
            keys('hello')
            scenes.wait(lambda: any(r.startswith('hello') for r in rows(since)), a.timeout, 'hello in the scene', proc)
            check('the scene shows hello in *scratch*', any(r.startswith('hello') for r in rows(since)), rows(since)[:4])
            time.sleep(1.0)
            away = shot('away')
            # *scratch*'s first rows: its message and "hello", not a block of
            # animation cells.
            drawn = ink(away, f'{WIDTH // 2}x100+0+0')
            check('*scratch* text is drawn, no animation over it', drawn > 0.01, drawn)
            time.sleep(1.0)
            check('nothing turns over *scratch*', differ(away, shot('away-later'), whole) < 1000)

            # beside
            keys('-M', 'ctrl', 'x', '-m', 'ctrl')
            keys('b')
            keys('*Romacs*')
            keys('-k', 'Return')
            keys('-M', 'ctrl', 'x', '-m', 'ctrl')
            keys('3')
            keys('-M', 'ctrl', 'x', '-m', 'ctrl')
            keys('o')
            keys('-M', 'ctrl', 'x', '-m', 'ctrl')
            keys('b')
            keys('*scratch*')
            keys('-k', 'Return')
            since = mark()
            keys('abc')
            scenes.wait(lambda: any('helloabc' in r for r in rows(since)), a.timeout, 'abc in the scene', proc)
            check('the scene shows the typed text beside the landing', any('helloabc' in r for r in rows(since)), rows(since)[:6])
            time.sleep(1.0)
            check('the landing is still visible beside the editor', home())
            beside = shot('beside')
            drawn = ink(beside, f'{WIDTH // 2 - 40}x100+{WIDTH // 2 + 20}+0')
            check('*scratch* beside the landing is drawn', drawn > 0.01, drawn)

    except Exception as e:  # noqa: BLE001
        report['error'] = repr(e)
    log = stderr_path.read_text(errors='replace') if stderr_path.exists() else None
    stale = log.count('rejecting incoherent presented pointer hit') if log is not None else -1
    check('no pointer hit is rejected as incoherent', stale == 0, stale)
    stale = log.count('StalePresentation') if log is not None else -1
    check('no presentation is stale', stale == 0, stale)
    report['status'] = 'PASS' if not report['failures'] and 'error' not in report else 'FAIL'
    (a.output / 'report.json').write_text(json.dumps(report, indent=1))
    print(report['status'], json.dumps({k: report[k] for k in ('failures',)} | {'error': report.get('error')}))
    return 0 if report['status'] == 'PASS' else 1


if __name__ == '__main__':
    raise SystemExit(main())
