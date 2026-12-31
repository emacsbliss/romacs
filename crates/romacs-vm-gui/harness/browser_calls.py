"""Run against the start JSON of a disposable tools/romacs-headless with CEF."""
import json
import sys
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from threading import Thread

sys.path.insert(0, str(Path(__file__).resolve().parents[3] / 'tools/lib'))
from headless import send_wtype, wtype_groups
from headless_mcp import UnixMcpClient


class Page(BaseHTTPRequestHandler):
    def do_GET(self):
        self.send_response(200)
        self.send_header('Content-Type', 'text/html')
        self.end_headers()
        self.wfile.write(b'<title>Local</title><h1>Local page</h1>')

    def log_message(self, *_):
        pass


def start(peer, name, **args):
    peer.next_id += 1
    if name != 'romacs_identity':
        args['instance'] = peer.identity()
    peer._write(dict(jsonrpc='2.0', id=peer.next_id, method='tools/call',
                     params=dict(name=name, arguments=args)))
    return time.monotonic()


def finish(peer, began, error=False):
    peer.sock.settimeout(16)
    reply = json.loads(peer.stream.readline())
    assert reply['id'] == peer.next_id, reply
    result = reply['result']
    assert bool(result.get('isError')) == error, result
    return elapsed(began), result['content'][0]['text']


def elapsed(began):
    return round((time.monotonic() - began) * 1000, 1)


def exercise(meta, url, a, b):
    for peer in (a, b):
        peer.schemas()
        assert peer.identity() == meta['instance']

    def keys(names):
        send_wtype(Path(meta['toolsDir']), Path(meta['runtimeDir']), wtype_groups(names))

    def lisp(code):
        return b.call('romacs_eval', dict(code=code))

    def prompt():
        keys('M-x')
        time.sleep(0.35)
        assert lisp('(minibuffer-depth)') == '1'
        lisp("""(progn (defvar browser-test-key nil) (setq browser-test-key nil)
            (defun browser-test-record ()
              (when (and (minibufferp) (equal (minibuffer-contents-no-properties) "abc"))
                (setq browser-test-key (float-time))))
            (add-hook 'post-command-hook #'browser-test-record))""")

    def leave(typed):
        while (recorded := lisp('browser-test-key')) == 'nil':
            assert time.time() - typed < 12, 'Missing minibuffer input'
            time.sleep(0.03)
        lisp("(remove-hook 'post-command-hook #'browser-test-record)")
        keys('C-g')
        return round(1000 * (float(recorded) - typed), 1)

    p, q = [a.call('browser_open', dict(url=url + path))['page'] for path in ('one', 'two')]
    try:
        for page in (p, q):
            assert 'Local page' in a.call('browser_snapshot', dict(page=page))['text']
        for minibuffer in (False, True):
            if minibuffer:
                prompt()
            held = start(a, 'browser_eval', page=p, expression='new Promise(()=>{})')
            time.sleep(0.35)
            typed = time.time()
            if minibuffer:
                keys('a b c')
            identity = start(b, 'romacs_identity')
            ident_ms, _ = finish(b, identity)
            fast = start(b, 'browser_eval', page=q, expression='6*7')
            eval_ms, answer = finish(b, fast)
            assert json.loads(answer)['value'] == 42
            key_ms = leave(typed) if minibuffer else 0
            held_ms, error = finish(a, held, error=True)
            assert 'Timed out' in error
            print('eval', minibuffer, ident_ms, eval_ms, key_ms, held_ms, flush=True)
            assert max(ident_ms, eval_ms, key_ms) < 2000 and 9500 <= held_ms < 15000

        start(a, 'browser_eval', page=p, expression='new Promise(()=>{})')
        time.sleep(0.3)
        assert lisp('(hash-table-count romacs-mcp--deferred-index)') == '1'
        began = time.monotonic()
        a._write(dict(jsonrpc='2.0', method='notifications/cancelled', params=dict(requestId=a.next_id)))
        _, fence = finish(a, start(a, 'romacs_identity'))
        assert json.loads(fence)['instance'] == meta['instance']
        assert lisp('(hash-table-count romacs-mcp--deferred-index)') == '0'
        print('cancel', elapsed(began), flush=True)
        assert elapsed(began) < 2000

    finally:
        b.call('browser_close', dict(pages=[p, q]))


def main():
    meta = json.loads(Path(sys.argv[1]).read_text())
    runtime = Path(meta['runtimeDir'])
    assert not meta['initErrors'] and runtime.name == 'rh-' + meta['id']
    assert Path(meta['socket']) == runtime / 'romacs/h/server.sock'
    with ThreadingHTTPServer(('127.0.0.1', 0), Page) as server:
        Thread(target=server.serve_forever, daemon=True).start()
        with UnixMcpClient(meta['socket']) as a, UnixMcpClient(meta['socket']) as b:
            exercise(meta, f'http://127.0.0.1:{server.server_port}/', a, b)
        server.shutdown()


if __name__ == '__main__':
    main()
