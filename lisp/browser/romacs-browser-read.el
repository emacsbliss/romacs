;;; romacs-browser-read.el --- A page read and driven as data  -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; What reads a page and acts on it for a program rather than the user's
;; keys (the agents' browser tools, lisp/agents/tools/romacs-agent-browser.el),
;; in an isolated world of its own: the page's scripts and CSP cannot see
;; or stop it, and the user's hints (romacs-browser-hint.el) keep theirs.
;;
;; - Elements: the document's interactive elements that show, each a
;;   line `REF ROLE NAME' with ` (CONTEXT)' when others share its role
;;   and name: the label of a box between it and its card, else the
;;   card's first heading, a row's own text, its first link or its
;;   text that shows; its card is the
;;   largest box below the main part it shares with none of them, or
;;   the row or list item around that; ` -> HREF', ` [x]',
;;   ` = VALUE' and ` {OPTION|...}' as it has them; a password's value
;;   never.  An open dialog's elements come first, then the main part's.
;;   A ref is the element's for as long as the world lives, and never
;;   another's while its page lives: a new document's refs go on from the
;;   last one's.  A link, or a button in a dialog or with a context, drawn
;;   again on the same page is found again when it is the only one of its
;;   role, name, link, context and dialog.  Nameless elements, a link to
;;   where an earlier one goes (but one to this page, an action's), and
;;   footnote marks are left out.
;; - Text: the text the document shows, its main part's when it marks
;;   one, its headings marked `#' as in Markdown, and its outline: each
;;   heading with its offset in it; a read-only text area's text (a code
;;   view's) follows it.
;; - Find: where all the words occur near each other in that text, else
;;   where the most of them do, each
;;   with the text around it and its section, and the elements whose
;;   name (with its context, when the name has one of them), else whose
;;   name and link, has them all.
;; - Acts: a click says whether it starts loading another document, opens
;;   a page, or has the page's own script go to another URL; a fill sets
;;   a field as typing or choosing would and gives its line after.
;; - Quiet: how long since the document last changed (its nodes, text,
;;   or an element's state: open, hidden, class...), for an answer that
;;   waits until a page's own scripts are done with it; and the dialog
;;   open, by its name.
;;
;; The world (`romacs-browser-world-call') lives as long as the page's
;; document; a call after makes a new one.

;;; Code:

(require 'cl-lib)
(require 'romacs-browser)

(defconst romacs-browser--read-script
  "(() => {
  if (window.__romacsRead) return window.__romacsRead.token;
  const ROLES = ['button', 'link', 'checkbox', 'radio', 'switch', 'tab', 'menuitem', 'menuitemcheckbox', 'menuitemradio',
                 'option', 'treeitem', 'combobox', 'textbox', 'searchbox', 'slider', 'spinbutton'];
  const SELECTOR = 'a[href], area[href], button, input:not([type=hidden]), textarea, select, summary, ' +
    '[contenteditable=\"\"], [contenteditable=true], [contenteditable=plaintext-only], ' +
    '[onclick], [aria-haspopup], [aria-expanded], [tabindex]:not([tabindex=\"-1\"]), ' +
    ROLES.map((r) => `[role=${r}]`).join(', ');
  const TEXT_ROLES = new Set(ROLES);
  const SETTABLE = /^(date|datetime-local|month|week|time|number|range|color)$/;
  const squash = (s) => (s || '').replace(/\\s+/g, ' ').trim();
  const cut = (s, i) => s.codePointAt(i - 1) > 0xffff ? i + 1 : i;
  const clip = (s, n) => s.length > n ? s.slice(0, cut(s, n - 1)) + '\\u2026' : s;
  const firstLine = (s) => squash((s || '').trim().split('\\n')[0]);
  const drawn = (el, opacity) => el.checkVisibility ? el.checkVisibility({checkOpacity: opacity, checkVisibilityCSS: true})
                                                   : el.getClientRects().length > 0;
  const shown = (el) => drawn(el, true) || (!!el.closest('dialog[open]') && drawn(el, false));
  const buttonLike = (el) => el.tagName === 'INPUT' && /^(button|submit|reset|image)$/.test(el.type);
  const fileInput = (el) => el.tagName === 'INPUT' && el.type === 'file';
  const field = (el) => /^(INPUT|TEXTAREA|SELECT)$/.test(el.tagName) && !buttonLike(el);
  const textField = (el) => el.tagName === 'INPUT' ?
    !buttonLike(el) && !SETTABLE.test(el.type) && !/^(checkbox|radio|file)$/.test(el.type) :
    el.tagName === 'TEXTAREA' || (el.tagName !== 'SELECT' && el.isContentEditable);
  const role = (el) => {
    const r = el.getAttribute('role');
    if (r && TEXT_ROLES.has(r)) return r;
    switch (el.tagName) {
      case 'A': case 'AREA': return 'link';
      case 'INPUT': return el.type;
      case 'TEXTAREA': return 'textarea';
      case 'SELECT': return 'select';
      case 'BUTTON': return 'button';
      case 'SUMMARY': return 'summary';
    }
    return el.isContentEditable ? 'textbox' : 'clickable';
  };
  const textOf = (node) => node ? (node.innerText || node.textContent || '') : '';
  const labelText = (label) => {
    const copy = label.cloneNode(true);
    copy.querySelectorAll('input, select, textarea, button').forEach((n) => n.remove());
    return squash(copy.textContent);
  };
  const name = (el) => {
    const by = el.getAttribute('aria-labelledby');
    const labelled = by && squash(by.split(/\\s+/).map((id) => textOf(document.getElementById(id))).join(' '));
    if (labelled) return labelled;
    const aria = squash(el.getAttribute('aria-label'));
    if (aria) return aria;
    if (buttonLike(el) && squash(el.value || el.alt)) return squash(el.value || el.alt);
    const label = el.labels && el.labels.length ? labelText(el.labels[0]) : '';
    if (label) return label;
    if (el.matches('nav a, [role=navigation] a, [role=option], [role=menuitem]')) {
      const text = squash(el.innerText);
      if (text) return text;
    }
    if (/^(A|AREA|BUTTON|SUMMARY)$/.test(el.tagName) || TEXT_ROLES.has(el.getAttribute('role')) ||
        el.matches('[aria-haspopup], [aria-expanded], [onclick]')) {
      const text = firstLine(el.innerText);
      if (text) return text;
    }
    const img = el.querySelector('img[alt]');
    if (img && squash(img.alt)) return squash(img.alt);
    const title = el.querySelector('svg title');
    if (title && squash(title.textContent)) return squash(title.textContent);
    return squash(el.getAttribute('title') || el.getAttribute('placeholder') || el.getAttribute('alt') ||
                  (field(el) ? el.getAttribute('name') : '')) ||
      (buttonLike(el) ? ({submit: 'Submit', image: 'Submit', reset: 'Reset'})[el.type] || '' : '');
  };
  const state = (el) => {
    if (el.tagName === 'SELECT')
      return {value: clip(squash(el.selectedOptions[0] ? el.selectedOptions[0].text : ''), 60),
              options: [...el.options].slice(0, 20).map((o) => clip(squash(o.text), 40))};
    if (el.tagName === 'INPUT' && /^(checkbox|radio)$/.test(el.type)) return {checked: el.checked};
    if (el.tagName === 'INPUT' && el.type === 'password') return {value: el.value ? `(${el.value.length} characters)` : ''};
    if (fileInput(el)) return {value: el.files.length + ' selected'};
    if (field(el)) return {value: clip(squash(el.value), 100)};
    if (el.isContentEditable) return {value: clip(squash(el.innerText), 100)};
    const checked = el.getAttribute('aria-checked');
    return checked ? {checked: checked === 'true'} : {};
  };
  const disabled = (el) => !!el.disabled || el.getAttribute('aria-disabled') === 'true';
  const footnote = (el, text) => /^(\\[[^\\]]{1,6}\\]|\\^|\\u2191|[a-z])$/i.test(text) && (el.getAttribute('href') || '').startsWith('#');
  const ids = new WeakMap(), elements = new Map(), keys = new Map();
  let nextId = 0;
  const keyOf = (item) => JSON.stringify([item.role, item.fullName, item.href, item.fullContext || '', item.dialog || '']);
  const page = (url) => String(url).split('#')[0];
  const refOf = (el) => {
    if (!ids.has(el)) { ids.set(el, nextId); elements.set(nextId, new WeakRef(el)); nextId++; }
    return ids.get(el);
  };
  const remember = (ref, item) => {
    if (!('key' in item)) return;
    if (item.key) {
      keys.set(ref, {key: item.key, at: page(location.href), within: item.box && new WeakRef(item.box)});
    }
    else keys.delete(ref);
  };
  const elementOf = (ref) => {
    const el = elements.has(ref) && elements.get(ref).deref();
    if (el && el.isConnected) return el;
    const was = keys.get(ref);
    if (!was || was.at !== page(location.href) || (was.within && was.within.deref() !== dialog())) return null;
    const same = items().filter((item) => item.key === was.key);
    if (same.length !== 1 || (ids.has(same[0].el) && ids.get(same[0].el) !== ref)) return null;
    ids.set(same[0].el, ref);
    elements.set(ref, new WeakRef(same[0].el));
    return same[0].el;
  };
  const hrefOf = (el) => {
    if (typeof el.href === 'string') return el.href;
    const raw = el.href && el.href.baseVal;
    try { return raw ? new URL(raw, document.baseURI).href : ''; } catch (e) { return ''; }
  };
  const items = (plain) => {
    const out = [], hrefs = new Set();
    for (const el of document.querySelectorAll(SELECTOR)) {
      if (!fileInput(el) && !shown(el)) continue;
      const r = role(el), fullName = name(el), n = clip(fullName, 80);
      if (!n && !field(el) && !el.isContentEditable) continue;
      let href = null, here = false;
      const url = r === 'link' ? hrefOf(el) : '';
      if (url && !/^javascript:/i.test(url)) {
        const key = `${url} ${el.getAttribute('target') || ''}`;
        const raw = (el.getAttribute('href') || '').trim();
        if (footnote(el, n)) continue;
        if (!(raw === '' || raw === '#' || url === location.href)) {
          if (hrefs.has(key)) continue;
          hrefs.add(key);
        }
        href = url;
        here = raw === '' || raw === '#' || page(url) === page(location.href);
      }
      out.push({el, role: r, name: n, fullName, href, here, disabled: disabled(el)});
    }
    const top = dialog(), root = main();
    const topName = top && dialogName(top);
    for (const item of out) if (top && top.contains(item.el)) { item.dialog = topName; item.box = top; }
    if (!plain) addContexts(out);
    const counts = new Map();
    for (const item of out) {
      item.key = keyOf(item);
      counts.set(item.key, (counts.get(item.key) || 0) + 1);
    }
    for (const item of out) {
      const recoverable = item.href ? !item.here : item.role === 'button' && (item.context || item.dialog);
      if (!recoverable || counts.get(item.key) !== 1) item.key = null;
    }
    const rank = (item) => item.dialog ? 0 : item.el.closest('[role=listbox], [role=menu]') ? 1 :
      root === document.body || root.contains(item.el) ? 2 : 3;
    return [0, 1, 2, 3].flatMap((r) => out.filter((item) => rank(item) === r));
  };
  const DIALOGS = 'dialog[open], [aria-modal=true], [role=dialog], [role=alertdialog]';
  const dialog = () => {
    const open = [...document.querySelectorAll(DIALOGS)].filter((d) => d.tagName === 'DIALOG' ? d.open && drawn(d, false) : shown(d));
    const outer = open.filter((d) => !open.some((o) => o !== d && o.contains(d)));
    const modal = outer.filter((d) => d.tagName === 'DIALOG' || d.getAttribute('aria-modal') === 'true');
    const pick = modal.length ? modal : outer;
    return pick.length ? pick[pick.length - 1] : null;
  };
  const dialogIds = new WeakMap();
  let nextDialog = 0;
  const dialogId = (d) => {
    if (!dialogIds.has(d)) dialogIds.set(d, nextDialog++);
    return dialogIds.get(d);
  };
  const dialogName = (d) => labelOf(d) || firstSeen(d.querySelectorAll(HEADINGS)) || 'dialog';
  const LINES = 'tr, li, [role=row], [role=listitem]';
  const ROWS = `${LINES}, article`;
  const TOPS = 'main, [role=main], body, html';
  const addContexts = (list) => {
    const alike = new Map();
    for (const item of list) {
      const key = `${item.role} ${item.name}`;
      if (alike.has(key)) alike.get(key).push(item); else alike.set(key, [item]);
    }
    for (const group of alike.values()) {
      if (group.length < 2) continue;
      const cards = cardsOf(group);
      const apart = (labels, rows) => {
        const said = group.map((item, i) => context(item, cards[i], labels, rows));
        return new Set(said.map((s) => clip(s, 60))).size > 1 ? said : null;
      };
      const said = apart(true, true) || apart(false, true) || apart(false, false);
      if (said) group.forEach((item, i) => {
        item.fullContext = said[i];
        item.context = clip(said[i], 60);
      });
    }
  };
  const cardsOf = (group) => {
    const twins = new Map();
    for (const item of group) {
      for (let e = item.el; e; e = e.parentElement) twins.set(e, (twins.get(e) || 0) + 1);
    }
    return group.map((item) => {
      let card = null;
      for (let e = item.el.parentElement; e && twins.get(e) === 1 && !e.matches(TOPS); e = e.parentElement) card = e;
      const row = item.el.parentElement && item.el.parentElement.closest(ROWS);
      return row && (!card || (row !== card && row.contains(card) && onlyControls(card, item))) ? row : card;
    });
  };
  const onlyControls = (box, item) => !firstSeen(box.querySelectorAll(HEADINGS)) && ![...box.querySelectorAll(SELECTOR)]
    .filter((el) => el === item.el || el.tagName !== 'A').map((el) => squash(el.innerText)).filter(Boolean)
    .reduce((text, control) => text.split(control).join(' '), squash(box.innerText)).trim();
  const HEADINGS = 'h1, h2, h3, h4, h5, h6, [role=heading]';
  const seen = (el) => el && shown(el) ? squash(el.innerText) : '';
  const firstSeen = (els) => {
    for (const el of els) { const text = seen(el); if (text) return text; }
    return '';
  };
  const labelOf = (el) => {
    const ids = el.getAttribute('aria-labelledby');
    return squash(el.getAttribute('aria-label') || '') ||
      (ids ? squash(ids.split(/\\s+/).map((id) => textOf(document.getElementById(id))).join(' ')) : '') ||
      (el.tagName === 'FIELDSET' ? seen(el.querySelector(':scope > legend')) : '');
  };
  const context = (item, card, labels, rows) => {
    if (!card) return '';
    for (let e = item.el.parentElement; labels && e; e = e === card ? null : e.parentElement) {
      const label = labelOf(e);
      if (label) return label;
    }
    const own = () => item.name ? squash(seen(card).replace(pattern(item.name, true, 'giu'), ' ')) : seen(card);
    const row = rows && card.matches(LINES);
    return firstSeen(card.querySelectorAll(HEADINGS)) || (row && own()) ||
      firstSeen([...card.querySelectorAll('a[href]')].filter((a) => a !== item.el)) || (row ? '' : own());
  };
  const bytes = (n) => n < 1000 ? `${n} B` : `${(n / 1000).toFixed(1)} kB`;
  const data = (url) => url.length <= 60 ? url
        : `${url.slice(0, Math.min(40, url.indexOf(',') < 0 ? 40 : url.indexOf(',') + 1))}\\u2026(${bytes(url.length)})`;
  const short = (href) => {
    if (/^data:/i.test(href)) return data(href);
    try {
      const u = new URL(href);
      return u.origin !== 'null' && u.origin === location.origin ? u.pathname + u.search + u.hash : href;
    } catch (e) { return href; }
  };
  const line = (item, unmarked) => {
    const s = state(item.el);
    const ref = refOf(item.el);
    remember(ref, item);
    let text = `${ref} ${item.role}`;
    if (item.name) text += ` ${item.name}`;
    if (fileInput(item.el)) {
      if (item.el.accept) text += ' ' + clip(squash(item.el.accept), 80);
      if (item.el.webkitdirectory) text += ' [directory]';
      else if (item.el.multiple) text += ' [multiple]';
      if (!shown(item.el)) text += ' [hidden]';
    }
    if (item.context) text += ` (${item.context})`;
    if (item.href) text += ` -> ${clip(short(item.href), 120)}`;
    if ('checked' in s) text += s.checked ? ' [x]' : ' [ ]';
    if ('value' in s) text += ` = ${s.value}`;
    if (s.options) text += ` {${s.options.join('|')}}`;
    if (item.disabled) text += ' (disabled)';
    if (!unmarked && item.el === document.activeElement) text += ' [focused]';
    return text;
  };
  const lineOf = (el, unmarked) => line({el, role: role(el), name: clip(name(el), 80), disabled: disabled(el)}, unmarked);
  const encoder = new TextEncoder();
  const pack = (out, list, from, budget) => {
    const lines = [];
    let used = 0, at = from;
    for (; at < list.length; at++) {
      const text = line(list[at]), size = encoder.encode(text).length + 1;
      if (lines.length && used + size > budget) break;
      used += size;
      lines.push(text);
    }
    out.elements = lines.join('\\n');
    out.elementCount = list.length;
    out.next_from = at < list.length ? at : null;
  };
  const main = () => {
    const root = document.querySelector('main, [role=main]');
    return root && (root.innerText || '').trim().length > 200 ? root : document.body;
  };
  // Emit each heading at its position in the output, including any pending separator.
  const output = () => {
    const pieces = [], headings = [];
    let length = 0, gap = '';
    const separate = (s) => {
      if (s && (!gap || gap === ' ' || s.length > gap.length)) gap = s;
    };
    const put = (text, level = 0) => {
      if (!text) return;
      if (gap === ' ' && (text === '\\n' || text === '\\t' || pieces.at(-1) === '\\n')) gap = '';
      if (length && gap) { pieces.push(gap); length += gap.length; }
      if (level) {
        headings.push({text, level, offset: length});
        text = '#'.repeat(level) + ' ' + text;
      }
      pieces.push(text);
      length += text.length;
      gap = '';
    };
    return {separate, put, done: () => ({text: pieces.join(''), headings})};
  };
  // A named control can shadow even its form's DOM properties.
  const getter = (proto, key) => Function.call.bind(Object.getOwnPropertyDescriptor(proto, key).get);
  const parent = getter(Node.prototype, 'parentElement'), children = getter(Node.prototype, 'childNodes');
  const rendered = getter(HTMLElement.prototype, 'innerText');
  const TITLES = 'h1, h2, h3, h4, h5, h6';
  const viewer = (area, first, root) => {
    for (let box = parent(area), hops = 0; box && box !== root && hops < 4; hops++, box = parent(box)) {
      if (!(box instanceof HTMLElement)) continue;
      const shown = rendered(box);
      if (shown.includes(first))
        return !Element.prototype.querySelector.call(box, TITLES) && shown.length <= 2 * area.value.length + 400 ? box : null;
    }
  };
  const sources = (root) => {
    const all = (selector) => Element.prototype.querySelectorAll.call(root, selector);
    const titles = new Set(all(TITLES)), views = new Map(), tail = [];
    for (const area of all('textarea[readonly], textarea[aria-readonly=true]')) {
      const value = area.value;
      if (!value.trim()) continue;
      const first = value.split('\\n').map((l) => l.trim()).find((l) => l.length > 8);
      const box = first && viewer(area, first, root);
      if (box) {
        if (!views.has(box)) views.set(box, []);
        views.get(box).push(value);
      } else tail.push([first || value.trim(), value]);
    }
    const branches = new Set();
    for (const el of [...titles, ...views.keys()])
      for (let p = parent(el); p && !branches.has(p); p = parent(p)) branches.add(p);
    return {titles, views, branches, tail};
  };
  // Only text directly on a path to a heading or code viewer lacks its own innerText.
  const direct = (node, out, range) => {
    const css = getComputedStyle(node.parentElement);
    if (css.visibility !== 'visible') return;
    let text = node.data;
    const collapse = !/pre|break-spaces/.test(css.whiteSpace);
    if (collapse) {
      text = text.replace(/[ \\t\\n\\r]+/g, ' ');
      if (text.startsWith(' ')) out.separate(' ');
      text = text.replace(/^ | $/g, '');
    }
    // A soft wrap can leave a separator without a box. Words need a rendered range.
    if (!text) return;
    range.selectNodeContents(node);
    if (!range.getClientRects().length) return;
    if (css.textTransform === 'uppercase' || css.textTransform === 'lowercase') {
      const lang = node.parentElement.closest('[lang]')?.lang?.match(/^[a-z]{2,3}(?=-|$)/i)?.[0] || 'und';
      text = css.textTransform === 'uppercase' ? text.toLocaleUpperCase(lang) : text.toLocaleLowerCase(lang);
    }
    out.put(text);
    if (collapse && /[ \\t\\n\\r]$/.test(node.data)) out.separate(' ');
  };
  const boundary = (el, display) => {
    if (/^(text|foreignObject|SELECT)$/.test(el.tagName)) return '\\n';
    if (display === 'contents' || display.startsWith('inline') || display === 'table-cell') return '';
    return el.tagName === 'P' && display === 'block' ? '\\n\\n' : '\\n';
  };
  const reading = () => {
    const root = main(), out = output();
    if (!root) return out.done();
    const {titles, views, branches, tail} = sources(root);
    const stack = [root], range = document.createRange();
    while (stack.length) {
      const el = stack.pop();
      if (typeof el === 'string') { out.separate(el); continue; }
      if (el instanceof Text) { direct(el, out, range); continue; }
      if (!(el instanceof Element)) continue;
      const style = getComputedStyle(el), display = style.display;
      if (display !== 'contents' && !Element.prototype.checkVisibility.call(el)) continue;
      if ((branches.has(el) || views.has(el)) && style.contentVisibility === 'hidden') continue;
      if (display === 'table-cell' && el.cellIndex > 0) out.put('\\t');
      const title = titles.has(el), gap = title ? '\\n' : boundary(el, display);
      out.separate(gap);
      if (title) out.put(squash(rendered(el)), Number(el.tagName[1]));
      else if (views.has(el)) out.put(views.get(el).join('\\n\\n'));
      else if (branches.has(el) || !(el instanceof HTMLElement)) {
        if (gap) stack.push(gap);
        const nodes = el instanceof HTMLDetailsElement && !el.open ? [el.querySelector(':scope > summary')] : children(el);
        for (let i = nodes.length; i--;) stack.push(nodes[i]);
        continue;
      } else if (el.tagName === 'BR') out.put('\\n');
      else out.put(rendered(el));
      out.separate(gap);
    }
    const doc = out.done();
    for (const [first, value] of tail) if (!doc.text.includes(first)) doc.text += '\\n\\n' + value;
    return doc;
  };
  const pattern = (words, word, flags) => {
    const quoted = words.replace(/[.*+?^${}()|[\\]\\\\]/g, '\\\\$&');
    return new RegExp(word ? `(?<![\\\\p{L}\\\\p{N}_])${quoted}(?![\\\\p{L}\\\\p{N}_])` : quoted, flags);
  };
  const tokens = (words) => {
    const seen = new Set();
    return squash(words).split(' ').filter((w) => w && !seen.has(w.toLowerCase()) && seen.add(w.toLowerCase()));
  };
  const near = 60;
  const sectionOf = (doc, i) => {
    let at = -1;
    while (at + 1 < doc.headings.length && doc.headings[at + 1].offset <= i) at++;
    return at < 0 ? '' : ` [${at} ${clip(doc.headings[at].text, 40)}]`;
  };
  const windows = (text, start, end, re, score) => {
    const found = [];
    for (const m of text.slice(start, end).matchAll(re)) {
      const i = start + m.index, a = Math.max(start, i - near), b = Math.min(end, i + m[0].length + near);
      const n = score(text.slice(a, b));
      if (n) found.push({i, a, b, n});
    }
    return found;
  };
  const best = (found) => {
    const most = found.reduce((n, w) => Math.max(n, w.n), 0), kept = [];
    for (const w of found) if (w.n === most && !(kept.length && w.i < kept[kept.length - 1].b)) kept.push(w);
    return kept;
  };
  const textMatches = (out, o, doc, start, end) => {
    const text = doc.text, each = tokens(o.find).map((w) => pattern(w, o.word, 'iu'));
    const score = (s) => each.filter((re) => re.test(s)).length;
    const full = each.length ? windows(text, start, end, new RegExp(each[0].source, 'giu'), (s) => score(s) === each.length) : [];
    const some = !full.length && each.length > 1;
    const found = some ? best(windows(text, start, end, new RegExp(each.map((re) => re.source).join('|'), 'giu'), score)) : full;
    const shown = found.filter((w) => w.i >= o.offset);
    out.matches = shown.slice(0, o.matchLimit)
      .map(({i, a, b}) => `@${i}${sectionOf(doc, i)} ${a > start ? '\\u2026' : ''}${squash(text.slice(a, b))}${b < end ? '\\u2026' : ''}`)
      .join('\\n');
    out.matchCount = found.length;
    out.next = shown.length > o.matchLimit ? shown[o.matchLimit].i : null;
    if (some && found.length && found[0].n < each.length) out.matchBy = [found[0].n, each.length];
  };
  const elementMatches = (out, o, list) => {
    const each = tokens(o.find).map((w) => pattern(w, o.word, 'iu')), pool = each.length ? list : [];
    const has = (s) => each.every((re) => re.test(s)), some = (s) => each.some((re) => re.test(s));
    const named = pool.filter((item) => fileInput(item.el) ? has(`${item.name} file ${item.el.accept}`) :
                                        item.context ? (!item.name || some(item.name)) && has(`${item.name} ${item.context}`)
                                                      : has(item.name));
    pack(out, named.length ? named : pool.filter((item) => item.href && has(`${item.name} ${item.href}`)).slice(0, o.hrefLimit),
         o.from, o.budget);
  };
  const section = (doc, which) => {
    const hs = doc.headings, key = String(which).toLowerCase();
    const i = /^[0-9]+$/.test(key) ? Number(key) : hs.findIndex((h) => h.text.toLowerCase() === key);
    const at = i >= 0 && i < hs.length ? i : hs.findIndex((h) => h.text.toLowerCase().includes(key));
    if (at < 0) return null;
    const after = hs.slice(at + 1).find((h) => h.level <= hs[at].level);
    return {start: hs[at].offset, end: after ? after.offset : doc.text.length,
            heading: `${'#'.repeat(hs[at].level)} ${hs[at].text}`};
  };
  const likeliest = (doc, which) => {
    const each = tokens(String(which)).map((w) => pattern(w, false, 'giu'));
    if (!each.length) return null;
    const hs = doc.headings, edges = [0, ...hs.map((h) => h.offset), doc.text.length];
    let best = null, most = 0;
    for (let k = 0; k + 1 < edges.length; k++) {
      const chunk = doc.text.slice(edges[k], edges[k + 1]);
      const score = Math.min(...each.map((re) => (chunk.match(re) || []).length));
      if (score > most) { most = score; best = k; }
    }
    if (best === null) return null;
    const h = hs[best - 1];
    return {start: edges[best], end: edges[best + 1], heading: h ? `${'#'.repeat(h.level)} ${h.text}` : '(top)', likeliest: true};
  };
  const outline = (doc, budget) => {
    const lines = [];
    let used = 0;
    for (const [i, h] of doc.headings.entries()) {
      const text = `${i} @${h.offset} ${'#'.repeat(h.level)} ${h.text}`, size = encoder.encode(text).length + 1;
      if (budget && used + size > budget) { lines.push(`(${doc.headings.length - i} more)`); break; }
      used += size;
      lines.push(text);
    }
    return lines.join('\\n');
  };
  const SHOWING = ['open', 'hidden', 'aria-hidden', 'aria-busy'];
  const STATES = [...SHOWING, 'class', 'disabled', 'value', 'aria-expanded', 'aria-pressed',
                  'aria-checked', 'aria-selected', 'aria-disabled'];
  let mutations = 0, inputs = 0, last = performance.now();
  for (const event of ['input', 'change']) addEventListener(event, () => inputs++, true);
  const loaded = performance.getEntriesByType('navigation')[0];
  if (loaded && loaded.loadEventEnd > 0) last = loaded.loadEventEnd;
  new MutationObserver((records) => {
    const real = records.filter((r) => r.type !== 'attributes' || r.target.getAttribute(r.attributeName) !== r.oldValue);
    mutations += real.length;
    if (real.some((r) => r.type !== 'attributes' || SHOWING.includes(r.attributeName))) last = performance.now();
  }).observe(document, {childList: true, subtree: true, characterData: true, attributeFilter: STATES, attributeOldValue: true});
  const token = Math.random().toString(36).slice(2);
  const focused = () => {
    const el = document.activeElement;
    return el && el !== document.body && el !== document.documentElement ? lineOf(el) : null;
  };
  const head = (focus) => {
    const top = dialog();
    const out = {url: location.href, title: document.title, mutations, inputs, quiet: Math.round(performance.now() - last), token};
    if ([...document.querySelectorAll('[aria-busy=true]')].some(shown) ||
        (location.href !== 'about:blank' && document.body && !document.querySelector(SELECTOR) &&
         !document.querySelector('img, video, canvas, svg, iframe') && !document.body.innerText.trim())) out.pending = true;
    if (top) { out.dialog = clip(dialogName(top), 60); out.dialogId = dialogId(top); }
    if (focus) out.focus = focused();
    return out;
  };
  const opensPage = (target) => !!target && !/^_(self|top|parent)$/i.test(target);
  const click = (el) => {
    let navigated = null, submitted = null, clicked = null, downloads = false;
    const before = location.href;
    const hear = (e) => {
      if (e.downloadRequest != null) downloads = true;
      else if (!e.destination.sameDocument) navigated = e;
    };
    const submit = (e) => { submitted = e; };
    const press = (e) => { clicked = e; };
    if (window.navigation) navigation.addEventListener('navigate', hear);
    addEventListener('submit', submit, true);
    addEventListener('click', press, true);
    try {
      if (textField(el)) el.focus();
      el.click();
    } finally {
      if (window.navigation) navigation.removeEventListener('navigate', hear);
      removeEventListener('submit', submit, true);
      removeEventListener('click', press, true);
    }
    const link = el.closest('a[href], area[href]');
    const sent = submitted && !submitted.defaultPrevented;
    const target = sent ? (submitted.submitter && submitted.submitter.getAttribute('formtarget')) ||
                          submitted.target.getAttribute('target')
                        : link && link.getAttribute('target');
    const loads = (!!navigated && !navigated.defaultPrevented) || (!!sent && !opensPage(target));
    const routes = !loads && !!link && !!clicked && clicked.defaultPrevented && page(hrefOf(link)) !== page(before);
    return {loads, opens: opensPage(target) && (sent || (!!clicked && !clicked.defaultPrevented)), routes, downloads};
  };
  const focus = (el, select) => {
    el.focus();
    if (select) {
      if (field(el)) {
        if (document.activeElement !== el) return false;
        el.select();
      } else getSelection().selectAllChildren(el);
    }
    const at = document.activeElement;
    if (at === el || (!select && el.contains(at))) return true;
    return !field(el) && el.isContentEditable && at?.isContentEditable && at.contains(el);
  };
  const noFocus = () => ({error: 'no-focus', focus: focused()});
  const filled = (el) => el.isConnected ? {line: lineOf(el, true)} : {ref: refOf(el)};
  const changed = (el) => {
    el.dispatchEvent(new Event('input', {bubbles: true}));
    el.dispatchEvent(new Event('change', {bubbles: true}));
    return filled(el);
  };
  const setValue = (el, value) => {
    const old = el.value;
    el.value = value;
    if (value === '' || el.value) return changed(el);
    el.value = old;
    const formats = {date: 'a date such as 2026-03-16 (YYYY-MM-DD)', time: 'a time such as 09:30 (HH:MM)',
                     'datetime-local': 'a local date and time such as 2026-03-16T09:30',
                     month: 'a month such as 2026-03', week: 'a week such as 2026-W12', number: 'a number such as 4.5'};
    return {error: 'bad-value', format: formats[el.type]};
  };
  const choose = (el, value) => {
    const options = [...el.options];
    const option = options.find((o) => o.value === value) || options.find((o) => squash(o.text) === value);
    if (!option) return {error: 'no-option', ...state(el)};
    if (option.matches(':disabled')) return {error: 'disabled-option'};
    el.selectedIndex = option.index;
    return changed(el);
  };
  const fill = (el, value) => {
    if (el.matches(':disabled')) return {error: 'disabled'};
    if (el.tagName === 'SELECT') return typeof value === 'boolean' ? {error: 'not-a-checkbox'} : choose(el, String(value));
    if (el.tagName === 'INPUT' && /^(checkbox|radio)$/.test(el.type)) {
      const want = value === true || /^(true|on|yes|1|checked)$/i.test(String(value));
      if (el.checked !== want) el.click();
      return filled(el);
    }
    if (typeof value === 'boolean') return {error: 'not-a-checkbox'};
    if (el.tagName === 'INPUT' && SETTABLE.test(el.type))
      return el.readOnly && !/^(color|range)$/.test(el.type) ? {error: 'read-only'} : setValue(el, value);
    if (!textField(el)) return {error: 'not-a-field'};
    if (!focus(el, true)) return noFocus();
    if (el.matches(':disabled')) return {error: 'disabled'};
    if (el.readOnly) return {error: 'read-only'};
    if (value !== '') return {type: true, ref: refOf(el)};
    if (field(el)) return setValue(el, '');
    el.textContent = '';
    el.dispatchEvent(new Event('input', {bubbles: true}));
    return filled(el);
  };
  window.__romacsRead = {
    token,
    read(o) {
      const out = head();
      const list = o.include !== 'text' ? items(o.include === 'outline' && !o.find) : [];
      const doc = o.include !== 'elements' ? reading() : null;
      const part = doc && o.section != null ? section(doc, o.section) || likeliest(doc, o.section)
            : (doc && {start: 0, end: doc.text.length});
      if (doc && o.section != null) {
        if (!part) return {...out, error: 'no-section', outline: outline(doc, 1500),
                                elementCount: (o.include !== 'text' ? list : items(true)).length};
        out.section = part.heading;
        if (part.likeliest) out.sectionBy = 'words';
      }
      if (o.find) {
        if (doc) textMatches(out, o, doc, part.start, part.end);
        if (o.include !== 'text') elementMatches(out, o, list);
        return out;
      }
      if (o.include === 'elements' || o.include === 'both') pack(out, list, o.from, o.budget);
      if (o.include === 'text' || o.include === 'both') {
        const from = cut(doc.text, Math.max(part.start, o.offset));
        const to = cut(doc.text, Math.min(part.end, from + o.textLimit));
        out.text = doc.text.slice(from, to);
        out.offset = from;
        out.next = to < part.end ? to : null;
      }
      if (o.include === 'outline') { out.outline = outline(doc, o.budget); out.elementCount = list.length; }
      if (doc) out.textLength = doc.text.length;
      return out;
    },
    upload(ref, count) {
      const el = elementOf(ref);
      if (!el) throw Error('File input is gone: take a new browser_snapshot');
      if (!fileInput(el) || el.webkitdirectory || disabled(el) || el.matches(':disabled'))
        throw Error('Upload needs an enabled file input for individual files');
      if (count > 1 && !el.multiple) throw Error('This input accepts only one file');
      return el;
    },
    act(ref, action, value) {
      const el = elementOf(ref);
      if (!el) return {gone: true};
      if (action === 'click') return click(el);
      if (action === 'focus') return focus(el) ? {} : noFocus();
      return fill(el, value);
    },
    state(ref) {
      const el = elementOf(ref);
      return el ? {line: lineOf(el, true)} : {gone: true};
    },
    head,
    call(base, name, ...args) {
      if (nextId < base) nextId = base;
      const value = window.__romacsRead[name](...args);
      return {value, next: nextId};
    }
  };
  return token;
})()"
  "The read world's functions, installed once in it as
`window.__romacsRead': `read', `act', `state' and `head'.  Returns the
world's token, which its callers check it still has.")

(defconst romacs-browser--read-world
  (list "romacs-read" "__romacsRead" romacs-browser--read-script)
  "The read world, as `romacs-browser-world-call' takes it.")

(defvar romacs-browser--read-refs (make-hash-table)
  "Each page's next element ref: a new document's refs go on from its
last one's, so a ref names one element for the life of its page.")

(defun romacs-browser--read-call (page gesture timeout function &rest args)
  "Call the read world FUNCTION in PAGE with ARGS, JSON values, as the
user's own act when GESTURE, in TIMEOUT seconds at most (10 when nil),
and return its value (`romacs-browser-world-call').  Refs it gives go on
from PAGE's last (`romacs-browser--read-refs')."
  (let ((reply (romacs-browser-world-call page romacs-browser--read-world "call"
                                          (append (list (gethash page romacs-browser--read-refs 0) function) args)
                                          timeout gesture)))
    (puthash page (max (gethash page romacs-browser--read-refs 0) (plist-get reply :next)) romacs-browser--read-refs)
    (plist-get reply :value)))

(defun romacs-browser--read-forget (page type _plist)
  "Forget PAGE's refs once its event TYPE says it is closed."
  (when (eq type 'closed) (remhash page romacs-browser--read-refs)))

(add-hook 'romacs-browser-page-functions #'romacs-browser--read-forget)

(defun romacs-browser-read (page options &optional timeout)
  "PAGE's document as OPTIONS, a plist, ask, as a plist, in TIMEOUT
seconds at most (10 when nil): its :url, :title, :mutations and :quiet
\(`romacs-browser-read-head'), and as :include says, \"elements\",
\"text\", \"both\" or \"outline\":
- :elements, lines from the :from-th on while they take :budget bytes,
  :elementCount in all, :next_from the index of the rest or nil;
- :text, :textLimit characters from :offset, :textLength in all, :next
  the offset of the rest or nil;
- :outline, a line `INDEX @OFFSET # HEADING' a heading, while they take
  :budget bytes (0 for all), and :elementCount.
With :section, a heading's index or name, the text is that heading's
section, and :section its heading; else the stretch between two headings
where its words occur most, and :sectionBy \"words\"; else :error
`no-section', with :outline and :elementCount.  With :find, words (whole
words when :word), unless :include is \"elements\": :matches, a line
`@OFFSET [INDEX HEADING] TEXT' each of :matchLimit places from :offset
on where they all occur near each other (where none has them all,
those with the most of them, and :matchBy [MOST ALL]), :matchCount in
all, :next the offset of the rest or nil; unless :include is \"text\":
the :elements whose name has them all (with its context, when the name
has one of them), else the first :hrefLimit whose name and link have
them, paged as above."
  (romacs-browser--read-call page nil timeout "read" (romacs-browser--read-options options)))

(defun romacs-browser--read-options (options)
  "OPTIONS, a plist, as the JSON object `read' takes."
  (let ((object (make-hash-table :test #'equal)))
    (cl-loop for (key value) on options by #'cddr
             do (puthash (substring (symbol-name key) 1) (if (null value) :null value) object))
    object))

(defun romacs-browser-read-upload (page ref files)
  "Select FILES, a vector of local paths, in PAGE's file input REF."
  (let* ((id (romacs-browser-world-call page romacs-browser--read-world "upload"
                                        (list ref (length files)) nil nil t t))
         (object (list :objectId (or id (user-error "No file input at ref %s" ref)))))
    (unwind-protect
        (romacs-browser-call page "DOM.setFileInputFiles" (append object (list :files files)) 10)
      (ignore-errors (romacs-browser-call page "Runtime.releaseObject" object 1)))))

(defun romacs-browser-read-act (page ref action &optional value)
  "Do ACTION to PAGE's element REF as the user's own act, and return what
it did as a plist: `click' gives :loads when another document starts
loading, :opens when a page opens, :routes when the page took over a
link to another URL (as a script that routes in the page does), and
:downloads when it starts a download;
`focus' gives an error if focus stayed elsewhere.  `fill' sets VALUE
as typing or choosing would.  With :type the caller types VALUE now,
then reads the field at :ref.  Otherwise :line gives
the field after filling, if still there.  A refusal gives :error,
with :focus for no-focus or :options for no-option.  A missing element
gives :gone."
  (romacs-browser--read-call page (eq action 'click) nil "act" ref (symbol-name action) (or value :null)))

(defun romacs-browser-read-state (page ref)
  "PAGE's element REF as an elements line, (:line LINE), or (:gone t)."
  (romacs-browser--read-call page nil nil "state" ref))

(defun romacs-browser-read-head (page &optional timeout focus)
  "PAGE's :url and :title as its document says them, the document's
mutation count (:mutations), input and change event count (:inputs),
milliseconds since its last visible change (:quiet) and a :token per
document.  With FOCUS include the focused element's line as :focus
or nil.  TIMEOUT defaults to 10 seconds."
  (if focus
      (romacs-browser--read-call page nil timeout "head" t)
    (romacs-browser--read-call page nil timeout "head")))

(provide 'romacs-browser-read)
;;; romacs-browser-read.el ends here
