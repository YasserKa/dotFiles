;;; md-live-preview.el --- Live Markdown preview with scroll sync, math and diagrams -*- lexical-binding: t -*-

;; Version: 0.2
;; Package-Requires: ((emacs "27.1"))

;;; Commentary:

;; M-x md-live-preview-mode in a Markdown buffer opens a browser tab that
;; updates as you type (no saving needed) and follows your cursor.
;;
;; Rendered: GitHub-flavoured Markdown, KaTeX ($..$, $$..$$, ```math),
;; ```mermaid, ```plantuml / ```puml / @startuml..@enduml, code highlighting,
;; local images.
;;
;; No Emacs package dependencies.  The page loads its JavaScript libraries from
;; `md-live-preview-cdn', so the browser needs internet access (or a mirror).
;; PlantUML diagrams are drawn by the local `plantuml' command, which is kept
;; running while a preview is open.

;;; Code:

(require 'json)
(require 'seq)
(require 'subr-x)
(require 'url-util)

(defgroup md-live-preview nil
  "Live Markdown preview in the browser."
  :group 'text)

(defcustom md-live-preview-delay 0.15
  "Seconds to wait after a change before updating the preview."
  :type 'number)

(defcustom md-live-preview-cdn "https://cdn.jsdelivr.net/npm/"
  "Base URL, ending in a slash, from which the page loads npm packages."
  :type 'string)

(defcustom md-live-preview-plantuml-command '("plantuml")
  "Local PlantUML command, as a list.
For a jar use \\='(\"java\" \"-jar\" \"/path/to/plantuml.jar\")."
  :type '(repeat string))

(defcustom md-live-preview-plantuml-server nil
  "PlantUML server base URL, or nil to use the local command.
With \"https://www.plantuml.com/plantuml\" no local install is needed,
but the source of your diagrams is sent to that server."
  :type '(choice (const :tag "Local command" nil) string))

(defcustom md-live-preview-browse-function #'browse-url
  "Function called with the preview URL.
Use `xwidget-webkit-browse-url' to show it inside Emacs, if supported."
  :type 'function)

(defvar md-live-preview-mode)
(defvar md-live-preview--server nil "Listening process.")
(defvar md-live-preview--buffers (make-hash-table :test 'equal)
  "Map of token to buffer.")
(defvar md-live-preview--clients nil "List of (PROCESS . BUFFER).")
(defvar-local md-live-preview--token nil)
(defvar-local md-live-preview--text-timer nil)
(defvar-local md-live-preview--scroll-timer nil)
(defvar-local md-live-preview--last-scroll nil)

(defconst md-live-preview--page "<!DOCTYPE html>
<html><head><meta charset='utf-8'>
<meta name='viewport' content='width=device-width, initial-scale=1'>
<title>Markdown preview</title>
<link rel='icon' href='data:,'>
<link rel='stylesheet' href='@CDN@github-markdown-css@5/github-markdown.css'>
<link rel='stylesheet' href='@CDN@katex@0.16/dist/katex.min.css'>
<link rel='stylesheet' media='(prefers-color-scheme: light)' href='@CDN@@highlightjs/cdn-assets@11/styles/github.min.css'>
<link rel='stylesheet' media='(prefers-color-scheme: dark)' href='@CDN@@highlightjs/cdn-assets@11/styles/github-dark.min.css'>
<style>
:root { color-scheme: light dark }
body { margin: 0; background: #fff }
#md { box-sizing: border-box; max-width: 900px; margin: 0 auto; padding: 32px 24px 60vh }
#md .diagram { margin: 0 0 16px; text-align: center; overflow-x: auto }
#md .diagram img { background: #fff }
.err { color: #c33; white-space: pre-wrap; text-align: left; font: 12px monospace }
@media (prefers-color-scheme: dark) { body { background: #0d1117 } }
</style></head>
<body><article id='md' class='markdown-body'>Loading...</article>
<script src='@CDN@markdown-it@14/dist/markdown-it.min.js'></script>
<script src='@CDN@katex@0.16/dist/katex.min.js'></script>
<script src='@CDN@markdown-it-texmath@1/texmath.js'></script>
<script src='@CDN@dompurify@3/dist/purify.min.js'></script>
<script src='@CDN@@highlightjs/cdn-assets@11/highlight.min.js'></script>
<script src='@CDN@mermaid@11/dist/mermaid.min.js'></script>
<script>
const PUML_SERVER = @PUML@;
const root = document.getElementById('md');
const dark = matchMedia('(prefers-color-scheme: dark)').matches;
mermaid.initialize({ startOnLoad: false, theme: dark ? 'dark' : 'default',
                     securityLevel: 'strict', suppressErrorRendering: true });

const md = markdownit({ html: true, linkify: true,
  highlight: (s, lang) => lang && hljs.getLanguage(lang)
    ? hljs.highlight(s, { language: lang, ignoreIllegals: true }).value : '' });
md.use(texmath, { engine: katex, delimiters: 'dollars', katexOptions: { throwOnError: false } });

// Bare @startuml ... @enduml blocks.
md.block.ruler.before('fence', 'startuml', (st, start, end, silent) => {
  const line = n => st.src.slice(st.bMarks[n] + st.tShift[n], st.eMarks[n]).trim();
  if (!line(start).startsWith('@startuml')) return false;
  let n = start + 1;
  while (n < end && !line(n).startsWith('@enduml')) n++;
  if (n >= end) return false;
  if (silent) return true;
  const t = st.push('fence', 'code', 0);
  t.info = 'plantuml'; t.map = [start, n + 1];
  t.content = st.getLines(start, n + 1, 0, true);
  st.line = n + 1;
  return true;
}, { alt: ['paragraph'] });

// Remember source lines, so that scrolling can be matched up.
md.core.ruler.push('lines', st => {
  for (const t of st.tokens)
    if (t.map && t.nesting >= 0 && t.type !== 'inline') {
      t.attrSet('data-line', String(t.map[0]));
      t.attrSet('data-end', String(t.map[1]));
    }
});
const esc = md.utils.escapeHtml;
const at = t => t.map ? ` data-line='${t.map[0]}' data-end='${t.map[1]}'` : '';
for (const r of ['math_block', 'math_block_eqno']) {
  const old = md.renderer.rules[r];
  if (old) md.renderer.rules[r] = (ts, i, ...a) => `<div${at(ts[i])}>${old(ts, i, ...a)}</div>`;
}
const fence = md.renderer.rules.fence;
md.renderer.rules.fence = (ts, i, ...a) => {
  const t = ts[i], lang = t.info.trim().split(/[ {]/)[0].toLowerCase();
  if (lang === 'math')
    return `<div${at(t)}>${katex.renderToString(t.content, { displayMode: true, throwOnError: false })}</div>`;
  const kind = { mermaid: 'mermaid', plantuml: 'puml', puml: 'puml', uml: 'puml' }[lang];
  if (kind) return `<div class='diagram' data-kind='${kind}'${at(t)}>${esc(t.content)}</div>`;
  return `<div${at(t)}>${fence(ts, i, ...a)}</div>`;
};

function pumlUrl(src) {
  if (!src.trim().startsWith('@start')) src = '@startuml\\n' + src + '\\n@enduml';
  const bytes = [...new TextEncoder().encode(src)];
  if (PUML_SERVER)
    return PUML_SERVER + '/svg/~h' + bytes.map(b => b.toString(16).padStart(2, '0')).join('');
  return 'puml?src=' + btoa(bytes.map(b => String.fromCharCode(b)).join(''))
    .replaceAll('+', '-').replaceAll('/', '_').replaceAll('=', '');
}

// Finished drawings are cached.  While a changed diagram is being drawn, the
// previous drawing stays in its place, so typing does not make it flicker.
const cache = new Map();
let serial = 0;
async function draw(kind, src) {
  if (kind === 'mermaid') {
    const t = document.createElement('template');
    t.innerHTML = (await mermaid.render('mmd' + serial++, src)).svg;
    return t.content.firstElementChild;
  }
  const im = new Image(), url = pumlUrl(src);
  if (PUML_SERVER) im.src = url;
  else {
    const r = await fetch(url);
    if (!r.ok) throw new Error('PlantUML failed: ' + await r.text());
    im.src = URL.createObjectURL(await r.blob());
  }
  await im.decode().catch(() => { throw new Error('PlantUML: could not load the drawing'); });
  return im;
}
async function diagram(el, old) {
  const kind = el.dataset.kind, src = el.textContent, key = el._key = kind + ':' + src;
  el.replaceChildren(...(old ? old.childNodes : []));
  if (old && old._key === key && old._done) { el._done = true; return; }
  let out;
  try {
    if (!cache.has(key)) cache.set(key, draw(kind, src));
    out = (await cache.get(key)).cloneNode(true);
    if (out.decode) await out.decode().catch(() => {});
  } catch (e) {
    cache.delete(key);
    out = document.createElement('div');
    out.className = 'err'; out.textContent = e.message || String(e);
  }
  if (!el.isConnected) return;
  if (out.className === 'err') { el.querySelectorAll('.err').forEach(x => x.remove()); el.append(out); }
  else { el.replaceChildren(out); el._done = true; }
  sync(false);
}

// Replace only the blocks that changed; the rest of the page is left alone.
function patch(html) {
  const t = document.createElement('template');
  t.innerHTML = html;
  const olds = [...root.childNodes], news = [...t.content.childNodes];
  for (const n of news)
    n._sig = (n.outerHTML || n.textContent).replace(/ data-(line|end)=.[0-9]+./g, '');
  const keep = (o, n) => {
    const lines = e => e.querySelectorAll ? [e, ...e.querySelectorAll('[data-line]')] : [];
    const from = lines(n);
    lines(o).forEach((e, i) => {
      if (from[i] && from[i].dataset.line) {
        e.dataset.line = from[i].dataset.line; e.dataset.end = from[i].dataset.end;
      }
    });
  };
  let i = 0, j = olds.length, k = news.length;
  while (i < j && i < k && olds[i]._sig === news[i]._sig) { keep(olds[i], news[i]); i++; }
  while (j > i && k > i && olds[j - 1]._sig === news[k - 1]._sig) keep(olds[--j], news[--k]);
  const find = (ns, q) => ns.flatMap(n => !n.querySelectorAll ? [] :
    [...(n.matches(q) ? [n] : []), ...n.querySelectorAll(q)]);
  const gone = olds.slice(i, j), added = news.slice(i, k);
  const oldDiagrams = find(gone, '.diagram');
  const anchor = olds[j] || null;
  added.forEach(n => root.insertBefore(n, anchor));
  find(added, 'img').forEach(im => {
    const s = im.getAttribute('src') || '';
    if (!/^([a-z][a-z0-9+.-]*:|[/][/])/i.test(s)) {
      let p = s; try { p = decodeURIComponent(s); } catch (e) {}
      im.src = 'file?path=' + encodeURIComponent(p);
    }
    im.addEventListener('load', () => sync(false));
  });
  const fresh = find(added, '.diagram');
  // Pair each new diagram with the same one from before, else by position.
  const match = fresh.map(el => {
    const key = el.dataset.kind + ':' + el.textContent;
    const n = oldDiagrams.findIndex(o => o && o._key === key);
    if (n < 0) return null;
    const o = oldDiagrams[n]; oldDiagrams[n] = null; return o;
  });
  fresh.forEach((el, n) => diagram(el, match[n] || oldDiagrams[n]));
  gone.forEach(n => n.remove());
}

function render(text) {
  // Blank out YAML front matter, but keep the line count.
  const ls = text.split('\\n');
  if (ls[0].trim() === '---') {
    const end = ls.findIndex((l, i) => i > 0 && /^(---|[.]{3})[ ]*$/.test(l));
    if (end > 0) text = ls.map((l, i) => i <= end ? '' : l).join('\\n');
  }
  patch(DOMPurify.sanitize(md.render(text)));
  sync(false);
}

let pos = null;
function sync(smooth) {
  if (!pos) return;
  const top = el => el.getBoundingClientRect().top + scrollY;
  let a = [0, 0], b = null;
  for (const el of root.querySelectorAll('[data-line]')) {
    const s = +el.dataset.line, e = +el.dataset.end, r = el.getBoundingClientRect();
    if (!r.height) continue;
    if (s <= pos.line) {
      if (s >= a[0]) a = [s, r.top + scrollY];
      if (e > pos.line) { if (!b || e <= b[0]) b = [e, r.bottom + scrollY]; }
      else if (e >= a[0]) a = [e, r.bottom + scrollY];
    } else if (!b || s < b[0]) b = [s, r.top + scrollY];
  }
  if (!b) b = [Math.max(pos.total, a[0] + 1), Math.max(a[1], root.getBoundingClientRect().bottom + scrollY - innerHeight * 0.6)];
  const f = b[0] > a[0] ? Math.min(1, (pos.line - a[0]) / (b[0] - a[0])) : 0;
  const y = pos.line === 0 ? 0 : a[1] + f * (b[1] - a[1]) - pos.frac * innerHeight;
  scrollTo({ top: Math.max(0, y), behavior: smooth ? 'smooth' : 'instant' });
}

const es = new EventSource('events');
es.addEventListener('text', e => {
  const d = JSON.parse(e.data);
  document.title = d.name;
  render(d.text);
});
es.addEventListener('scroll', e => { pos = JSON.parse(e.data); sync(true); });
es.addEventListener('bye', () => { es.close(); document.title = '(stopped) ' + document.title; });
</script></body></html>
" "Preview page.  @CDN@ and @PUML@ are filled in when it is served.")

;;;; HTTP server

(defun md-live-preview--respond (proc status type body)
  "Send BODY of mime TYPE with STATUS to PROC and close it."
  (let ((body (if (multibyte-string-p body) (encode-coding-string body 'utf-8) body)))
    (ignore-errors
      (process-send-string
       proc (concat (format "HTTP/1.1 %s\r\nContent-Type: %s\r\nContent-Length: %d\r\n"
                            status type (length body))
                    "X-Content-Type-Options: nosniff\r\nReferrer-Policy: no-referrer\r\n"
                    "Cache-Control: no-store\r\nConnection: close\r\n\r\n"
                    body))
      (process-send-eof proc)))
  (delete-process proc))

(defun md-live-preview--filter (proc chunk)
  "Collect CHUNK from PROC and answer once the request is complete."
  (let ((req (concat (process-get proc 'request) chunk)))
    (process-put proc 'request req)
    (when (string-match-p "\r\n\r\n" req)
      (process-put proc 'request nil)
      (condition-case err
          (md-live-preview--handle proc req)
        (error (md-live-preview--respond proc "500 Error" "text/plain"
                                         (error-message-string err)))))))

(defun md-live-preview--handle (proc req)
  "Answer the HTTP request REQ on PROC."
  (let* ((ok (string-match "\\`GET /\\([0-9a-f]+\\)/\\([a-z]*\\)\\(?:\\?[a-z]+=\\([^ ]*\\)\\)? " req))
         (buf (and ok (gethash (match-string 1 req) md-live-preview--buffers)))
         (what (and ok (match-string 2 req)))
         (arg (and ok (match-string 3 req))))
    (cond
     ((not (buffer-live-p buf))
      (md-live-preview--respond proc "404 Not Found" "text/plain" "Not found"))
     ((equal what "")
      (md-live-preview--respond
       proc "200 OK" "text/html; charset=utf-8"
       (replace-regexp-in-string
        "@PUML@" (json-encode md-live-preview-plantuml-server)
        (replace-regexp-in-string "@CDN@" md-live-preview-cdn md-live-preview--page t t)
        t t)))
     ((equal what "events")
      (process-send-string proc (concat "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n"
                                        "Cache-Control: no-store\r\n\r\n"))
      (push (cons proc buf) md-live-preview--clients)
      (with-current-buffer buf
        (setq md-live-preview--last-scroll nil)
        (md-live-preview--send-text)
        (md-live-preview--send-scroll)))
     ((and (equal what "file") arg)
      (md-live-preview--send-file proc buf (decode-coding-string (url-unhex-string arg) 'utf-8)))
     ((and (equal what "puml") arg)
      (md-live-preview--plantuml proc buf (base64-decode-string arg t)))
     (t (md-live-preview--respond proc "404 Not Found" "text/plain" "Not found")))))

(defun md-live-preview--send-file (proc buf path)
  "Send the image at PATH, relative to the directory of BUF, to PROC."
  (let* ((file (expand-file-name path (buffer-local-value 'default-directory buf)))
         (type (cdr (assoc (downcase (or (file-name-extension file) ""))
                           '(("png" . "image/png") ("jpg" . "image/jpeg")
                             ("jpeg" . "image/jpeg") ("gif" . "image/gif")
                             ("svg" . "image/svg+xml") ("webp" . "image/webp")
                             ("avif" . "image/avif") ("bmp" . "image/bmp"))))))
    (if (and type (file-regular-p file))
        (md-live-preview--respond
         proc "200 OK" type
         (with-temp-buffer
           (set-buffer-multibyte nil)
           (insert-file-contents-literally file)
           (buffer-string)))
      (md-live-preview--respond proc "404 Not Found" "text/plain" "Not found"))))

(defvar md-live-preview--plantuml-processes (make-hash-table :test 'equal)
  "Map of directory to the PlantUML process running there.")

(defconst md-live-preview--delimiter "@@md-live-preview-end@@")

(defun md-live-preview--plantuml-process (dir)
  "Return a running PlantUML process for DIR.
It is kept running, because starting Java takes much longer than drawing."
  (let ((p (gethash dir md-live-preview--plantuml-processes)))
    (if (process-live-p p)
        p
      (let* ((default-directory dir)
             ;; Headless, so that Java does not take the focus on macOS.
             (process-environment
              (cons (concat "JAVA_TOOL_OPTIONS=-Djava.awt.headless=true "
                            (getenv "JAVA_TOOL_OPTIONS"))
                    process-environment))
             (errors (get-buffer-create "*md-live-plantuml*")))
        (setq p (make-process
                 :name "md-live-plantuml" :noquery t :connection-type 'pipe
                 :coding 'binary
                 :command (append md-live-preview-plantuml-command
                                  (list "-tsvg" "-pipe" "-charset" "UTF-8"
                                        "-pipedelimitor" md-live-preview--delimiter))
                 :stderr errors
                 :filter #'md-live-preview--plantuml-filter
                 :sentinel #'md-live-preview--plantuml-sentinel))
        (when-let* ((e (get-buffer-process errors)))
          (set-process-query-on-exit-flag e nil))
        (puthash dir p md-live-preview--plantuml-processes)))))

(defun md-live-preview--plantuml-filter (p chunk)
  "Collect CHUNK from P, and answer the oldest request for each finished drawing."
  (let ((out (concat (process-get p 'out) chunk)) end)
    (while (setq end (string-match (regexp-quote md-live-preview--delimiter) out))
      (let ((svg (substring out 0 end))
            (client (car (process-get p 'queue))))
        (process-put p 'queue (cdr (process-get p 'queue)))
        (setq out (substring out (+ end (length md-live-preview--delimiter))))
        (when client
          (if (string-match-p "<svg" svg)
              (md-live-preview--respond client "200 OK" "image/svg+xml" (string-trim svg))
            (md-live-preview--respond client "500 Error" "text/plain" "no drawing returned")))))
    (process-put p 'out out)))

(defun md-live-preview--plantuml-sentinel (p _event)
  "Fail the requests that P leaves unanswered when it exits."
  (unless (process-live-p p)
    (let ((queue (process-get p 'queue)))
      (process-put p 'queue nil)
      (dolist (client queue)
        (md-live-preview--respond client "500 Error" "text/plain"
                                  "it stopped, see the buffer *md-live-plantuml*")))))

(defun md-live-preview--plantuml (proc buf source)
  "Draw the PlantUML SOURCE (UTF-8 bytes) found in BUF and send the SVG to PROC."
  (let* ((p (md-live-preview--plantuml-process
             (buffer-local-value 'default-directory buf)))
         (lines (split-string source "\r?\n"))
         (start (or (seq-find (lambda (l) (string-match-p "\\`[ \t]*@start[a-z]" l)) lines)
                    "@startuml"))
         (kind (and (string-match "@start\\([a-z]+\\)" start) (match-string 1 start))))
    (process-put p 'queue (append (process-get p 'queue) (list proc)))
    ;; Exactly one start and end line, so that each request gives one drawing.
    (process-send-string
     p (concat start "\n"
               (mapconcat #'identity
                          (seq-remove (lambda (l) (string-match-p "\\`[ \t]*@\\(?:start\\|end\\)[a-z]" l))
                                      lines)
                          "\n")
               "\n@end" kind "\n"))
    (run-with-timer 20 nil (lambda ()
                             (when (memq proc (process-get p 'queue))
                               (delete-process p))))))

(defun md-live-preview--sentinel (proc _event)
  "Forget PROC when it is closed."
  (unless (process-live-p proc)
    (setq md-live-preview--clients (assq-delete-all proc md-live-preview--clients))))

(defun md-live-preview--ensure-server ()
  "Start the server, on this computer only and on a free port."
  (unless (process-live-p md-live-preview--server)
    (setq md-live-preview--server
          (make-network-process
           :name "md-live-preview" :server t :host "127.0.0.1" :family 'ipv4
           :service t :coding 'binary :noquery t
           :filter #'md-live-preview--filter
           :sentinel #'md-live-preview--sentinel))))

;;;; Sending updates

(defun md-live-preview--emit (event data)
  "Send EVENT with DATA to the pages showing the current buffer."
  (let ((msg (encode-coding-string
              (format "event: %s\ndata: %s\n\n" event (json-encode data)) 'utf-8)))
    (dolist (c md-live-preview--clients)
      (when (and (eq (cdr c) (current-buffer)) (process-live-p (car c)))
        (ignore-errors (process-send-string (car c) msg))))))

(defun md-live-preview--send-text ()
  "Send the text of the current buffer."
  (md-live-preview--emit
   "text" `((name . ,(buffer-name))
            (text . ,(save-restriction
                       (widen)
                       (buffer-substring-no-properties (point-min) (point-max)))))))

(defun md-live-preview--send-scroll ()
  "Send the cursor line, and how far down the window it is."
  (when-let* ((win (get-buffer-window (current-buffer) t)))
    (let* ((pt (window-point win))
           (rows (max 0 (1- (count-screen-lines (min pt (window-start win)) pt t win))))
           (data `((line . ,(1- (line-number-at-pos pt t)))
                   (total . ,(line-number-at-pos (point-max) t))
                   (frac . ,(min 1.0 (/ (float rows) (max 1 (window-body-height win))))))))
      (unless (equal data md-live-preview--last-scroll)
        (setq md-live-preview--last-scroll data)
        (md-live-preview--emit "scroll" data)))))

(defun md-live-preview--later (delay fn)
  "Call FN in the current buffer after DELAY seconds."
  (let ((buf (current-buffer)))
    (run-with-timer delay nil
                    (lambda ()
                      (when (buffer-live-p buf)
                        (with-current-buffer buf
                          (when md-live-preview-mode (funcall fn))))))))

(defun md-live-preview--after-change (&rest _)
  "Schedule a text update."
  (when (timerp md-live-preview--text-timer) (cancel-timer md-live-preview--text-timer))
  (setq md-live-preview--text-timer
        (md-live-preview--later md-live-preview-delay #'md-live-preview--send-text)))

(defun md-live-preview--post-command ()
  "Schedule a scroll update."
  (when (timerp md-live-preview--scroll-timer) (cancel-timer md-live-preview--scroll-timer))
  (setq md-live-preview--scroll-timer
        (md-live-preview--later 0.04 #'md-live-preview--send-scroll)))

;;;; Commands

(defun md-live-preview-open ()
  "Open the preview of the current buffer in the browser again."
  (interactive)
  (unless md-live-preview--token (user-error "Turn on `md-live-preview-mode' first"))
  (funcall md-live-preview-browse-function
           (format "http://127.0.0.1:%d/%s/"
                   (process-contact md-live-preview--server :service)
                   md-live-preview--token)))

(defun md-live-preview--stop ()
  "Stop previewing the current buffer."
  (md-live-preview--emit "bye" t)
  (dolist (c (copy-sequence md-live-preview--clients))
    (when (eq (cdr c) (current-buffer)) (delete-process (car c))))
  (setq md-live-preview--clients
        (rassq-delete-all (current-buffer) md-live-preview--clients))
  (when md-live-preview--token (remhash md-live-preview--token md-live-preview--buffers))
  (setq md-live-preview--token nil)
  (when (and (zerop (hash-table-count md-live-preview--buffers))
             (process-live-p md-live-preview--server))
    (delete-process md-live-preview--server)
    (maphash (lambda (_ p) (delete-process p)) md-live-preview--plantuml-processes)
    (clrhash md-live-preview--plantuml-processes)))

;;;###autoload
(define-minor-mode md-live-preview-mode
  "Preview this Markdown buffer in the browser, live and scrolling along."
  :lighter " MdLive"
  (if md-live-preview-mode
      (progn
        (md-live-preview--ensure-server)
        (random t)
        (setq md-live-preview--token
              (mapconcat (lambda (_) (format "%04x" (random 65536))) (number-sequence 1 8) ""))
        (puthash md-live-preview--token (current-buffer) md-live-preview--buffers)
        (add-hook 'after-change-functions #'md-live-preview--after-change nil t)
        (add-hook 'post-command-hook #'md-live-preview--post-command nil t)
        (add-hook 'kill-buffer-hook #'md-live-preview--stop nil t)
        (add-hook 'change-major-mode-hook #'md-live-preview--stop nil t)
        (md-live-preview-open))
    (remove-hook 'after-change-functions #'md-live-preview--after-change t)
    (remove-hook 'post-command-hook #'md-live-preview--post-command t)
    (remove-hook 'kill-buffer-hook #'md-live-preview--stop t)
    (remove-hook 'change-major-mode-hook #'md-live-preview--stop t)
    (md-live-preview--stop)))

(provide 'md-live-preview)

;;; md-live-preview.el ends here
