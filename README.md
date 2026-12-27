# repl-backend-cdp

A [repl-protocol](https://github.com/egao1980/repl-protocol) backend for JavaScript.
It talks to a running V8 over the Chrome DevTools Protocol (CDP):

- Node.js started for you (`repl-spawn`), with `--inspect`
- one that already runs, by port (`repl-connect :port`) or by websocket URL (`:url`): a `node --inspect` process, a Chrome / Chromium / Edge page

You get a REPL session with state, console output, interrupt and the real V8 debugger.

Alpha quality. Tested with Node 22, 24 and 26 (CI: Linux, macOS, Windows) and Chrome on macOS.

## Use

```lisp
(asdf:load-system "repl-backend-cdp")
(asdf:load-system "process-backend-uiop")
(process-backend-uiop:use-uiop-process-backend)

(use-package '(:repl-protocol :repl-backend-cdp))

(defvar *js* (repl-spawn (make-cdp-backend)))        ; needs `node` on PATH

(eval-result-values (repl-eval *js* "let n = 20; n * 2 + 2"))             ; ("42")
(eval-result-values (repl-eval *js* "await Promise.resolve('later')"))     ; ("'later'")
(eval-result-output (repl-eval *js* "console.log('hi')"))                  ; "hi\n"
```

Attach to something that already runs:

```lisp
;; by port (0.3.0): the inspector is asked for its targets over HTTP, so set an HTTP backend
(asdf:load-system "http-backend-async")
(asdf:load-system "event-backend-libuv")
(setf http-backend-async:*event-backend-maker* #'event-backend-libuv:make-libuv-backend
      http-protocol:*http-backend* (http-backend-async:make-async-backend))
(repl-connect (make-cdp-backend) :port 9229)               ; node --inspect
(repl-connect (make-cdp-backend) :port 9222)               ; a browser: its first page

;; node --inspect prints: Debugger listening on ws://127.0.0.1:9229/5f0c…
(repl-connect (make-cdp-backend) :url "ws://127.0.0.1:9229/5f0c…")

;; a page, or the browser endpoint (its first page). Start a browser for this with a
;; profile of its own, so it stays away from your keychain and your everyday profile:
;;   chrome --remote-debugging-port=9222 --user-data-dir=/tmp/cdp-profile \
;;          --use-mock-keychain --password-store=basic --no-first-run
(repl-connect (make-cdp-backend) :url "ws://127.0.0.1:9222/devtools/page/…")
```

### Pause, edit, restart the frame

```lisp
(repl-compile-string *js* "function calc(x) {
  debugger;
  return x + 1;
}
function top() { return calc(10); }" :filename "/virtual/calc.js")

(repl-eval *js* "top()")              ; → a debugger-state, paused in calc
(repl-backtrace *js*)                 ; calc (/virtual/calc.js:2:3), top, …
(repl-frame-locals *js* 0)            ; x = 10
(repl-eval-in-frame *js* 0 "x * 2")   ; "20"

;; same file name while paused = live edit of the running function
(repl-compile-string *js* "function calc(x) {
  return x * 100;
}
function top() { return calc(10); }" :filename "/virtual/calc.js")

(repl-restart-frame *js* 0)           ; calc starts again, with the new code
(repl-invoke-restart *js* 1)          ; CONTINUE → values ("1000")
```

An uncaught exception pauses the same way:

```lisp
(repl-eval *js* "null.x")             ; → debugger-state, "TypeError: Cannot read properties of null…"
(repl-invoke-restart *js* 0)          ; ABORT → an aborted eval-result
```

## Capabilities

Each connection reports what it can do (`repl-capabilities`).

| | Node (spawned or attached) | Browser page |
|---|---|---|
| `:eval` `:output` `:interrupt` `:eval-context` | yes | yes |
| `:namespaces` (vm contexts) | yes | no |
| `:load-unit` | yes | yes (`import()` of a URL) |
| `:reload-unit` | yes | no |
| `:compile-string` `:compile-file` `:compiler-notes` `:redefine-function` | yes | yes |
| `:patch-live-frame` | when V8 allows live edit (see below) | when V8 allows live edit |
| `:break-on-error` `:backtrace` `:frame-locals` `:frame-source` `:eval-in-frame` `:step` `:restart-frame` | yes | yes |
| `:inspect` `:inspect-frame-var` `:inspect-condition` | yes | yes |
| `:describe` `:arglist` `:completions` `:apropos` `:find-definitions` | yes | yes |
| `:trace-function` `:trace-values` | yes | yes |
| `:threads` | yes (one entry per execution context) | yes |

## How it behaves

- Calls from several Lisp threads on one connection run one at a time (repl-protocol 0.11.1, `repl-concurrent-p` false): CDP gives output and pauses no request id (repl-protocol#60). So an evaluation that awaits a promise now holds the next one until it settles.
- Evaluation is like the Node REPL: top-level `await`, `let` / `const` / `class` can be declared again.
- Values print with `util.inspect` in Node. A page has a small printer of its own in the same style.
- Output: `console.*` and `process.stdout` / `process.stderr` writes. Output between evaluations goes to `repl-output` and the `:output` event. A stop has what was written before it (`debugger-state-output`, 0.4.0); the result still has all of it.
- `:context` names an execution context (in Node: one made by `vm.createContext(obj, {name})`).
- `repl-connection-info` of a page (0.2.5): the context is the page's URL without query and fragment, and that name works as `:context`. The pid is the browser's, when you connected through the browser endpoint; a page endpoint does not tell it, so there it is `NIL`.
- `repl-load-system` loads a file, a package or a URL with `import()` and binds the module to a global (`./my-lib.mjs` → `myLib`).
- `repl-compile-string` with `:filename` gives the code that name in stack traces and in `repl-find-definitions`.
- The spawned Node reports an uncaught error from a timer and keeps running, as the Node REPL does.
- When the runtime exits, is killed or its websocket closes, calls signal `repl-connection-error` and the listener gets `:closed` with a reason, once (0.2.0, repl-protocol 0.6.0). A failed websocket send does the same: the call signals `repl-connection-error`, the session closes, `:closed` comes once (0.2.1). `repl-disconnect` sends none.

### What look-ups accept (0.1.1)

- `repl-describe`, `repl-arglist`, `repl-find-definitions` and the part of a `repl-completions` prefix before the last dot take a name path: identifiers joined by dots (`a`, `a.b.c`, `LookShape.prototype.area`).
- Anything else (a call, an assignment, a comma, an operator, an index, a template string, `new`) signals `repl-remote-error` before anything is sent: "a look-up takes a name such as a.b.c; use repl-eval for an expression".
- The first identifier is read with V8's side-effect check on (`throwOnSideEffect`). Each further part comes from the property descriptors of the value so far (`Runtime.getProperties`): a data property is read, and an accessor signals `repl-remote-error`: "getting X would run code (a getter or proxy); use repl-eval". No getter is called.
- An export of a module (`myLib.f` after `repl-load-system`) is read: Node 22 and 24 report exports as accessors, so the helper checks `util.types.isModuleNamespaceObject` and reads the export. Reading an export runs no code. A page has no such check: there an export that V8 reports as an accessor is refused.
- A proxy is refused the same way. `repl-find-definitions` of a proxy gives no location.
- Descriptions, parameter lists and property names are made from what the protocol reports (source text, preview, descriptors). Nothing of the value is called.
- A global that is itself a getter that changes something (some lazy Node globals) is refused too: evaluate it once with `repl-eval`.
- `repl-apropos` and a prefix without a dot read global names only.
- `repl-eval`, `repl-eval-in-frame`, `repl-inspect` and the debugger evaluate as before.

### Debugger

- Stops: an uncaught exception, a rejected promise, a `debugger` statement.
- Restarts: 0 `ABORT`, 1 `CONTINUE`.
- The reason of an aborted result is the bare condition text (0.3.0): `TypeError: …`, without `Aborted: ` in front, as in the other backends.
- `ABORT` at an exception ends the evaluation with that exception. At a `debugger` statement or a step it terminates the code.
- `repl-step` modes: `:into`, `:next`, `:out`.

## Limits

- `repl-restart-frame` works at a `debugger` statement or after a step. At an exception stop it is refused: V8 hangs there.
- Live edit needs Node started with `--inspector-live-edit`. `repl-spawn` passes it and starts again without it when Node does not know the flag. Turn it off with `(make-cdp-backend :live-edit nil)`.
- `import()` written in evaluated code fails in Node ("A dynamic import callback was not specified"). Use `repl-load-system` or `require`.
- While paused, an evaluation is a plain script: no top-level `await`, timers do not run.
- `repl-interrupt` stops running code, a busy loop too. An evaluation that waits on a promise is given up: the promise stays in the runtime.
- A pause inside a Node timer or I/O callback cannot be terminated (Node crashes). `ABORT` resumes there, and the restart says so.
- A value set with `repl-eval-in-frame` may not show in `repl-frame-locals` at an exception stop.
- Strings longer than 10000 characters are cut in printed values, as `util.inspect` does.
- `repl-connect :port` takes the first page of a browser or the only target of a Node. With several Node targets it lists their URLs in the error. To choose another page, give its `:url`.
- The inspector has no password, so the port is looked for on `127.0.0.1` unless you name a `:host`. No proxy and no redirect; the connection goes to the host and port you gave, whatever the list says.
- One V8 pause at a time, so the debugger level is always 1.

## Tests

```sh
cl-repo test
```

- Needs `node` on PATH. Without it every test is skipped.
- The browser test runs when Chrome, Chromium or Edge is found (or `CHROME_PATH` is set). Otherwise it is skipped.
- The test browser is headless, has a temporary profile and is started with `--use-mock-keychain --password-store=basic` and the updater, sync and extensions off.

## License

MIT
