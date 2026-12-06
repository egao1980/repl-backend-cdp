// Evaluated once per connection in the main execution context. Returns the
// helper object; the backend keeps its RemoteObject and calls its functions.
// The only global it leaves is a Symbol.for('repl-backend-cdp') property.
(function (emitName) {
  'use strict';
  const KEY = Symbol.for('repl-backend-cdp');
  if (globalThis[KEY]) return globalThis[KEY];

  const proc = typeof process === 'object' && process && process.release ? process : null;
  const builtin = (name) => {
    try {
      if (proc && typeof proc.getBuiltinModule === 'function') return proc.getBuiltinModule(name);
      if (proc && typeof globalThis.require === 'function') return globalThis.require(name);
    } catch (e) { /* not there */ }
    return null;
  };
  const util = builtin('util');
  // Kept now: later code in the session cannot swap the check.
  const isNamespace = util && util.types && util.types.isModuleNamespaceObject;
  const emit = (message) => {
    const f = globalThis[emitName];
    if (typeof f === 'function') f(JSON.stringify(message));
  };

  // --- printing

  const plain = (v, depth, seen) => {
    switch (typeof v) {
      case 'string': return "'" + v.replace(/\\/g, '\\\\').replace(/'/g, "\\'").replace(/\n/g, '\\n') + "'";
      case 'undefined': return 'undefined';
      case 'bigint': return v + 'n';
      case 'symbol': return v.toString();
      case 'function': return '[' + (/^class\b/.test(Function.prototype.toString.call(v)) ? 'class' : 'Function') + (v.name ? ': ' + v.name : ' (anonymous)') + ']';
      case 'object': break;
      default: return Object.is(v, -0) ? '-0' : String(v);
    }
    if (v === null) return 'null';
    if (seen.includes(v)) return '[Circular]';
    if (v instanceof Error) return v.stack || String(v);
    if (v instanceof Date || v instanceof RegExp) return String(v);
    const name = v.constructor && v.constructor.name;
    if (depth > 2) return Array.isArray(v) ? '[Array]' : '[' + (name || 'Object') + ']';
    const next = seen.concat([v]);
    if (Array.isArray(v)) return '[ ' + v.map((x) => plain(x, depth + 1, next)).join(', ') + ' ]';
    if (v instanceof Map) return 'Map(' + v.size + ') { ' + [...v].map(([k, x]) => plain(k, depth + 1, next) + ' => ' + plain(x, depth + 1, next)).join(', ') + ' }';
    if (v instanceof Set) return 'Set(' + v.size + ') { ' + [...v].map((x) => plain(x, depth + 1, next)).join(', ') + ' }';
    let keys;
    try { keys = Object.keys(v); } catch (e) { return '[' + (name || 'Object') + ']'; }
    const body = keys.map((k) => {
      let x;
      try { x = plain(v[k], depth + 1, next); } catch (e) { x = '[Getter]'; }
      return k + ': ' + x;
    }).join(', ');
    return (name && name !== 'Object' ? name + ' ' : '') + (body ? '{ ' + body + ' }' : '{}');
  };
  const fmt = (v) => {
    try { return util ? util.inspect(v) : plain(v, 0, []); } catch (e) { return '[unprintable: ' + e + ']'; }
  };
  const brief = (v) => {
    if (v instanceof Error) return '[' + (v.name || 'Error') + ': ' + v.message + ']';
    let s;
    try { s = util ? util.inspect(v, { depth: 0, breakLength: Infinity, maxStringLength: 60, maxArrayLength: 5 }) : plain(v, 2, []); } catch (e) { s = '[unprintable]'; }
    return s.length > 120 ? s.slice(0, 117) + '...' : s;
  };
  const className = (v) => {
    if (v === null || (typeof v !== 'object' && typeof v !== 'function')) return typeof v;
    try { return (v.constructor && v.constructor.name) || Object.prototype.toString.call(v).slice(8, -1); } catch (e) { return 'Object'; }
  };

  // --- values kept for the inspector

  const values = new Map();
  const keep = (token, v) => {
    values.set(token, v);
    if (values.size > 200) values.delete(values.keys().next().value);
  };
  const outcome = (token, v, thrown) => {
    keep(token, v);
    if (!thrown) return { text: fmt(v) };
    const isError = v instanceof Error || (v && typeof v === 'object' && typeof v.stack === 'string' && typeof v.message === 'string');
    return {
      thrown: true,
      text: 'Uncaught ' + (isError ? v.stack || String(v) : fmt(v)),
      message: isError ? (v.name || 'Error') + ': ' + v.message : fmt(v),
      className: className(v),
    };
  };

  // --- evaluation outside the inspector's message dispatch (Node)
  // A Runtime.evaluate sent over the websocket runs inside Node's dispatch of
  // inspector messages: until it returns, Node handles no other message, so a
  // busy loop could never be interrupted. Evaluations are posted from the
  // event loop through an in-process session instead.

  let session = null;
  const outcomeIds = new Map();         // context id (0: this one) -> object id of its helper's outcome
  const inspector = proc && builtin('inspector');
  if (inspector && typeof setImmediate === 'function') {
    try {
      session = new inspector.Session();
      session.connect();
    } catch (e) { session = null; }
  }
  const callArgument = (ro) => {
    if (!ro) return {};
    if (ro.objectId) return { objectId: ro.objectId };
    if ('unserializableValue' in ro) return { unserializableValue: ro.unserializableValue };
    return { value: ro.value };
  };
  // what the inspector says about a value no helper can take (another world)
  const described = (ro, thrown) => {
    const text = !ro || ro.type === 'undefined' ? 'undefined' : ro.description !== undefined ? ro.description : String(ro.unserializableValue !== undefined ? ro.unserializableValue : ro.value);
    return thrown ? { thrown: true, text: 'Uncaught ' + text, message: text.split('\n    at ')[0], className: ro && ro.className } : { text };
  };
  const finish = (token, group, ro, details, contextId) => {
    const where = details ? { line: details.lineNumber, column: details.columnNumber, scriptId: details.scriptId, url: details.url } : {};
    const done = (fields) => {
      emit(Object.assign({ k: 'done', token }, where, fields));
      session.post('Runtime.releaseObjectGroup', { objectGroup: group }, () => {});
    };
    const key = contextId || 0;
    const call = () => session.post('Runtime.callFunctionOn', {
      objectId: outcomeIds.get(key),
      functionDeclaration: 'function (token, thrown, v) { return this(token, v, thrown); }',
      arguments: [{ value: token }, { value: !!details }, callArgument(ro)],
      returnByValue: true,
      silent: true,
    }, (err, res) => {
      if (err || res.exceptionDetails) done(described(ro, !!details));
      else done(res.result.value);
    });
    if (outcomeIds.has(key)) return call();
    const lookup = { expression: "globalThis[Symbol.for('repl-backend-cdp')].outcome", silent: true };
    if (contextId) lookup.contextId = contextId;
    session.post('Runtime.evaluate', lookup, (err, res) => {
      if (err || !res.result.objectId) return done(described(ro, !!details));
      outcomeIds.set(key, res.result.objectId);
      call();
    });
  };
  const run = (token, params) => {
    const group = 'repl-backend-cdp-run-' + token;
    setImmediate(() => {
      session.post('Runtime.evaluate', Object.assign({ objectGroup: group }, params), (err, res) => {
        if (err) return emit({ k: 'done', token, failed: String(err.message || err) });
        const details = res.exceptionDetails;
        finish(token, group, details ? details.exception || res.result : res.result, details, params.contextId);
      });
    });
    return true;
  };

  // --- process output (Node): every write is reported, and still written

  let stdio = false;
  if (proc) {
    for (const name of ['stdout', 'stderr']) {
      const stream = proc[name];
      if (!stream || typeof stream.write !== 'function') continue;
      const write = stream.write;
      stream.write = function (chunk, encoding) {
        try {
          emit({ k: 'out', s: typeof chunk === 'string' ? chunk : Buffer.from(chunk).toString(typeof encoding === 'string' ? encoding : 'utf8') });
        } catch (e) { /* the write itself must go on */ }
        return write.apply(this, arguments);
      };
      stdio = true;
    }
  }

  // --- look-up

  const head = (source, lines) => source.split('\n').slice(0, lines).join('\n');
  const parameters = (f) => {
    const source = Function.prototype.toString.call(f);
    if (/\{\s*\[native code\]\s*\}\s*$/.test(source)) return null;
    let start = source.indexOf('(');
    const arrow = source.indexOf('=>');
    if (/^class\b/.test(source)) {
      const m = /\bconstructor\s*\(/.exec(source);
      if (!m) return '()';
      start = m.index + m[0].length - 1;
    } else if (arrow >= 0 && (start < 0 || arrow < start)) {
      return '(' + source.slice(0, arrow).replace(/^\s*async\s+/, '').trim() + ')';
    }
    if (start < 0) return null;
    let depth = 0;
    let quote = null;
    for (let i = start; i < source.length; i++) {
      const c = source[i];
      if (quote) {
        if (c === '\\') i++;
        else if (c === quote) quote = null;
      } else if (c === '"' || c === "'" || c === '`') quote = c;
      else if (c === '(' || c === '[' || c === '{') depth++;
      else if (c === ')' || c === ']' || c === '}') {
        depth--;
        if (depth === 0) return source.slice(start, i + 1).replace(/\s+/g, ' ');
      }
    }
    return null;
  };
  const arglist = (name, f) => {
    if (typeof f !== 'function') throw new TypeError(name + ' is not a function');
    const list = parameters(f);
    return (list || '(' + Array.from({ length: f.length }, (_, i) => 'arg' + i).join(', ') + ')') +
      ' arity ' + f.length + (list ? '' : ' (native code)');
  };
  const describe = (name, v) => {
    const lines = [name + ': ' + (v === null ? 'null' : typeof v) + (typeof v === 'object' && v !== null || typeof v === 'function' ? ', class ' + className(v) : '')];
    if (typeof v === 'function') {
      const list = parameters(v);
      lines.push('Parameters: ' + (list || '(native code)') + ', arity ' + v.length);
      lines.push('Source:');
      lines.push(head(Function.prototype.toString.call(v), 12));
    } else {
      lines.push('Value: ' + brief(v));
    }
    if (v !== null && (typeof v === 'object' || typeof v === 'function')) {
      let own = [];
      try { own = Object.getOwnPropertyNames(v); } catch (e) { /* proxy */ }
      if (own.length) lines.push('Own properties: ' + own.slice(0, 60).join(', ') + (own.length > 60 ? ', ...' : ''));
    }
    return lines.join('\n');
  };
  const names = (v) => {
    const found = new Set();
    let o = v === null || v === undefined ? null : Object(v);
    for (let depth = 0; o && depth < 20; depth++) {
      try {
        for (const k of Object.getOwnPropertyNames(o)) found.add(k);
        o = Object.getPrototypeOf(o);
      } catch (e) { break; }
    }
    return [...found];
  };
  const globalNames = () => names(globalThis);

  // --- trace

  const TRACED = Symbol('repl-backend-cdp traced');
  const traced = new Map();
  let depth = 0;
  const wrap = (name, f) => {
    if (typeof f !== 'function') throw new TypeError(name + ' is not a function');
    if (f[TRACED]) return f;
    const w = function (...args) {
      const level = depth++;
      emit({ k: 'trace', s: level + ': ' + name + '(' + args.map(brief).join(', ') + ')' });
      try {
        const r = new.target ? Reflect.construct(f, args, new.target) : f.apply(this, args);
        emit({ k: 'trace', s: level + ': ' + name + ' returned ' + brief(r) });
        return r;
      } catch (e) {
        emit({ k: 'trace', s: level + ': ' + name + ' threw ' + brief(e) });
        throw e;
      } finally {
        depth--;
      }
    };
    try {
      Object.defineProperty(w, 'name', { value: f.name, configurable: true });
      Object.defineProperty(w, 'length', { value: f.length, configurable: true });
      Object.setPrototypeOf(w, Object.getPrototypeOf(f));
      if (Object.prototype.hasOwnProperty.call(f, 'prototype')) w.prototype = f.prototype;
    } catch (e) { /* cosmetic */ }
    w[TRACED] = f;
    traced.set(name, f);
    return w;
  };
  const unwrap = (name, current) => {
    const original = traced.get(name);
    traced.delete(name);
    return original || (current && current[TRACED]) || current;
  };
  const tracedNames = () => [...traced.keys()];

  // --- loading

  let importer = null;
  const dynamicImport = (specifier) => {
    if (!importer) {
      const vm = builtin('vm');
      if (vm && vm.constants && vm.constants.USE_MAIN_CONTEXT_DEFAULT_LOADER) {
        // code evaluated through the inspector has no import() of its own
        importer = new vm.Script('(s) => import(s)', { importModuleDynamically: vm.constants.USE_MAIN_CONTEXT_DEFAULT_LOADER }).runInThisContext();
      } else {
        importer = (0, eval)('(s) => import(s)');
      }
    }
    return importer(specifier);
  };
  let loads = 0;
  const load = async (specifier, isFile) => {
    if (!isFile || !proc) return dynamicImport(specifier);
    const url = builtin('url');
    const file = builtin('path').resolve(specifier);
    const req = typeof globalThis.require === 'function' ? globalThis.require : null;
    if (req && req.cache) {
      try { delete req.cache[req.resolve(file)]; } catch (e) { /* not a CommonJS module */ }
    }
    return dynamicImport(url.pathToFileURL(file).href + '?repl=' + (++loads));
  };

  const info = () => {
    if (proc) return { implementation: proc.release.name === 'node' ? 'Node.js' : proc.release.name, version: proc.version, pid: proc.pid };
    if (typeof Deno === 'object' && Deno.version) return { implementation: 'Deno', version: Deno.version.deno, pid: Deno.pid };
    if (typeof navigator === 'object' && navigator.userAgent) return { implementation: 'browser', version: navigator.userAgent };
    return { implementation: 'JavaScript', version: '' };
  };

  const H = {
    scheduled: !!session, stdio, fmt, brief, keep, outcome, run,
    value: (token) => values.get(token),
    describe, arglist, names, globalNames, wrap, unwrap, tracedNames, load, info,
    // An export of a module namespace object: reading it runs no code. Older
    // V8 reports exports as accessors, so the look-up asks here.
    isModule: (v) => !!(isNamespace && isNamespace(v)),
    moduleExport: (v, name) => (isNamespace && isNamespace(v) ? v[name] : undefined),
  };
  Object.defineProperty(globalThis, KEY, { value: H, enumerable: false, configurable: true });
  return H;
})
//# sourceURL=repl-backend-cdp:helper
