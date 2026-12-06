// Started by repl-spawn: node --inspect=127.0.0.1:0 bootstrap.js
// Keeps the process alive and idle, and gives evaluated code a `require`
// that resolves from the working directory.
'use strict';
const { createRequire } = require('node:module');
const path = require('node:path');

if (typeof globalThis.require !== 'function') {
  globalThis.require = createRequire(path.join(process.cwd(), 'repl'));
}
setInterval(() => {}, 0x7fffffff);
