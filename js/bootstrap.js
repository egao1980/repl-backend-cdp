// Started by repl-spawn: node --inspect=127.0.0.1:0 bootstrap.js
// Keeps the process alive and idle, gives evaluated code a `require` that
// resolves from the working directory, and, like the Node REPL, reports an
// uncaught error or unhandled rejection instead of ending the process.
'use strict';
const { createRequire } = require('node:module');
const path = require('node:path');
const { inspect } = require('node:util');

if (typeof globalThis.require !== 'function') {
  globalThis.require = createRequire(path.join(process.cwd(), 'repl'));
}
const report = (error) => {
  process.stderr.write('Uncaught ' + inspect(error) + '\n');
};
process.on('uncaughtException', report);
process.on('unhandledRejection', report);
setInterval(() => {}, 0x7fffffff);
