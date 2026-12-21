import { WASI } from 'node:wasi';
import { readFileSync } from 'node:fs';

const args = process.argv.slice(2);
const wasi = new WASI({ version: 'preview1', args });
const module = new WebAssembly.Module(readFileSync(args[0]));
const instance = new WebAssembly.Instance(module, wasi.getImportObject());
process.exitCode = wasi.start(instance);
