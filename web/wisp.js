// -*- fill-column: 64; -*-
//
// This file is part of Wisp.
//
// Wisp is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License
// as published by the Free Software Foundation, either version
// 3 of the License, or (at your option) any later version.
//
// Wisp is distributed in the hope that it will be useful, but
// WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General
// Public License along with Wisp. If not, see
// <https://www.gnu.org/licenses/>.
//

import idom from "./lib/idom.js";

const decoder = new TextDecoder();
const encoder = new TextEncoder();

// Each operation owns one fresh callback pin, including when settlement
// skips that callback. A returned promise has its own, independent lifetime.
export const promiseHooks = {
  async thenOnce(promise, callback) {
    try {
      return callback(await promise);
    } finally {
      callback.release();
    }
  },

  async catchOnce(promise, callback) {
    try {
      return await promise;
    } catch (error) {
      return callback(error);
    } finally {
      callback.release();
    }
  },
};

export class Wisp {
  instance;
  api;
  heap;
  sys;

  constructor(instance) {
    this.instance = instance;
    this.api = this.instance.exports;
    this.sys = this.loadSys();
    this.heap = this.api.wisp_heap_init();
    if (!this.heap) {
      throw new Error("could not initialize Wisp heap");
    }
  }

  loadSys() {
    const mem = new DataView(this.api.memory.buffer);
    const u32 = (x) => mem.getUint32(x, true);

    const sys = (x) => u32(this.api[`wisp_sys_${x}`].value);

    return {
      t: sys("t"),
      nil: sys("nil"),
      nah: sys("nah"),
      zap: sys("zap"),
      top: sys("top"),
    };
  }

  newExt(idx) {
    return this.api.wisp_heap_new_ext(this.heap, idx) >>> 0;
  }

  extidx(ext) {
    return this.api.wisp_heap_get_ext_idx(this.heap, ext) >>> 0;
  }

  freePin(pin) {
    this.api.wisp_heap_free_pin(this.heap, pin);
  }

  loadString(v08) {
    let ptr = this.api.wisp_heap_get_v08_ptr(this.heap, v08);
    let len = this.api.wisp_heap_get_v08_len(this.heap, v08);
    return this.getString(ptr, len);
  }

  getString(ptr, len) {
    return decoder.decode(new Uint8Array(this.api.memory.buffer, ptr, len));
  }

  loadVector(v32) {
    let ptr = this.api.wisp_heap_get_v32_ptr(this.heap, v32);
    let len = this.api.wisp_heap_get_v32_len(this.heap, v32);
    return this.getVector(ptr, len);
  }

  getVector(ptr, len) {
    // Zig can use a sentinel pointer for an empty argument slice.
    if (len === 0) return [];
    // Snapshot all unsigned words before conversion can reenter Wasm.
    const view = new Uint32Array(this.api.memory.buffer, ptr, len);
    const words = new Array(view.length);
    for (let i = 0; i < view.length; i++) words[i] = view[i];
    return words;
  }

  allocString(s) {
    const arr = encoder.encode(s);
    const buf = this.api.wisp_alloc(this.heap, arr.length + 1);
    const mem = new Uint8Array(this.api.memory.buffer, buf, arr.length + 1);

    mem.set(arr);
    mem[arr.length] = 0;

    return buf;
  }

  newv08(s) {
    const bytes = encoder.encode(s);
    const buf = this.api.wisp_alloc(this.heap, bytes.length + 1);
    new Uint8Array(this.api.memory.buffer, buf, bytes.length).set(bytes);
    const v08 = this.api.wisp_heap_v08_new(this.heap, buf, bytes.length);
    this.free_n(buf, bytes.length + 1);
    return v08 >>> 0;
  }

  newv32(arr) {
    const buf =
      arr.length === 0 ? 0 : this.api.wisp_alloc(this.heap, 4 * arr.length);
    const mem = new Uint32Array(this.api.memory.buffer, buf, arr.length);
    mem.set(arr);
    mem[arr.length] = 0;

    const v32 = this.api.wisp_heap_v32_new(this.heap, buf, arr.length);

    if (buf !== 0) {
      this.free_n(buf, 4 * arr.length);
    }

    return v32 >>> 0;
  }

  internKeyword(s) {
    const buf = this.allocString(s);
    const x = this.api.wisp_intern_keyword(this.heap, buf, s.length);
    this.free_0(buf);
    return x >>> 0;
  }

  free_0(...xs) {
    for (const x of xs) {
      this.api.wisp_free_0(this.heap, x);
    }
  }

  free_n(x, n) {
    this.api.wisp_free_n(this.heap, x, n);
  }

  read(sexp) {
    const buf = this.allocString(sexp);
    const x = this.api.wisp_read(this.heap, buf);
    this.free_0(buf);
    return x >>> 0;
  }

  readMany(sexp) {
    const buf = this.allocString(sexp);
    const x = this.api.wisp_read_many(this.heap, buf);
    this.free_0(buf);
    return x >>> 0;
  }

  eval(exp) {
    return this.api.wisp_eval(this.heap, exp, 10000) >>> 0;
  }

  exec(code) {
    // FN expands its whole body. Load top-level forms in order so a macro
    // defined by one form is available when the next form expands.
    const src = this.read(`(with-simple-error-handler (fn () (eval '(do\n${code}\n))))`);
    const run = this.api.wisp_run_init(this.heap, src);
    const result = this.api.wisp_run_eval(this.heap, run, 8_000_000) >>> 0;
    if (result === this.sys.zap) throw new Error("Wisp evaluation failed");
    return result;
  }

  snapshot() {
    const tidyResult = this.api.wisp_heap_tidy(this.heap) >>> 0;
    if (tidyResult === this.sys.zap) {
      throw new Error("could not compact Wisp heap");
    }

    const size = this.api.wisp_tape_size(this.heap);
    const ptr = this.api.wisp_alloc(this.heap, size);
    if (!ptr) {
      throw new Error(`could not allocate ${size} byte heap image`);
    }

    try {
      const written = this.api.wisp_tape_write(
        this.heap,
        ptr,
        size
      );
      if (written !== size) {
        throw new Error(
          `short heap image write: ${written} of ${size} bytes`
        );
      }

      return new Uint8Array(
        this.api.memory.buffer,
        ptr,
        written
      ).slice();
    } finally {
      this.api.wisp_free_n(this.heap, ptr, size);
    }
  }

  restore(snapshot) {
    const bytes =
      snapshot instanceof Uint8Array
        ? snapshot
        : new Uint8Array(snapshot);
    const oldHeap = this.heap;
    const ptr = this.api.wisp_alloc(oldHeap, bytes.byteLength);
    if (!ptr) {
      throw new Error(
        `could not allocate ${bytes.byteLength} byte heap image`
      );
    }

    new Uint8Array(
      this.api.memory.buffer,
      ptr,
      bytes.byteLength
    ).set(bytes);
    const loaded = this.api.wisp_heap_from_tape(
      ptr,
      bytes.byteLength
    );
    this.api.wisp_free_n(oldHeap, ptr, bytes.byteLength);

    if (!loaded) {
      throw new Error("could not restore Wisp heap image");
    }

    this.api.wisp_heap_deinit(oldHeap);
    this.heap = loaded;
    return this;
  }

  close() {
    if (this.heap) {
      this.api.wisp_heap_deinit(this.heap);
      this.heap = 0;
    }
  }
}

export class WASD {
  wisp;

  ext;
  elements;

  nextExt = 1;
  nextElementId = 1;

  constructor() {
    this.ext = new Map();
    this.elements = new Map();
  }

  setWisp(wisp) {
    this.wisp = wisp;
  }

  cloneBindings() {
    const clone = new WASD();
    clone.ext = new Map(this.ext);
    clone.elements = new Map(this.elements);
    clone.nextExt = this.nextExt;
    clone.nextElementId = this.nextElementId;
    return clone;
  }

  newExt(x) {
    this.ext.set(this.nextExt, x);
    return this.wisp.newExt(this.nextExt++);
  }

  convert(x) {
    if (Number.isInteger(x)) {
      if (x < -0x40000000 || x >= 0x40000000) throw new RangeError("Outside Wisp fixnum range");
      return x & 0x7fffffff;
    } else if (typeof x === "string") {
      return this.wisp.newv08(x);
    } else if (Array.isArray(x)) {
      return this.wisp.newv32(x.map((x) => this.convert(x)));
    } else if (x === null || x === undefined || x === false) {
      return this.wisp.sys.nil;
    } else if (x === true) {
      return this.wisp.sys.t;
    } else if (x instanceof NodeList || x instanceof HTMLCollection) {
      return this.convert(Array.from(x));
    } else {
      return this.newExt(x);
    }
  }

  convertVectorInPlace(words) {
    for (let i = 0; i < words.length; i++) {
      words[i] = this.convertFromWisp(words[i]);
    }
    return words;
  }

  callPinned(pin, word) {
    const { api, heap, sys } = this.wisp;
    const args = api.wisp_cons(heap, word, sys.nil);
    const outer = this.activeCallback;
    this.activeCallback = {};
    try {
      const result = api.wisp_call(heap, pin, args);
      if ("error" in this.activeCallback) throw this.activeCallback.error;
      return this.convertFromWisp(result);
    } finally {
      this.activeCallback = outer;
    }
  }

  convertFromWisp(x) {
    x = x >>> 0;
    if (0 === (x & ((1 << 31) >>> 0))) {
      return (x << 1) >> 1;
    } else if (x === this.wisp.sys.nil) {
      return null;
    } else if (x === this.wisp.sys.t) {
      return true;
    } else {
      const tags = {
        v08: 0x1a,
        v32: 0x19,
        ext: 0x1e,
        pin: 0x1f,
        duo: 0x15,
      };
      let tag = (x & ((0b11111 << (32 - 5)) >>> 0)) >>> (32 - 5);
      if (tag === tags.v08) {
        return this.wisp.loadString(x >>> 0);
      } else if (tag === tags.v32) {
        return this.convertVectorInPlace(this.wisp.loadVector(x));
      } else if (tag === tags.ext) {
        let y = this.ext.get(this.wisp.extidx(x));
        if (y === undefined) {
          throw new Error(`unknown foreign object ${x}`);
        }
        return y;
      } else if (tag === tags.pin) {
        const callback = data => this.callPinned(x, this.convert(data));
        callback.release = () => this.wisp.freePin(x);
        return callback;
      } else if (tag === tags.duo) {
        console.warn("ignoring cons return");
        return null;
      } else {
        throw new Error(`unknown pointer type 0x${tag.toString(16)}`);
      }
    }
  }

  exports() {
    const readArgs = (ptr, len) =>
      this.convertVectorInPlace(this.wisp.getVector(ptr, len));

    // Throwing across a Wasm frame bypasses Zig's defers and leaves GC
    // inhibited. For value-returning imports, rethrow after wisp_call exits.
    const guarded = fn => (...args) => {
      try {
        return fn(...args);
      } catch (error) {
        if (!this.activeCallback) throw error;
        this.activeCallback.error = error;
        return this.wisp.sys.zap;
      }
    };
    return {
      release: (idx) => {
        this.ext.delete(idx >>> 0);
      },

      object: (ptr, len) => {
        const args = readArgs(ptr, len);

        let result = {};
        for (let i = 0; i < args.length; i += 2) {
          result[args[i]] = args[i + 1];
        }

        return this.newExt(result);
      },

      globalThis: () => {
        return this.newExt(globalThis);
      },

      new: guarded((id, argptr, arglen) => {
        let o = this.ext.get(id);
        const args = readArgs(argptr, arglen);
        let y = this.convert(new o(...args));
        return y;
      }),

      call: guarded((id, strptr, strlen, argptr, arglen) => {
        let o = this.ext.get(id);
        const args = readArgs(argptr, arglen);

        let functionName = this.wisp.getString(strptr, strlen);
        let x = o[functionName].apply(o, args);
        let y = this.convert(x);

        return y;
      }),

      callFunction: guarded((id, argptr, arglen) => {
        let o = this.ext.get(id);
        const args = readArgs(argptr, arglen);

        let x = o.apply(null, args);
        let y = this.convert(x);

        return y;
      }),

      get: guarded((id, strptr, strlen) => {
        let o = this.ext.get(id);
        let name = this.wisp.getString(strptr, strlen);
        let x = o[name];
        let y = this.convert(x);

        return y;
      }),

      set: (id, strptr, strlen, val) => {
        let o = this.ext.get(id);
        let name = this.wisp.getString(strptr, strlen);
        o[name] = this.convertFromWisp(val);
      },

      patch: (elementId, funptr, data) => {
        // DATA is already a Wisp word. The outer jet keeps it stationary
        // during the synchronous patch, even when it points to a Lisp list.
        idom.patch(this.convertFromWisp(elementId), () => this.callPinned(funptr, data));
        return 0;
      },

      open_start: (tagptr, taglen) => {
        let tag = this.wisp.getString(tagptr, taglen);
        idom.elementOpenStart(tag.toLowerCase());
      },

      open_end: () => {
        idom.elementOpenEnd();
      },

      attr: (attrptr, attrlen, valptr, vallen) => {
        let attr = this.wisp.getString(attrptr, attrlen);
        let val = this.wisp.getString(valptr, vallen);
        idom.attr(attr.toLowerCase(), val);
      },

      prop: (attrptr, attrlen, val) => {
        let attr = this.wisp.getString(attrptr, attrlen);
        idom.attr(attr.toLowerCase(), this.convertFromWisp(val));
      },

      close: (tagptr, taglen) => {
        let tag = this.wisp.getString(tagptr, taglen);
        idom.elementClose(tag.toLowerCase());
      },

      text: (ptr, len) => {
        let text = this.wisp.getString(ptr, len);
        idom.text(text);
      },

      on_keydown: (funptr) => {
        let callback = (x) =>
          this.wisp.api.wisp_call(
            this.wisp.heap,
            funptr,
            this.wisp.api.wisp_cons(this.wisp.heap, x, this.wisp.sys.nil)
          );

        window.addEventListener("keydown", (key) => {
          let editor = key.target.closest(".cm-editor");
          if (!editor) {
            let truth = (x) => (x ? this.wisp.sys.t : this.wisp.sys.nil);
            let result = callback(
              this.wisp.newv32([
                this.wisp.newv08(key.key),
                truth(key.ctrlKey),
                truth(key.shiftKey),
                truth(key.altKey),
                truth(key.metaKey),
                truth(key.repeat),
              ])
            );

            if (result >>> 0 !== this.wisp.sys.t) {
              key.preventDefault();
              key.stopImmediatePropagation();
            }
          }
        });
      },

      addWindowEventHandler: (ptr, len, funptr) => {
        let eventName = this.wisp.getString(ptr, len);

        window.addEventListener(eventName, (event) => {
          let callback = (x) =>
            this.wisp.api.wisp_call(
              this.wisp.heap,
              funptr,
              this.wisp.api.wisp_cons(this.wisp.heap, x, this.wisp.sys.nil)
            );

          callback(event.detail);
        });
      },
    };
  }
}

export function domCode(root) {
  const data = root.dataset;
  if (root.matches(".cursor")) {
    return " ";
  } else if (root.matches("main")) {
    let items = [].slice.call(root.children).map(domCode);
    return `${items.join("\n")}`;
  } else if (root.matches(".symbol")) {
    if (data.packageName === "KEYWORD") return `:${data.symbolName}`;
    else return `${data.symbolName}`;
  } else if (root.matches(".number")) {
    return root.innerText;
  } else if (root.matches(".string")) {
    return `"${root.innerText}"`;
  } else if (root.matches(".vector")) {
    let items = [].slice.call(root.children).map(domCode);
    return `[${items.join(" ")}]`;
  } else if (root.matches(".list")) {
    let items = [].slice.call(root.children).map(domCode);
    return `(${items.join(" ")})`;
  } else if (root.matches("input[type=checkbox]")) {
    if (root.checked) {
      return "done";
    } else {
      return "todo";
    }
  } else if (root.matches(".wisp-widget")) {
    return "";
  }

  console.error("unknown element", root);
  throw new Error("unknown element");
}
