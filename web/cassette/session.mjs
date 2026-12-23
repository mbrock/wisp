// No guest instruction counter can stop a loop in the loader, a primitive
// or the printer. The owner can always discard the entire worker instead.
export function session() {
  const worker = new Worker("runtime.js", { type: "module" });
  let pending, timer, closed = false;

  function stop(message = "Sandbox stopped.") {
    closed = true;
    clearTimeout(timer);
    worker.terminate();
    pending?.reject(Error(message));
    pending = null;
  }

  worker.onerror = () => stop("Could not start Wisp. Reload the player and try again.");
  worker.onmessage = ({ data }) => {
    if (!pending || data.failed) return stop("Sandbox stopped. The tape is invalid or hit a runtime limit.");
    clearTimeout(timer);
    pending.resolve(data);
    pending = null;
  };

  return {
    stop,
    run(command) {
      return new Promise((resolve, reject) => {
        if (closed || pending) throw Error("Sandbox unavailable.");
        pending = { resolve, reject };
        timer = setTimeout(() => stop("Sandbox stopped after 3 seconds. Your original tape is unchanged."), 3000);
        worker.postMessage(command);
      });
    },
  };
}
