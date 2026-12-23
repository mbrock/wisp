import { rawTape, unpack } from "./packet.mjs";
import { Collector, relay, relayLimit } from "./pages.mjs";
import { movie, photo } from "./pixels.mjs";
import { scan } from "./optics.mjs";

// One worker per input. Only one frame in flight: the camera can drop
// frames while we're repairing a page instead of filling a queue.
const collector = new Collector();
let packet;
self.onmessage = async ({ data: { kind, frame } }) => {
  try {
    if (kind === "tape") return postMessage(await rawTape(frame));
    if (kind === "send") return postMessage({ pages: await relay(packet) });
    let result;
    if (kind === "photo") {
      result = await unpack(photo(frame));
    } else {
      const { raw, closer } = kind === "scan" ? scan(frame) : { raw: movie(frame) };
      const progress = raw && collector.receive(raw);
      if (!progress?.packet) {
        return postMessage({ ...progress, aligned: !!raw, closer });
      }
      result = await unpack(progress.packet, progress.tag);
    }
    packet = result.packet;
    const { tape, digest } = result;
    postMessage({ tape, digest, packed: packet.length, canSend: packet.length <= relayLimit }, [tape.buffer]);
  } catch (error) {
    postMessage({ error: error.message || "Could not recover this cassette." });
  }
};
