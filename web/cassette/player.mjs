import { printShop, silverValley } from "./room.mjs";
import { inks } from "../press/print.mjs";
import { display } from "./optics.mjs";
import { session } from "./session.mjs";

const $ = id => document.getElementById(id);
const video = $("video"), still = $("still"), progress = document.querySelector("progress");
const screen = $("screen");
const arrows = { ArrowLeft: "←", ArrowRight: "→", ArrowUp: "↑", ArrowDown: "↓" };
const examples = { signal: "Last Signal", starwake: "Starwake" };
const intro = $("description").textContent;
const delay = ms => new Promise(resolve => setTimeout(resolve, ms));
let current, timer, demo;

// Use the same local-file playback path for the demo and library. This
// also works on static hosts without Safari's byte-range requests.
async function demoFile() {
  if (demo) return demo;
  const response = await fetch("night-orchard.mp4");
  if (!response.ok) throw Error("Could not load Night Orchard. Try again or choose a file.");
  demo = new File([await response.blob()], "Night Orchard.mp4", { type: "video/mp4" });
  return demo;
}

// Have the File ready before the tap: iOS needs user activation to open
// the share sheet, where Save Video can add a copy to Photos.
if (navigator.canShare && navigator.share) {
  const link = document.querySelector("#home a");
  demoFile().then(file => {
    const files = [file];
    if (!navigator.canShare({ files })) return;
    link.onclick = async event => {
      event.preventDefault();
      try { await navigator.share({ files }); }
      catch (error) {
        if (error.name === "AbortError") return;
        link.onclick = null;
        link.click();
      }
    };
  }).catch(() => { /* The ordinary download link still works. */ });
}

function show(panel, label, title, description) {
  for (const id of ["home", "reading", "loaded"]) $(id).hidden = id !== panel;
  $("label").textContent = label;
  $("title").textContent = title;
  $("description").textContent = description;
}

function stage(id) {
  for (const child of $("stage").children) child.toggleAttribute("hidden", child.id !== id);
}

function stopCamera(stream) {
  stream?.getTracks().forEach(track => track.stop());
}

function discardSession() {
  current?.vm?.stop();
  if (current) current.vm = null;
  $("sandbox").hidden = true;
  $("choices").replaceChildren();
  $("output").textContent = "";
  $("console").reset();
}

function reset(message = "") {
  discardSession();
  current?.worker.terminate();
  current = null;
  $("launch").hidden = true;
  $("broadcast").close();
  stopCamera(video.srcObject);
  video.pause();
  video.srcObject = null;
  for (const element of [video, still, $("proof"), $("save")]) {
    const attr = element === $("save") ? "href" : "src";
    if (element[attr]?.startsWith("blob:")) URL.revokeObjectURL(element[attr]);
    element.removeAttribute(attr);
  }
  video.load();
  $("inks").replaceChildren();
  $("inks").hidden = true;
  $("digest").textContent = "";
  $("receipt").textContent = "";
  $("error").textContent = message;
  document.querySelector("details").open = false;
  $("cover-title").textContent = "Night Orchard";
  stage("cover");
  show("home", "Demo cassette", "Night Orchard", intro);
}

function request(worker, kind, frame) {
  return new Promise((resolve, reject) => {
    const timeout = setTimeout(() => reject(Error("Reading timed out. Try the original file.")), 15000);
    worker.onmessage = ({ data }) => {
      clearTimeout(timeout);
      if (data.error) reject(Error(data.error));
      else resolve(data);
    };
    worker.onerror = () => {
      clearTimeout(timeout);
      reject(Error("Could not load the cassette decoder. Refresh and try again."));
    };
    worker.postMessage({ kind, frame }, frame?.data ? [frame.data.buffer] : []);
  });
}

async function read(job, file) {
  const { worker, kind } = job;
  if (kind === "tape") {
    $("cover-title").textContent = "Wisp snapshot";
    return request(worker, kind, file);
  }
  const canvas = document.createElement("canvas");
  const ctx = canvas.getContext("2d", { willReadFrequently: true });
  function sample(source, w, h) {
    if (canvas.width !== w || canvas.height !== h) {
      canvas.width = w;
      canvas.height = h;
    }
    ctx.drawImage(source, 0, 0, w, h);
    return request(worker, kind, ctx.getImageData(0, 0, w, h));
  }
  if (kind === "photo") {
    if (!file) {
      const response = await fetch(job.example + ".png");
      if (!response.ok) throw Error(`Could not load ${job.title}.`);
      file = await response.blob();
      if (current !== job) return;
    }
    still.src = URL.createObjectURL(file);
    await still.decode();
    if (job !== current) return;
    if (still.naturalWidth !== still.naturalHeight || still.naturalWidth > 4096) {
      throw Error("Choose an original square Wisp cassette, up to 4096 pixels wide.");
    }
    stage("still");
    return sample(still, still.naturalWidth, still.naturalHeight);
  }
  const camera = kind === "scan";
  if (camera) {
    if (!navigator.mediaDevices?.getUserMedia) throw Error("Camera access needs HTTPS and a supported browser. Try Photo library.");
    const stream = await navigator.mediaDevices.getUserMedia({
      video: { facingMode: { ideal: "environment" }, width: { ideal: 1920 }, height: { ideal: 1080 } },
      audio: false,
    });
    if (current !== job) return stopCamera(stream);
    video.srcObject = stream;
    stream.getVideoTracks()[0].onended = () => {
      if (job === current) reset("Camera disconnected. Scan again or choose a file.");
    };
  } else {
    const movie = file || await demoFile();
    if (current !== job) return;
    video.src = URL.createObjectURL(movie);
  }
  stage("video");
  await video.play();
  if (current !== job) return;
  const ratio = video.videoWidth / video.videoHeight;
  if (!camera && Math.abs(ratio - 1) > 0.03 && Math.abs(ratio - 4/3) > 0.03) {
    throw Error("Choose a square cassette movie or a 4:3 silhouette movie.");
  }
  let found = 0, last = -1;
  const start = performance.now();
  while (current === job) {
    if (video.error) throw Error("Could not play this movie. Try the original MP4.");
    if (camera && performance.now() - start > 90000) throw Error("Camera stopped after 90 seconds. Center all four pink corners and scan again.");
    if (!camera && (video.ended || video.currentTime >= 32 || performance.now() - start > 45000)) break;
    if (video.readyState < 2 || (!camera && last === video.currentTime)) {
      await delay(50);
      continue;
    }
    last = video.currentTime;
    const data = camera ? await sample(video, video.videoWidth, video.videoHeight) :
      await sample(video, 960, ratio > 1.1 ? 720 : 960);
    if (job !== current) return;
    if (data.tape) {
      if (camera) {
        stopCamera(video.srcObject);
        video.srcObject = null;
        // Don't leave a photograph of the surroundings on screen.
        $("cover-title").textContent = data.digest === silverValley ? "Night Orchard" : "Wisp snapshot";
        stage("cover");
      } else if (file) video.pause();
      return data;
    }
    if (data.found) {
      found = data.found;
      progress.value = Math.min(0.99, found / data.count);
      $("counter").textContent = `${found} ${found === 1 ? "page" : "pages"} · ${data.count} minimum`;
    }
    if (camera) $("description").textContent = data.closer ? "Move closer. Keep all four corners visible." :
      data.aligned ? "Corners found. Hold the camera steady and square to the screen." :
        "On another player, choose Send to camera. Center the four pink squares, one in each corner.";
    await delay(camera ? 75 : 45);
  }
  throw Error(found ? `Only ${found} usable pages. Try a longer or higher-quality copy.` : "No readable cassette pages. Try an original Wisp movie.");
}

function rewind(message = "") {
  discardSession();
  stage(current.media);
  $("launch").hidden = false;
  $("error").textContent = message;
  show("loaded", "Sandbox ready", current.title,
    "Play allows text, pixel graphics and multiple-choice questions. No network, files or browser access. Console only skips the program.");
}

async function turn(command) {
  const job = current, vm = job.vm;
  $("console").hidden = $("again").hidden = true;
  for (const button of $("choices").children) button.disabled = true;
  $("issue").textContent = "";
  $("rewind").textContent = "Stop";
  if (command.kind !== "answer") $("description").textContent = "Running in a private copy…";
  try {
    let reply = await vm.run(command);
    if (job !== current || vm !== job.vm) return;
    if (command.kind === "open" && command.play && reply.entry) {
      reply = await vm.run({ kind: "play" });
      if (job !== current || vm !== job.vm) return;
    }
    $("rewind").textContent = "Rewind";
    $("issue").textContent = reply.issue || "";
    stage(reply.pixels ? "screen" : job.media);
    const directional = reply.pixels && reply.choices.some(label => Object.values(arrows).includes(label[0]));
    $("description").textContent = directional ? "Use the buttons or arrow keys. The tape receives only your choice number." :
      reply.choices ? "The tape receives only your choice number." :
      command.kind === "open" && !reply.entry && reply.text == null ? "No cassette-main function. Run a form in the restored heap." :
      "Changes stay in this copy until you rewind or eject.";
    $("guest").hidden = reply.text == null && !reply.choices;
    $("role").textContent = reply.pixels ? "Tape controls" : reply.choices ? "Tape asks" : reply.condition ? "Wisp condition" : "Tape output";
    $("output").textContent = (reply.stdout ? reply.stdout.trimEnd() + "\n" : "") + (reply.question ?? reply.text ?? "");
    $("choices").replaceChildren();
    reply.choices?.forEach((label, i) => {
      const button = document.createElement("button");
      button.textContent = label;
      button.dir = "auto";
      button.onclick = () => turn({ kind: "answer", index: i + 1 });
      $("choices").append(button);
    });
    $("console").hidden = !!reply.choices;
    $("again").hidden = !reply.entry;
    if (reply.pixels) {
      screen.getContext("2d").putImageData(new ImageData(reply.pixels, screen.width, screen.height), 0, 0);
      screen.focus({ preventScroll: true });
      screen.scrollIntoView({ block: "nearest" });
    }
  } catch (error) {
    if (current === job && job.vm === vm) rewind(error.message);
  }
}

// Only focused graphical turns get shortcuts. The guest never sees a key event.
screen.onkeydown = $("choices").onkeydown = event => {
  if (screen.hidden || event.altKey || event.metaKey || event.ctrlKey) return;
  const button = Array.from($("choices").children).find(b => b.textContent[0] === arrows[event.key]);
  if (!button) return;
  event.preventDefault();
  if (!event.repeat) button.click();
};

function launch(play) {
  video.pause();
  $("launch").hidden = true;
  $("sandbox").hidden = false;
  $("error").textContent = "";
  $("label").textContent = "Sandbox · local copy";
  current.vm = session();
  return turn({ kind: "open", tape: current.tape, play });
}

async function loaded(job, data) {
  const { digest, tape, packed, canSend } = data;
  job.tape = tape;
  job.media = document.querySelector("#stage > :not([hidden])").id;
  $("png").hidden = !job.example;
  if (job.example) $("png").href = job.example + ".png";
  $("save").href = URL.createObjectURL(new Blob([tape], { type: "application/octet-stream" }));
  $("save").download = `wisp-${digest.slice(0, 8)}.tape`;
  $("digest").textContent = `SHA-256: ${digest}`;
  $("summary").textContent = packed ? `${packed.toLocaleString()} → ${tape.length.toLocaleString()} bytes · SHA-256 verified` :
    `${tape.length.toLocaleString()} bytes · Show SHA-256`;
  $("send").hidden = !canSend;
  if (digest !== silverValley) return rewind();
  show("loaded", "Tape recovered", "Silver Valley", "Opening the print shop…");
  try {
    const shop = await printShop(async form => {
      const vm = job.vm = session();
      try {
        await vm.run({ kind: "open", tape });
        return await vm.run({ kind: "eval", form });
      } finally { vm.stop(); }
    }, digest);
    if (current !== job) return;
    $("description").textContent = `${shop.tasks} tasks are waiting. Choose an ink to finish the print, or try all three from the same saved moment.`;
    $("inks").hidden = false;
    inks.forEach((ink, i) => {
      const button = document.createElement("button");
      button.textContent = ink;
      button.style.setProperty("--color", ["#e44425", "#efa113", "#424977"][i]);
      button.setAttribute("aria-pressed", false);
      button.onclick = async () => {
        video.pause();
        for (const b of $("inks").children) b.disabled = true;
        try {
          const { svg, receipt, tasks } = await shop.print(ink);
          if (current !== job) return;
          const proof = $("proof");
          if (proof.src) URL.revokeObjectURL(proof.src);
          proof.src = URL.createObjectURL(new Blob([svg], { type: "image/svg+xml" }));
          proof.alt = `Silver Valley · ${ink}`;
          $("error").textContent = "";
          stage("proof");
          for (const b of $("inks").children) b.setAttribute("aria-pressed", b === button);
          $("description").textContent = "The print shop finished your proof. Choose another ink to wake the same two tasks again.";
          $("receipt").textContent = `Simulated receipt № ${receipt} · ${tasks} tasks left`;
        } catch (error) {
          if (job === current) $("error").textContent = error.message;
        } finally {
          if (job === current) for (const b of $("inks").children) b.disabled = false;
        }
      };
      $("inks").append(button);
    });
  } catch {
    if (current === job) $("description").textContent = "Wisp could not start. The recovered tape is still available to save.";
  }
}

async function start(kind, file, example) {
  reset();
  const title = file?.name || examples[example] || "Wisp snapshot";
  const job = current = { kind, title, example, worker: new Worker("reader.js", { type: "module" }) };
  progress.value = 0;
  $("counter").textContent = kind === "scan" ? "Looking for corners…" : kind === "tape" ? "Reading tape…" : "Reading pixels…";
  show("reading", kind === "scan" ? "Camera" : "Reading cassette", kind === "scan" ? "Scan a screen" : kind === "movie" && !file ? "Night Orchard" : title,
    kind === "scan" ? "Allow camera access to scan another player." : kind === "tape" ? "Checking the Wisp tape layout." : "Recovering the saved program from the pixels and checking its checksum.");
  try {
    const data = await read(job, file);
    if (job === current) await loaded(job, data);
  } catch (error) {
    if (job !== current) return;
    const messages = {
      NotAllowedError: "Access denied. Check site permissions or choose a file from your library.",
      NotFoundError: "No camera found. Choose Photo library instead.",
      NotReadableError: "Camera busy. Close other camera apps and try again.",
      NotSupportedError: "This browser can’t play the file. Try an H.264 MP4, PNG or JPEG.",
      EncodingError: "Could not open this image. Choose a PNG or JPEG cassette.",
    };
    reset(messages[error.name] || error.message);
  }
}

$("send").onclick = async () => {
  const job = current;
  $("send").disabled = true;
  try {
    const { pages } = await request(job.worker, "send");
    if (current !== job) return;
    const ctx = document.querySelector("#broadcast canvas").getContext("2d");
    let i = 0;
    function next() {
      display(ctx, pages[i]);
      $("page").textContent = `Sending ${i+1} / ${pages.length} · Loop`;
      i = (i+1) % pages.length;
    }
    next();
    $("broadcast").showModal();
    timer = setInterval(next, 350);
  } catch (error) {
    if (job === current) $("error").textContent = error.message;
  } finally {
    $("send").disabled = false;
  }
};
$("stop").onclick = () => $("broadcast").close();
$("broadcast").onclose = () => clearInterval(timer);
$("help").onclick = () => $("guide").showModal();
$("cancel").onclick = $("eject").onclick = () => reset();
$("play").onclick = () => start("movie");
for (const example of Object.keys(examples)) {
  $(example).onclick = () => start("photo", null, example);
  if (location.hash === "#" + example) $(example).click();
}
$("start").onclick = () => launch(true);
$("inspect").onclick = () => launch(false);
$("again").onclick = () => turn({ kind: "play" });
$("rewind").onclick = () => rewind();
$("console").onsubmit = event => {
  event.preventDefault();
  turn({ kind: "eval", form: $("form").value });
};
$("open").onclick = () => $("raw").click();
$("raw").onchange = event => {
  const file = event.target.files[0];
  event.target.value = "";
  if (file) start("tape", file);
};
$("scan").onclick = () => start("scan");
$("library").onclick = () => $("file").click();
$("file").onchange = event => {
  const file = event.target.files[0];
  event.target.value = "";
  if (file) start(file.type.startsWith("video/") || /\.(mov|mp4|m4v)$/i.test(file.name) ? "movie" : "photo", file);
};
document.addEventListener("visibilitychange", () => {
  if (document.hidden && current?.kind === "scan" && !$("reading").hidden) reset();
});
window.addEventListener("pagehide", () => reset());
