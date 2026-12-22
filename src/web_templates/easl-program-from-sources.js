import init, {
  compileProgram,
  startProgram,
  sendMidiMessage,
} from "./easl_web_compiler.js";

// The program's sources, keyed by path. Filled in by the easl compiler.
const MAIN_PATH = __EASL_MAIN_PATH__;
const FILES = __EASL_FILES__;

let compiled = null;

let audioRuntime = null;

/**
 * Loads the runtime, which compiles programs, and compiles the program, once:
 * every `startEaslProgram` runs the same compiled program.
 */
async function compile() {
  await init({
    module_or_path: new URL("./easl_web_compiler_bg.wasm", import.meta.url),
  });
  const program = compileProgram(
    MAIN_PATH,
    Object.keys(FILES),
    Object.values(FILES),
  );
  const result = { bytes: program.bytes, entryPoints: program.entryPoints };
  program.free();
  return result;
}

/**
 * Compiles the runtime that runs precompiled programs, once: the audio
 * worklet instantiates it to run a program's audio thread, which needs no
 * compiler. Only programs that play audio load it.
 */
function loadAudioRuntime() {
  audioRuntime ??= fetch(new URL("./easl_web_bg.wasm", import.meta.url))
    .then((response) => response.arrayBuffer())
    .then((bytes) => WebAssembly.compile(bytes));
  return audioRuntime;
}

/**
 * Runs the program, rendering into `canvas`, and returns it at once, to
 * control and wait on. The program is compiled the first time it's started,
 * and every later start runs the same compiled program.
 *
 * - `pause()` stops it before its next frame: its canvas keeps showing the
 *   last frame, its audio is suspended, and its clock stops, so
 *   `window-time` continues where it left off when it's resumed.
 * - `resume()` resumes it.
 * - `paused` is whether it's paused.
 * - `entryPoints` is a promise of the names of the program's `@cpu` entry
 *   points, in the order they're written, resolved once it has compiled.
 * - `finished` is a promise that resolves once the program finishes (a
 *   program with a window runs until it calls `close-window`), and rejects
 *   with a description of any compile or runtime error.
 *
 * It can be paused before it has started; it then starts paused.
 *
 * `options.entry` names the `@cpu` entry point to run; a program with only
 * one needs none, and one with several rejects `finished` without it.
 * `options.args`, if given, is an array of strings for an entry point taking
 * the program's arguments (`[args: [String]]`); one taking none ignores
 * them. `options.onPrint`, if given, is called with each line the program prints,
 * in place of the browser console. `options.onAudioError`, if given, is
 * called in its place with each error from the audio thread: a runtime
 * error in audio code stops the audio, but not the program.
 */
export function startEaslProgram(canvas, options = {}) {
  compiled ??= compile();
  let program = null;
  let paused = false;
  const finished = (async () => {
    const { bytes } = await compiled;
    program = startProgram(canvas, bytes, {
      module: loadAudioRuntime,
      workletUrl: new URL("./easl-audio-worklet.js", import.meta.url).href,
      startMidi: listenToMidi,
      entry: options.entry,
      args: options.args,
      onPrint: options.onPrint,
      onAudioError: options.onAudioError,
    });
    if (paused) program.pause();
    await program.finished;
  })();
  const entryPoints = compiled.then((compiled) => compiled.entryPoints);
  entryPoints.catch(() => {});
  return {
    pause() {
      paused = true;
      program?.pause();
    },
    resume() {
      paused = false;
      program?.resume();
    },
    get paused() {
      return paused;
    },
    entryPoints,
    finished,
  };
}

/**
 * Feeds a raw MIDI message (an array of bytes, status byte first) to the
 * program, as if a MIDI device sent it.
 */
export { sendMidiMessage };

/** Forwards every MIDI input device's messages to the program. */
async function listenToMidi() {
  if (!navigator.requestMIDIAccess) {
    console.warn("easl: this browser has no Web MIDI support");
    return;
  }
  try {
    const access = await navigator.requestMIDIAccess();
    const listen = (input) => {
      input.onmidimessage = (event) => sendMidiMessage(event.data);
    };
    access.inputs.forEach(listen);
    access.onstatechange = (event) => {
      if (event.port.type === "input" && event.port.state === "connected") {
        listen(event.port);
      }
    };
  } catch (error) {
    console.warn("easl: MIDI unavailable:", error);
  }
}
