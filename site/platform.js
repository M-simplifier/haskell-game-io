"use strict";

// Both photographic plates occupy one video frame. Dragging the divider
// changes only the crop. Neither clock can drift into the next frame.
const ja = document.documentElement.lang === "ja";
const text = (a,b) => ja ? a : b;
const find = selector => document.querySelector(selector);
const film = find("#film");
const media = find("video");
const canvas = find("canvas");
const ctx = canvas.getContext("2d", { alpha: false });
const seek = find("#seek");
const divider = find(".split input");
const views = [...document.querySelectorAll("[data-view]")];
const moments = [...document.querySelectorAll("[data-cue]")];
const play = find(".play");
const sound = find(".sound");
const full = find(".full");
const copy = find(".copy");
const fps = 30;
const last = Number(seek.max);

let mode = "rain";
let frame = 0;
let initial = true;
let failed = false;
let pending = null;
let loop = null;

function show(selector, enabled) {
  find(selector).toggleAttribute("hidden", !enabled);
}

function updateTransport() {
  const paused = media.paused || media.ended;
  show(".play path:first-child", paused);
  show(".play path:last-child", !paused);
  play.setAttribute("aria-label", paused ? text("再生", "Play") : text("一時停止", "Pause"));
  sound.setAttribute("aria-pressed", String(!media.muted));
  sound.setAttribute("aria-label", media.muted ? text("音を出す","Sound on") : text("消音","Mute"));
  find(".sound span").textContent = sound.getAttribute("aria-label");
  show(".mute", media.muted);
  show(".hear", !media.muted);
}

function updateTime(number) {
  frame = Math.max(0, Math.min(last, number));
  const seconds = frame / fps;
  const time = seconds.toFixed(2).padStart(5, "0");
  find(".time").textContent = time;
  seek.value = String(frame);
  seek.setAttribute("aria-valuetext", time + text(" 秒"," seconds"));
  seek.style.setProperty("--elapsed", (100 * frame / last) + "%");
  find(".hand").style.transform = "rotate(" + (frame / (last + 1) * 360) + "deg)";
  // Keep the full nine decimal places accepted by the native CLI.
  const at = Number(seconds.toFixed(9));
  const wet = mode === "dry" ? 0 : 1;
  find("#command").textContent = ".\\last-platform.exe still --at " + at +
    " --rain " + wet + " --size 1152x648 --out platform-" + frame + "-" + wet + ".png";
  copy.textContent = text("コピー", "Copy");
  moments.forEach(button => button.setAttribute("aria-pressed",
    String(frame === Number(button.dataset.cue) * fps)));
}

function draw() {
  if (failed || media.seeking || media.readyState < 2) return;
  const w = canvas.width, h = canvas.height;
  const edge = mode === "compare" ? Math.round(w * Number(divider.value) / 100)
    : mode === "dry" ? w : 0;
  const u = media.videoWidth * edge / w;
  const v = media.videoHeight / 2;
  if (edge > 0) ctx.drawImage(media, 0,v,u,v, 0,0,edge,h);
  if (edge < w) ctx.drawImage(media, u,0,media.videoWidth-u,v, edge,0,w-edge,h);
  show("canvas", true);
  show("#poster", false);
}

function stopClock() {
  if (loop === null) return;
  if (media.cancelVideoFrameCallback) media.cancelVideoFrameCallback(loop);
  else cancelAnimationFrame(loop);
  loop = null;
}

function follow() {
  if (loop !== null || media.paused || failed) return;
  function shown(seconds) {
    loop = null;
    if (media.paused || failed) return;
    if (!media.seeking) {
      updateTime(Math.floor(seconds * fps + 0.025));
      draw();
    }
    follow();
  }
  if (media.requestVideoFrameCallback) {
    loop = media.requestVideoFrameCallback((_,info) => shown(info.mediaTime));
  } else loop = requestAnimationFrame(() => shown(media.currentTime));
}

function fail() {
  failed = true;
  stopClock();
  media.pause();
  for (const name of [".premiere",".controls",".moments",".views",".split","canvas",".recipe"]) {
    show(name, false);
  }
  show("#poster", true);
  show(".failure", true);
}

function start() {
  initial = false;
  show(".premiere", false);
}

function togglePlay() {
  if (failed) return;
  start();
  if (!media.paused) { media.pause(); return; }
  if (media.ended || frame === last) {
    pending = null;
    media.currentTime = 0;
    updateTime(0);
  }
  media.play().catch(error => { if (error.name !== "AbortError") fail(); });
}

function position(number) {
  if (failed) return;
  start();
  media.pause();
  updateTime(number);
  if (media.readyState === 0) {
    if (pending === null) media.load();
    pending = frame;
    return;
  }
  pending = null;
  // A small offset selects the requested side of rounded WebM timestamps.
  media.currentTime = (frame + 0.15) / fps;
}

media.addEventListener("loadedmetadata", () => {
  if (pending !== null) position(pending);
});
media.addEventListener("loadeddata", draw);
media.addEventListener("seeked", () => { draw(); follow(); });
media.addEventListener("play", () => { updateTransport(); follow(); });
media.addEventListener("pause", () => {
  stopClock();
  if (pending === null && !media.seeking) updateTime(Math.floor(media.currentTime * fps + 0.025));
  updateTransport();
  draw();
});
media.addEventListener("ended", () => { updateTime(last); updateTransport(); draw(); });
media.addEventListener("error", fail);

seek.addEventListener("input", () => position(Number(seek.value)));
find(".premiere").addEventListener("click", () => {
  togglePlay();
  play.focus({ preventScroll:true });
});
play.addEventListener("click", togglePlay);
canvas.addEventListener("click", togglePlay);
sound.addEventListener("click", () => {
  media.muted = !media.muted;
  updateTransport();
});
moments.forEach(button => {
  button.addEventListener("click", () => position(Number(button.dataset.cue) * fps));
});
function moveSplit() {
  const split = Number(divider.value);
  find(".split").style.setProperty("--divide", split + "%");
  show(".split em:first-of-type", split > 16);
  show(".split em:last-of-type", split < 84);
  draw();
}
divider.addEventListener("input", moveSplit);
views.forEach(button => {
  button.addEventListener("click", () => {
    mode = button.dataset.view;
    views.forEach(item => item.setAttribute("aria-pressed", String(item === button)));
    show(".split",mode === "compare");
    if (initial) position(0);
    updateTime(frame);
    moveSplit();
  });
});

full.addEventListener("click", async () => {
  try {
    if (document.fullscreenElement) await document.exitFullscreen();
    else await film.requestFullscreen();
  } catch { full.hidden = true; }
});
document.addEventListener("fullscreenchange", () => {
  full.setAttribute("aria-label",document.fullscreenElement
    ? text("全画面を終了","Exit full screen") : text("全画面","Full screen"));
});
copy.addEventListener("click", async () => {
  try {
    await navigator.clipboard.writeText(find("#command").textContent);
    copy.textContent = text("コピーしました", "Copied");
  } catch {
    const range = document.createRange();
    range.selectNodeContents(find("#command"));
    getSelection().removeAllRanges();
    getSelection().addRange(range);
    copy.textContent = text("コマンドを選択しました", "Command selected");
  }
});

if (ctx && !media.error && !failed) {
  for (const name of [".controls",".premiere",".moments",".views",".copy"]) show(name,true);
  full.hidden = !document.fullscreenEnabled;
  media.muted = true;
  updateTransport();
  updateTime(0);
} else fail();
