"use strict";

const ja = document.documentElement.lang === "ja";
const t = (japanese, english) => ja ? japanese : english;

for (const button of document.querySelectorAll("[data-copy]")) {
  const code = button.closest(".shell").querySelector("code");
  const original = button.textContent;
  let reset;
  button.hidden = false;
  button.addEventListener("click", async () => {
    clearTimeout(reset);
    try {
      await navigator.clipboard.writeText(code.textContent);
      button.textContent = t("コピーしました", "Copied");
    } catch {
      const range = document.createRange();
      range.selectNodeContents(code);
      const selection = window.getSelection();
      selection.removeAllRanges();
      selection.addRange(range);
      button.textContent = t("選択しました", "Selected");
    }
    reset = setTimeout(() => { button.textContent = original; }, 2400);
  });
}

function installPlayer(feature) {
  // The movie is a 2 by 2 contact sheet. A cut changes the crop on one
  // decoded frame, so no independent media clocks need to stay in sync.
  const views = ["chase", "reverse", "side", "orbit"];
  const fps = 24;
  const film = feature.querySelector("video");
  const player = feature.querySelector(".projector");
  const dialog = feature.querySelector("dialog");
  const slider = player.querySelector("input");
  const last = Number(slider.max);
  const timer = player.querySelector("[data-time]");
  const controls = player.querySelectorAll("[data-play]");
  const toggleSize = player.querySelector(".expand");
  const sound = player.querySelector(".sound");
  const status = player.querySelector(".status");
  const jump = document.querySelector("[data-jump]");
  const command = document.querySelector("[data-capture]");
  const captureLink = feature.querySelector(".render-link");
  const slots = Array.from(player.querySelectorAll(".display, [data-camera]"), (element, index) => {
    const canvas = element.querySelector("canvas");
    return {
      index, element, canvas,
      ctx: canvas.getContext("2d", { alpha: false }),
      photo: element.querySelector("img"),
      label: element.querySelector(".view-tag"),
    };
  });
  let frame = 0;
  let requested = null;
  let broken = false;
  let repaint = 0;

  function displayTime(n) {
    frame = Math.min(last, Math.max(n, 0));
    const seconds = (frame / fps).toFixed(2).padStart(5, "0");
    const camera = views[slots[0].index];
    const at = frame % fps === 0 ? frame / fps : frame + "/" + fps;
    player.classList.toggle("at-start", frame === 0);
    slider.value = frame;
    slider.setAttribute("aria-valuetext", seconds + t(" 秒", " seconds"));
    slider.style.setProperty("--played", frame / last * 100 + "%");
    timer.textContent = seconds;
    command.textContent = "cabal run gameio -- capture --at " + at + " --views " + camera
      + " --size 960x540 --out shot-" + camera + "-" + frame;
  }

  function paint() {
    const w = film.videoWidth / 2;
    const h = film.videoHeight / 2;
    for (const { index, ctx, canvas } of slots) {
      ctx.drawImage(film, (index % 2) * w, Math.floor(index / 2) * h, w, h,
        0, 0, canvas.width, canvas.height);
      canvas.hidden = false;
    }
  }

  function switchTo(slot) {
    const main = slots[0];
    [main.index, slot.index] = [slot.index, main.index];
    for (const { index, photo, label, element } of [main, slot]) {
      photo.classList.toggle("east", index % 2 === 1);
      photo.classList.toggle("south", index >= 2);
      const name = views[index].toUpperCase();
      label.textContent = "0" + (index + 1) + "  " + name;
      if (element.matches("button")) element.dataset.camera = views[index];
    }
    if (!broken && film.readyState >= 2) paint();
    displayTime(frame);
  }

  function message(text) {
    status.hidden = !text;
    status.textContent = text;
  }

  function mediaError() {
    if (broken) return;
    broken = true;
    film.pause();
    for (const slot of slots) slot.canvas.hidden = true;
    for (const control of controls) control.hidden = true;
    slider.disabled = true;
    sound.disabled = true;
    jump.hidden = true;
    displayTime(0);
    message(t("映像を読み込めないため静止画を表示中です。MP4 版は「試してみる」から保存できます。", "Showing stills. Find the MP4 in Get started."));
  }

  function reflectPlayback() {
    const playing = !film.paused && !film.ended;
    player.classList.toggle("playing", playing);
    for (const control of controls) {
      control.setAttribute("aria-label", playing ? t("一時停止", "Pause") : t("再生", "Play"));
    }
  }

  function showFrame(n) {
    if (broken || film.readyState < 2 || film.seeking) return;
    paint();
    displayTime(n);
    message("");
  }

  function seek(n) {
    film.pause();
    requested = Math.min(last, Math.max(n, 0));
    if (film.readyState < 2) message(t("映像を読み込んでいます…", "Loading film…"));
    // Seek inside the exposure, away from container timestamp rounding.
    film.currentTime = (requested + .25) / fps;
    if (film.readyState === 0 && film.networkState === 1) film.load();
  }

  film.addEventListener("loadedmetadata", () => {
    if (requested !== null) film.currentTime = (requested + .25) / fps;
  });
  film.addEventListener("seeked", () => {
    if (requested === null || film.seeking) return;
    showFrame(requested);
    requested = null;
  });
  film.addEventListener("play", reflectPlayback);
  film.addEventListener("pause", reflectPlayback);
  film.addEventListener("ended", () => { reflectPlayback(); showFrame(last); });
  film.addEventListener("waiting", () => message(t("映像を読み込んでいます…", "Loading film…")));
  film.addEventListener("error", mediaError);
  if (film.requestVideoFrameCallback) {
    function present(_, metadata) {
      if (!film.paused && requested === null) showFrame(Math.round(metadata.mediaTime * fps));
      film.requestVideoFrameCallback(present);
    }
    film.requestVideoFrameCallback(present);
  } else {
    function refresh() {
      if (!film.paused) {
        if (requested === null) showFrame(Math.floor(film.currentTime * fps));
        repaint = requestAnimationFrame(refresh);
      }
    }
    film.addEventListener("playing", () => {
      cancelAnimationFrame(repaint);
      refresh();
    });
  }

  for (const slot of slots.slice(1)) slot.element.addEventListener("click", () => switchTo(slot));
  for (const control of controls) {
    control.hidden = false;
    control.addEventListener("click", () => {
      if (!film.paused) return film.pause();
      if (frame === last) film.currentTime = 0;
      film.play().catch((error) => {
        if (error.name !== "AbortError") mediaError();
      });
    });
  }
  function reflectVolume() {
    player.classList.toggle("audible", !film.muted);
    sound.setAttribute("aria-label", film.muted ? t("音を出す", "Unmute") : t("消音する", "Mute"));
  }
  film.muted = true;
  sound.addEventListener("click", () => { film.muted = !film.muted; });
  film.addEventListener("volumechange", reflectVolume);
  slider.addEventListener("input", () => seek(slider.valueAsNumber));
  jump.addEventListener("click", () => {
    switchTo(slots.find(slot => views[slot.index] === "chase"));
    seek(Number(jump.dataset.jump));
    player.scrollIntoView({ block: "center" });
    slider.focus({ preventScroll: true });
  });
  if (dialog.showModal) {
    toggleSize.addEventListener("click", () => {
      if (dialog.open) return dialog.close();
      dialog.append(player);
      toggleSize.setAttribute("aria-label", t("閉じる", "Close player"));
      dialog.showModal();
      toggleSize.focus();
    });
    dialog.addEventListener("close", () => {
      feature.querySelector("#screen").append(player);
      toggleSize.setAttribute("aria-label", t("拡大する", "Enlarge player"));
      toggleSize.focus({ preventScroll: true });
    });
  } else {
    toggleSize.hidden = true;
  }
  document.addEventListener("visibilitychange", () => { if (document.hidden) film.pause(); });
  captureLink.addEventListener("click", () => film.pause());
  document.querySelector("#capture [data-copy]").addEventListener("click", () => film.pause());

  for (const node of [jump, captureLink, feature.querySelector(".angles"),
    feature.querySelector(".transport"), feature.querySelector(".instructions")]) {
    node.hidden = false;
  }
  displayTime(0);
  if (film.error) mediaError();
  film.querySelector("source:last-child").addEventListener("error", mediaError);
}

const feature = document.querySelector(".feature");
if (feature) installPlayer(feature);

const sunbreak = document.querySelector(".sunbreak-image");
if (sunbreak) {
  const divider = sunbreak.querySelector("input");
  const before = sunbreak.querySelector(".sunbreak-plain");
  function compare() {
    const amount = divider.value + "%";
    sunbreak.style.setProperty("--sunbreak-cut", amount);
    divider.setAttribute("aria-valuetext", t("処理前の画像 " + amount, amount + " before Relief"));
  }
  compare();
  divider.addEventListener("input", compare);
  before.hidden = divider.hidden = false;
}

const plates = document.querySelector(".plates");
if (plates) {
  const links = plates.querySelectorAll("[data-plate]");
  const image = plates.querySelector("#plate");
  const choose = (link) => {
    for (const item of links) item.removeAttribute("aria-current");
    link.setAttribute("aria-current", "true");
    image.src = link.href;
    image.alt = link.dataset.alt;
  };
  for (const link of links) {
    link.addEventListener("click", (event) => {
      if (event.metaKey || event.ctrlKey || event.shiftKey || event.altKey || event.button) return;
      event.preventDefault();
      choose(link);
    });
  }

  const slice = document.querySelector(".comparison input");
  slice.hidden = false;
  slice.addEventListener("input", () => {
    slice.parentNode.style.setProperty("--cut", slice.value + "%");
  });

  const chapters = Array.from(document.querySelectorAll(".summary li a"), link =>
    [link, document.querySelector(link.hash)]);
  function markChapter() {
    const active = chapters.filter(([, section]) =>
      section.getBoundingClientRect().top <= innerHeight * .3).pop();
    for (const [link] of chapters) {
      if (active && link === active[0]) link.setAttribute("aria-current", "location");
      else link.removeAttribute("aria-current");
    }
  }
  window.addEventListener("scroll", markChapter, { passive: true });
  markChapter();
}
const plot = document.querySelector(".plot");
if (plot) {
  const input = plot.querySelector("input");
  const reading = document.querySelector(".reading");
  const high = plot.querySelector("svg").viewBox.baseVal.height;
  const points = plot.querySelector("polyline").points;
  function inspect() {
    const index = input.valueAsNumber;
    const seconds = Number(plot.dataset.start) + index / Number(plot.dataset.fps);
    const ms = points.getItem(index).y;
    plot.style.setProperty("--x", 100 * index / Number(input.max) + "%");
    plot.style.setProperty("--y", 100 * ms / high + "%");
    reading.textContent = seconds.toFixed(3) + " s   /   GPU " + ms.toFixed(3) + " ms";
    input.setAttribute("aria-valuetext", reading.textContent);
  }
  plot.classList.add("active");
  input.hidden = reading.hidden = false;
  input.addEventListener("input", inspect);
  inspect();
}
