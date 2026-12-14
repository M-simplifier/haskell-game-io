const assert = require("node:assert/strict");
const { once } = require("node:events");
const { readFile, mkdir, stat } = require("node:fs/promises");
const { createReadStream } = require("node:fs");
const { createServer } = require("node:http");
const { extname, join, resolve, sep } = require("node:path");
const { chromium } = require("playwright");

const site = resolve(__dirname, "../../site");
const prefix = "/haskell-game-io/";
const previews = process.argv[2];
const mediaTypes = {
  ".html": "text/html; charset=utf-8",
  ".css": "text/css; charset=utf-8",
  ".js": "text/javascript; charset=utf-8",
  ".svg": "image/svg+xml",
  ".ico": "image/x-icon",
  ".webp": "image/webp",
  ".png": "image/png",
  ".mp4": "video/mp4",
  ".webm": "video/webm",
  ".csv": "text/csv; charset=utf-8",
};

// Use the project subpath and byte ranges, including for the very first seek.
const server = createServer(async (req, res) => {
  try {
    const path = decodeURIComponent(new URL(req.url, "http://localhost").pathname);
    const file = resolve(site, path.slice(prefix.length) || "index.html");
    if (!path.startsWith(prefix) || !file.startsWith(site + sep)) return res.writeHead(404).end();
    const { size } = await stat(file);
    const range = /^bytes=(\d+)-(\d*)$/.exec(req.headers.range || "");
    const start = range ? Number(range[1]) : 0;
    const end = range?.[2] ? Math.min(Number(range[2]), size - 1) : size - 1;
    if (start > end) return res.writeHead(416).end();
    res.setHeader("Content-Type", mediaTypes[extname(file)]);
    res.setHeader("Accept-Ranges", "bytes");
    res.setHeader("Content-Length", end - start + 1);
    if (range) res.setHeader("Content-Range", `bytes ${start}-${end}/${size}`);
    res.writeHead(range ? 206 : 200);
    if (req.method === "HEAD") return res.end();
    const stream = createReadStream(file, { start, end });
    res.on("close", () => stream.destroy());
    stream.on("error", () => res.destroy());
    stream.pipe(res);
  } catch {
    res.writeHead(404).end();
  }
});

const routes = ["index.html", "en.html", "implementation.html", "implementation-en.html"];
const languages = ["ja", "en", "ja", "en"];
const legacyHome = ["question", "features", "how", "projects", "evidence", "start"];
const legacyNotes = ["overview", "memory", "space", "input", "shaders", "gpu", "audio", "ffi", "assets", "validation", "performance"];

async function links(page) {
  assert.doesNotMatch(await page.locator('body').innerText(), /@content|@results|@benchmark|\{\{/);
  const broken = await page.evaluate(async () => {
    const cache = new Map();
    const issues = [];
    for (const anchor of document.querySelectorAll("a[href], link[rel=icon]")) {
      const url = new URL(anchor.href);
      if (url.origin !== location.origin) continue;
      const id = decodeURIComponent(url.hash.slice(1));
      url.hash = "";
      if (!cache.has(url.href)) {
        const html = url.pathname.endsWith("/") || url.pathname.endsWith(".html");
        const response = await fetch(url, { method: html ? "GET" : "HEAD" });
        const ids = response.ok ? new Set() : null;
        if (html && ids) {
          const doc = new DOMParser().parseFromString(await response.text(), "text/html");
          for (const element of doc.querySelectorAll("[id]")) {
            if (ids.has(element.id)) issues.push("Duplicate id " + element.id);
            ids.add(element.id);
          }
        }
        cache.set(url.href, ids);
      }
      const target = cache.get(url.href);
      if (!target || (id && !target.has(id))) issues.push(anchor.getAttribute("href"));
    }
    return issues;
  });
  assert.deepEqual(broken, [], "Broken project-page links");
  const sources = await page.locator('a[href*="/haskell-game-io/"]').evaluateAll((anchors) => anchors.map((a) => a.href));
  for (const url of sources) {
    const match = new URL(url).pathname.match(/^\/M-simplifier\/haskell-game-io\/(blob|tree)\/(?:main|v\d+(?:\.\d+){3})\/(.+)$/);
    if (match) {
      const info = await stat(resolve(site, "..", match[2]));
      assert.equal(info.isFile(), match[1] === "blob", url);
    }
  }
}

async function verifyLayout(page, width) {
  const extent = await page.evaluate(() => Math.max(document.body.scrollWidth, document.documentElement.scrollWidth));
  assert.ok(extent <= width, `Content overflows ${width}px (${extent}px)`);
  assert.equal(await page.locator("h1").count(), 1);
  assert.equal(await page.locator("main").count(), 1);
}

async function showFrame(page, frame) {
  await page.waitForFunction((index) => {
    const film = document.querySelector("video");
    const canvas = document.querySelector(".display canvas");
    return !canvas.hidden && !film.seeking && film.paused
      && Number(document.querySelector(".track input").value) === index
      && Math.floor(film.currentTime * 24) === index
      && document.querySelector("[data-time]").textContent === (index / 24).toFixed(2).padStart(5, "0");
  }, frame);
}

async function checkPlayer(page, device) {
  const toggle = page.locator(".toggle");
  const film = page.locator("video");
  const capture = page.locator("[data-capture]");
  const slider = page.locator(".track input");
  const sound = page.locator(".sound");
  const still = page.locator(".display .mosaic");
  assert.ok(await film.evaluate((v) => v.muted && v.paused));
  await page.locator("[data-camera=side]").press("Enter");
  assert.ok(await still.evaluate((image) => image.classList.contains("south")));
  assert.match(await capture.textContent(), /--at 0 --views side/);
  await sound.click();
  assert.ok(await film.evaluate((v) => !v.muted && v.paused));
  await sound.click();
  assert.ok(await film.evaluate((v) => v.muted));

  // A cold seek must work without an initial play gesture.
  await slider.press("ArrowRight");
  await showFrame(page, 1);
  assert.match(await capture.textContent(), /--at 1\/24 --views side/);
  await slider.press("End");
  await showFrame(page, 479);
  await page.locator("[data-jump]").click();
  await showFrame(page, 360);
  assert.match(await capture.textContent(), /--at 15 --views chase/);
  const timestamp = await film.evaluate((v) => v.currentTime);
  await page.locator("[data-camera=reverse]").click();
  assert.equal(await film.evaluate((v) => v.currentTime), timestamp);
  assert.match(await capture.textContent(), /--at 15 --views reverse/);

  // Test the actual crop and seek, in addition to the labels.
  assert.ok(await page.evaluate(() => {
    const film = document.querySelector("video");
    const canvas = document.querySelector(".display canvas");
    const expected = document.createElement("canvas");
    expected.width = canvas.width;
    expected.height = canvas.height;
    expected.getContext("2d", { alpha: false }).drawImage(film,
      film.videoWidth / 2, 0, film.videoWidth / 2, film.videoHeight / 2,
      0, 0, expected.width, expected.height);
    const pixels = (target) => target.getContext("2d").getImageData(0, 0, target.width, target.height).data;
    const a = pixels(canvas);
    const b = pixels(expected);
    let error = 0;
    for (let i = 0; i < a.length; i += 8) error += Math.abs(a[i] - b[i]);
    return error * 8 / a.length < 1;
  }), "The main canvas must show the matching camera tile");
  await page.locator(".expand").click();
  assert.ok(await page.locator("dialog").isVisible());
  if (device !== "narrow") {
    await page.screenshot({ path: join(previews, `viewer-${device}.png`) });
  }
  await page.keyboard.press("Escape");
  await page.locator("#screen .toggle").waitFor();
  assert.equal(await film.evaluate((v) => v.currentTime), timestamp);
  await toggle.click();
  await page.waitForFunction(() => !document.querySelector("video").paused && Number(document.querySelector(".track input").value) > 360);
  await page.locator("[data-camera=orbit]").click();
  await page.locator(".render-link").click();
  assert.ok(await film.evaluate((v) => v.paused));
  assert.match(await capture.textContent(), /--views orbit/);
  await page.locator("#capture [data-copy]").click();
  await page.waitForFunction(() => document.querySelector("#capture [data-copy]").textContent !== "コピー");
  await page.locator("summary").click();
  assert.ok(await page.locator("details").evaluate((element) => element.open));
}

async function checkSunbreak(page) {
  const view = page.locator(".sunbreak-image");
  const cut = view.locator("input");
  const plain = view.locator(".sunbreak-plain");
  assert.ok(await plain.isVisible());
  assert.equal(await cut.inputValue(), "50");
  assert.deepEqual(await view.locator("img").evaluateAll(images =>
    images.map(img => [img.naturalWidth, img.naturalHeight])), [[1600, 900], [1600, 900]]);
  await cut.press("Home");
  const hidden = await plain.evaluate(img => getComputedStyle(img).clipPath);
  await cut.press("End");
  assert.notEqual(await plain.evaluate(img => getComputedStyle(img).clipPath), hidden);
  assert.match(await cut.getAttribute("aria-valuetext"), /100%/);
}

async function checkPlates(page, device) {
  const beacon = page.locator("#beacon video");
  assert.ok(await beacon.evaluate(v => v.paused && v.muted && v.loop && v.controls));
  await beacon.evaluate(v => v.play());
  await page.waitForFunction(() => document.querySelector("#beacon video").currentTime > 0.2);
  assert.deepEqual(await beacon.evaluate(v => {
    v.pause();
    return [v.videoWidth, v.videoHeight, Math.round(v.duration)];
  }), [960, 720, 12]);
  if (device !== "narrow") await page.locator("#beacon").screenshot({ path: join(previews, `beacon-${device}.png`) });
  const clean = (text) => text.replace(/\s+/g, "");
  const snippets = await page.locator("[data-source]").evaluateAll((elements) =>
    elements.map((el) => [el.dataset.source, el.textContent]));
  assert.equal(snippets.length, 3);
  for (const [path, snippet] of snippets) {
    const source = await readFile(resolve(site, "..", path), "utf8");
    assert.ok(clean(source).includes(clean(snippet)), "Stale Haskell excerpt from " + path);
  }
  const image = page.locator("#plate");
  const chart = page.locator(".plot input");
  const csv = await readFile(resolve(site, "assets/tidal-glass.csv"), "utf8");
  const intervals = csv.trim().split(/\r?\n/).slice(1).map((row) => Number(row.split(",")[2]));
  const graph = await page.locator(".plot polyline").evaluate((line) => Array.from(line.points, (p) => p.y));
  assert.equal(graph.length, intervals.length);
  for (let i = 0; i < graph.length; i++) {
    assert.ok(Math.abs(graph[i] * 1e6 - intervals[i]) < 502, "GPU graph disagrees with source data");
  }
  await chart.press("End");
  assert.ok((await page.locator(".reading").textContent()).endsWith((intervals.at(-1) / 1e6).toFixed(3) + " ms"));
  await chart.press("Home");
  assert.ok((await page.locator(".reading").textContent()).endsWith((intervals[0] / 1e6).toFixed(3) + " ms"));
  const cut = page.locator(".comparison input");
  await cut.press("End");
  assert.equal(await cut.evaluate((selector) => selector.parentNode.style.getPropertyValue("--cut")), "100%");
  await cut.press("Home");
  assert.equal(await cut.evaluate((selector) => selector.parentNode.style.getPropertyValue("--cut")), "0%");
  const original = await image.getAttribute("alt");
  for (const name of ["Strait", "Orrery", "Crossing", "Bloom", "Final"]) {
    const choice = page.locator(`[data-plate=${name}]`);
    await choice.press("Enter");
    await image.evaluate((img) => img.decode());
    assert.equal(await page.locator("[data-plate][aria-current]").count(), 1);
    assert.equal(await choice.getAttribute("aria-current"), "true");
    assert.equal(await image.evaluate((img) => img.src), await choice.evaluate((a) => a.href));
    if (name === "Orrery") {
      assert.notEqual(await image.getAttribute("alt"), original);
      if (device !== "narrow") await page.locator(".plates").screenshot({ path: join(previews, `plates-${device}.png`) });
    }
  }
  assert.equal(await image.getAttribute("alt"), original);
}


async function station(page, device) {
  const media = page.locator("#film video");
  const command = page.locator("#command");
  assert.ok(await media.evaluate(v => v.muted && v.paused));
  assert.ok(await page.locator("#poster").isVisible());
  await page.locator('[data-cue="12"]').click();
  await page.waitForFunction(() => {
    const v = document.querySelector("#film video");
    return !document.querySelector("#film canvas").hidden && v.paused && !v.seeking &&
      Math.floor(v.currentTime * 30) === 360;
  });
  await page.locator('[data-view="compare"]').click();
  const split = page.locator(".split input");
  await split.press("Home");
  await split.press("ArrowRight");
  assert.equal(await split.inputValue(), "1");
  await split.evaluate(el => {
    el.value = "45";
    el.dispatchEvent(new Event("input"));
  });
  assert.ok(await page.evaluate(() => {
    const target = document.querySelector("#film canvas");
    const video = document.querySelector("#film video");
    const ref = document.createElement("canvas");
    const w = ref.width = target.width, h = ref.height = target.height;
    const c = ref.getContext("2d");
    c.drawImage(video,0,video.videoHeight/2,video.videoWidth,video.videoHeight/2,0,0,w,h);
    const dry = c.getImageData(0,0,w,h).data;
    c.drawImage(video,0,0,video.videoWidth,video.videoHeight/2,0,0,w,h);
    const wet = c.getImageData(0,0,w,h).data;
    const output = target.getContext("2d").getImageData(0,0,w,h).data;
    let difference = 0, error = 0, samples = 0;
    for(let i=0;i<output.length;i+=28) {
      const ratio = (i/4%w)/w;
      if (Math.abs(ratio-0.45)<0.01) continue;
      const expected = ratio<0.45 ? dry : wet;
      difference += Math.abs(dry[i] - wet[i]);
      error += Math.abs(output[i] - expected[i]);
      samples++;
    }
    return difference / samples > 0.5 && error / samples < 1.3;
  }), "The divider must reveal the actual second take");
  assert.match(await command.textContent(), /--at 12 --rain 1/);
  await page.locator('[data-view="dry"]').click();
  assert.match(await command.textContent(), /--at 12 --rain 0/);
  await page.locator("#seek").press("End");
  await page.waitForFunction(() => {
    const v = document.querySelector("#film video");
    return !v.seeking && Math.floor(v.currentTime*30) === 719;
  });
  await page.locator(".play").click();
  await page.waitForFunction(() => {
    const v = document.querySelector("#film video");
    return !v.paused && v.currentTime > 0.1 && v.currentTime < 3;
  });
  await page.locator('[data-view="rain"]').click();
  assert.ok(await media.evaluate(v=>!v.paused));
  await page.locator(".sound").click();
  assert.ok(await media.evaluate(v=>!v.muted));
  await page.locator(".sound").click();
  await page.locator(".play").click();
  assert.ok(await media.evaluate(v=>v.paused && v.muted));
  await page.locator('[data-cue="4"]').click();
  await page.locator('[data-view="compare"]').click();
  await page.waitForFunction(() => {
    const v = document.querySelector("#film video");
    return !v.seeking && Math.floor(v.currentTime * 30) === 120;
  });
  if (device === "desktop" || device === "mobile") {
    await page.locator("#film").screenshot({path:join(previews,'compare-'+device+'.png')});
  }
}

async function check() {
  await mkdir(previews, { recursive: true });
  server.listen(0, "127.0.0.1");
  await once(server, "listening");
  const origin = `http://127.0.0.1:${server.address().port}`;
  const root = origin + prefix;
  const browser = await chromium.launch({
    headless: true,
    executablePath: process.env.CHROMIUM_EXECUTABLE_PATH || undefined,
    args: ["--mute-audio"],
  });
  try {
    for (const [device, width, height] of [
      ["desktop", 1440, 960],
      ["tablet", 820, 1060],
      ["mobile", 390, 844],
      ["narrow", 320, 760],
    ]) {
      const page = await browser.newPage({
        viewport: { width, height },
        hasTouch: device !== "desktop",
        isMobile: device !== "desktop",
        reducedMotion: "reduce",
      });
      const errors = [];
      page.on("request", (request) => {
        if (new URL(request.url()).origin !== origin) errors.push(request.url());
      });
      page.on("pageerror", (error) => errors.push(error.message));
      page.on("console", (message) => {
        if (message.type() === "error") errors.push(message.text());
      });
      for (const [i, route] of routes.entries()) {
        const notes = i >= 2;
        const name = route.slice(0, -5);
        await page.mouse.move(0, 0);
        const response = await page.goto(root + route);
        assert.ok(response.ok(), route);
        await page.locator("img").evaluateAll((images) => Promise.all(images.map((image) => {
          image.loading = "eager";
          return image.decode();
        })));
        assert.equal(await page.locator("html").getAttribute("lang"), languages[i]);
        await verifyLayout(page, width);
        await links(page);
        for (const id of notes ? legacyNotes : legacyHome) {
          assert.equal(await page.locator("#" + id).count(), 1, `Missing bookmark ${id}`);
        }
        if (device === "desktop" || device === "mobile") {
          await page.screenshot({ path: join(previews, `${name}-${device}.png`) });
          if (languages[i] === "ja") {
            await page.screenshot({ path: join(previews, `${name}-${device}-full.png`), fullPage: true });
          }
        }
        if (!notes) await checkSunbreak(page);
        if (i === 0) await checkPlayer(page, device);
        if (i === 2) await checkPlates(page, device);
        await verifyLayout(page, width);
        await page.locator(".language").click();
        assert.equal(await page.locator("html").getAttribute("lang"), languages[i ^ 1]);
        assert.deepEqual(errors, [], route + " browser errors or third-party requests");
        console.log(`${route} at ${width}px: links, layout and console OK`);
      }
      for (const [entry,lang] of [["last-platform","ja"],["last-platform-en","en"]]) {
        await page.goto(root + entry + ".html");
        assert.equal(await page.locator("html").getAttribute("lang"), lang);
        await page.locator("#poster").evaluate(image=>image.decode());
        await verifyLayout(page,width);
        await links(page);
        if (device === "desktop" || device === "mobile") {
          await page.screenshot({path:join(previews,entry+"-"+device+".png"),fullPage:true});
        }
        if (lang === "ja") await station(page,device);
        await verifyLayout(page,width);
        assert.deepEqual(errors, [], entry);
      }
      await page.close();
    }
    const plain = await browser.newPage({ javaScriptEnabled: false });
    for (const [i, route] of routes.entries()) {
      await plain.goto(root + route);
      if (i < 2) {
        assert.ok(await plain.locator(".display img").isVisible());
        assert.ok(await plain.locator("noscript a").isVisible());
        assert.ok(await plain.locator(".transport").isHidden());
        assert.ok(await plain.locator("#start pre").isVisible());
      } else {
        assert.equal(await plain.locator(".steps a").count(), 5);
        assert.ok(await plain.locator("#validation").isVisible());
      }
      assert.equal(await plain.locator("[data-copy]:visible").count(), 0);
    }
    await plain.goto(root + "last-platform.html");
    assert.ok(await plain.locator("#poster").isVisible());
    assert.ok(await plain.locator("a[href$='.mp4']").isVisible());
    assert.ok(await plain.locator(".controls").isHidden());
    await plain.close();
    const blocked = await browser.newPage();
    await blocked.route(/\.webm$/, (route) => route.abort());
    await blocked.goto(root);
    await blocked.locator(".toggle").click();
    await blocked.locator(".status").waitFor();
    await blocked.locator(".toggle").waitFor({ state: "hidden" });
    await blocked.locator("[data-camera=side]").click();
    assert.match(await blocked.locator("[data-capture]").textContent(), /--at 0 --views side/);
    assert.ok(await blocked.locator(".display img").isVisible());
    await blocked.goto(root + "last-platform.html");
    await blocked.locator(".premiere").click();
    await blocked.locator(".failure").waitFor();
    assert.ok(await blocked.locator("#poster").isVisible());
    assert.ok(await blocked.locator(".controls").isHidden());
    await blocked.close();
    console.log("Camera cuts, cold seek, playback, mute, plate selection and fallbacks OK");
  } finally {
    await browser.close();
  }
}

check().catch((error) => {
  console.error(error);
  process.exitCode = 1;
}).finally(() => server.close());
