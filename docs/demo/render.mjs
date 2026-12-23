// Nerlnet demo video — frame renderer driver.
//
// Opens demo.html in headless Chrome, calls window.renderFrame(t) for every frame
// and pipes the screenshots into ffmpeg. Frames are pure functions of t, so the
// frame range is split across several Chrome instances that render in parallel.
//
//   node render.mjs --stills=2.6,9,14.2 [--out=DIR]      key-frame PNGs (1920x1080)
//   node render.mjs --video [--workers=5] [--out=DIR]     lossless 1080p60 chunks + chunks.txt
//
// Options: --ss=2 (supersampling), --shots=DIR (UI screenshots), --mb=0 (no motion blur),
//          --from/--to (frame range), --chrome=PATH.
// Author: David Leon. License: GPL-3.0.
import puppeteer from 'puppeteer-core';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';

const HERE = path.dirname(fileURLToPath(import.meta.url));
const args = Object.fromEntries(process.argv.slice(2).map(a => { const m = a.match(/^--([^=]+)(?:=(.*))?$/); return m ? [m[1], m[2] ?? '1'] : [a, '1']; }));
const CHROME = args.chrome || process.env.CHROME || '/Applications/Google Chrome.app/Contents/MacOS/Google Chrome';
const SS = Number(args.ss || 2), FPS = 60, W = 1920, H = 1080, DUR = 60;
const OUT = path.resolve(args.out || 'out');
fs.mkdirSync(OUT, { recursive: true });

const q = new URLSearchParams({ ss: String(SS) });
if (args.shots) q.set('shots', pathToFileURL(path.resolve(args.shots)).href);
if (args.mb === '0') q.set('mb', '0');
const URL_ = pathToFileURL(path.join(HERE, 'demo.html')).href + '?' + q.toString();

async function openPage() {
  const browser = await puppeteer.launch({
    executablePath: CHROME, headless: true,
    args: ['--allow-file-access-from-files', '--force-color-profile=srgb', '--hide-scrollbars', '--disable-background-timer-throttling', '--disable-renderer-backgrounding', '--ignore-gpu-blocklist', '--enable-gpu-rasterization'],
  });
  const page = await browser.newPage();
  page.on('pageerror', e => console.error('[page error]', e.message));
  page.on('console', m => { if (m.type() === 'error') console.error('[console]', m.text()); });
  await page.setViewport({ width: W * SS, height: H * SS, deviceScaleFactor: 1 });
  await page.goto(URL_, { waitUntil: 'load' });
  await page.waitForFunction('window.__ready === true', { timeout: 60000 });
  return { browser, page };
}
async function grab(page, t) {
  await page.evaluate(tt => window.renderFrame(tt), t);
  return page.screenshot({ type: 'png', optimizeForSpeed: true, clip: { x: 0, y: 0, width: W * SS, height: H * SS } });
}
const SCALE = `scale=${W}:${H}:flags=lanczos+accurate_rnd+full_chroma_int`;

function ffmpeg(argv) {
  const p = spawn('ffmpeg', argv, { stdio: ['pipe', 'inherit', 'inherit'] });
  const done = new Promise((res, rej) => p.on('close', c => c === 0 ? res() : rej(new Error('ffmpeg exited ' + c))));
  return { p, done };
}

async function stills(list) {
  const { browser, page } = await openPage();
  for (const t of list) {
    const buf = await grab(page, t);
    const name = path.join(OUT, `still_${t.toFixed(2).padStart(5, '0')}s.png`);
    const f = ffmpeg(['-y', '-loglevel', 'error', '-f', 'png_pipe', '-i', '-', '-vf', SCALE, name]);
    f.p.stdin.end(buf); await f.done;
    console.log('still', name);
  }
  await browser.close();
}

async function worker(id, f0, f1) {
  const { browser, page } = await openPage();
  const file = path.join(OUT, `chunk_${String(id).padStart(2, '0')}.mkv`);
  const f = ffmpeg(['-y', '-loglevel', 'error', '-f', 'image2pipe', '-framerate', String(FPS), '-c:v', 'png', '-i', '-',
    '-vf', `${SCALE}:out_color_matrix=bt709:out_range=tv,format=yuv444p`,
    '-c:v', 'libx264', '-preset', 'veryfast', '-crf', '0', '-color_primaries', 'bt709', '-color_trc', 'bt709', '-colorspace', 'bt709', file]);
  const t0 = Date.now();
  for (let i = f0; i < f1; i++) {
    const buf = await grab(page, i / FPS);
    if (!f.p.stdin.write(buf)) await once(f.p.stdin, 'drain');
    if ((i - f0) % 120 === 0) console.log(`[w${id}] frame ${i} (${i - f0}/${f1 - f0}) ${((Date.now() - t0) / Math.max(1, i - f0)).toFixed(0)} ms/frame`);
  }
  f.p.stdin.end(); await f.done; await browser.close();
  console.log(`[w${id}] done ${file}`);
  return file;
}

async function video() {
  const total = DUR * FPS, from = Number(args.from || 0), to = Number(args.to || total);
  const n = Number(args.workers || 5), per = Math.ceil((to - from) / n);
  const jobs = [];
  for (let k = 0; k < n; k++) { const a = from + k * per, b = Math.min(to, a + per); if (a < b) jobs.push(worker(k, a, b)); }
  const files = await Promise.all(jobs);
  fs.writeFileSync(path.join(OUT, 'chunks.txt'), files.map(f => `file '${f}'`).join('\n') + '\n');
  console.log('chunks list', path.join(OUT, 'chunks.txt'));
}

if (args.stills) await stills(args.stills.split(',').map(Number));
else if (args.video) await video();
else console.log('usage: node render.mjs --stills=t1,t2,... | --video  [--out=DIR --workers=N --ss=2 --shots=DIR --mb=0]');
