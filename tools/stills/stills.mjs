// Draws moments of the card in headless Chrome, and compares them with the approved mock-up.
//
// node tools/stills/stills.mjs <out folder> <name> <width> <height> <languages> <times> [--mock <card.html>] [--from <name>] [--to <name>] [--density <n>] [--headline <text>]
//
// The languages are codes with commas between them, or `all`. Each language gets 1 picture, `<name>-<code>.jpg`, and with 1 code
// it is `<name>.jpg`.
//
// It needs `sbt web/fastLinkJS` first. With --mock (only `en` and `ko`), each row has the mock-up, the site and the difference (4 times stronger), and
// the output has the mean difference of a pixel from 0 to 255. With no --mock, it writes only the pictures of the site.
// The times are the ones of the site. The mock-up is slower at some places, so `mockTime` finds the same moment in it.
// --headline writes a text on the picture, for the preview of a shared link.
import { mkdirSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { start } from "../chrome.mjs";

const root = resolve(dirname(fileURLToPath(import.meta.url)), "../..");
const args = process.argv.slice(2);
const option = (name, other) => {
  const at = args.indexOf("--" + name);
  return at < 0 ? other : args.splice(at, 2)[1];
};
const mock = option("mock"), from = option("from", "Noah"), to = option("to", "Emma"), density = +option("density", "1"), headline = option("headline", "");
const [out, name, w, h, codes, list] = args;
const languages = codes === "all" ? readdirSync(join(root, "i18n")).filter(file => file.endsWith(".json")).map(file => file.slice(0, -5)) : codes.split(",");
const moments = [[0, 0], [2.2, 2.2], [5.2, 6.2], [6.6, 7.6], [8.1, 10.4], [9.5, 11.8], [14.9, 17.7], [22.9, 25.7], [25.1, 27.9], [25.8, 29.2], [26, 30.5], [27.4, 33.1], [27.5, 33.2], [34.3, 40]];
const mockTime = t => { const i = Math.max(1, moments.findIndex(([site]) => site >= t)), [a, p] = moments[i - 1], [b, q] = moments[i]; return p + (q - p) * (t - a) / (b - a); };
const width = +w, height = +h, times = list.split(",").map(Number);
mkdirSync(out, { recursive: true });

const linked = (() => {
  const find = folder => readdirSync(folder, { withFileTypes: true }).flatMap(entry =>
    entry.isDirectory() ? find(join(folder, entry.name)) : entry.name === "stills.js" ? [join(folder, entry.name)] : []);
  const found = find(join(root, "target/out")).filter(path => path.includes("/web-fastopt/")); // Not the build of the tests.
  if (!found.length) throw new Error("Run `sbt web/fastLinkJS` first");
  return found[0].slice(root.length);
})();

// All texts of a card in this language, for the fonts.
const textsOf = lang => {
  const { message, places, calendar, buttons } = JSON.parse(readFileSync(join(root, "i18n", lang + ".json"), "utf8"));
  return JSON.stringify({ message, places, calendar, buttons });
};

const { open, site, end } = await start(path => path === "/mock.html" && mock ? mock : join(root, path), 55000 + 3000 * languages.length);
const { send, run } = await open();
await send("Page.navigate", { url: site + "/tools/stills/stills.html" });
await new Promise(done => setTimeout(done, 400));
const pictureOf = lang => run(`
  const times = ${JSON.stringify(times)}, mockTimes = ${JSON.stringify(times.map(mockTime))}, w = ${width}, h = ${height}, d = ${density}, withMock = ${!!mock};
  const letters = ${JSON.stringify("서울 보신각 제야의 종 새해 복 많이 받으세요. 閣信普XIV0123456789 " + from + to + textsOf(lang))};
  await Promise.all(["400 40px 'Gochi Hand'", "400 40px 'Gaegu'", "400 40px 'Sign Hand'", "800 40px 'Sign Number'", "700 40px 'Sign Serif'"].map(font => document.fonts.load(font, letters)));
  await Promise.all([...document.fonts].map(font => font.family).filter((f, i, all) => all.indexOf(f) === i).map(f => document.fonts.load("400 40px " + f, letters).catch(() => {})));
  const { painter } = await import(${JSON.stringify(linked)});
  const canvas = document.createElement("canvas"); canvas.id = "card"; document.querySelector("#card").replaceWith(canvas); // Each language gets a new picture.
  const draw = painter(canvas, w, h, d, "${lang}", ${JSON.stringify(from)}, ${JSON.stringify(to)}, false);
  let other = null;
  if (withMock) {
    const frame = document.createElement("iframe");
    frame.src = "/mock.html#still=1"; frame.style.cssText = "width:1200px;height:900px"; document.body.append(frame);
    while (!frame.contentWindow.__card) await new Promise(done => setTimeout(done, 40));
    await frame.contentDocument.fonts.ready; frame.contentWindow.__card.R.size(w, h, d);
    other = { draw: (t, amb) => frame.contentWindow.__card.R.draw(t, amb, "${lang}"), canvas: frame.contentDocument.querySelector("#cv") };
  }
  const columns = withMock ? 3 : 1, sheet = document.createElement("canvas"), W = Math.round(w * d), H = Math.round(h * d);
  sheet.width = W * columns; sheet.height = (H + 4) * times.length - 4;
  const c = sheet.getContext("2d", { willReadFrequently: true }), report = [];
  times.forEach((t, i) => {
    const y = i * (H + 4);
    const old = mockTimes[i], amb = old + 3;
    draw(t, amb); c.drawImage(canvas, (columns - 1 && 1) * W, y, W, H);
    if (other) {
      other.draw(old, amb); c.drawImage(other.canvas, 0, y, W, H);
      const a = c.getImageData(0, y, W, H), b = c.getImageData(W, y, W, H), x = new ImageData(W, H);
      let sum = 0, far = 0;
      for (let k = 0; k < a.data.length; k += 4) {
        let most = 0;
        for (let q = 0; q < 3; q++) { const e = Math.abs(a.data[k + q] - b.data[k + q]); sum += e; most = Math.max(most, e); x.data[k + q] = Math.min(255, e * 4); }
        x.data[k + 3] = 255; if (most > 24) far++;
      }
      c.putImageData(x, 2 * W, y);
      report.push(t + " s: mean " + (sum / (W * H * 3)).toFixed(2) + ", far " + (100 * far / (W * H)).toFixed(2) + " %");
    }
  });
  const headline = ${JSON.stringify(headline)};
  if (headline) {
    c.font = "400 " + W * .1 + "px 'Gochi Hand'"; c.textAlign = "center"; c.lineJoin = "round";
    c.shadowColor = "rgba(6,6,30,.6)"; c.shadowBlur = 18; c.lineWidth = W * .014; c.strokeStyle = "#a82412"; c.strokeText(headline, W / 2, H * .9);
    c.shadowColor = "transparent"; c.fillStyle = "#fff6e0"; c.fillText(headline, W / 2, H * .9);
  }
  canvas.getContext("webgl2")?.getExtension("WEBGL_lose_context")?.loseContext(); // The browser has only some contexts at a time.
  return { png: sheet.toDataURL("image/jpeg", .9), report };
`);
for (const lang of languages) {
  const result = await pictureOf(lang), file = languages.length > 1 ? `${name}-${lang}` : name;
  writeFileSync(join(out, file + ".jpg"), Buffer.from(result.png.split(",")[1], "base64"));
  console.log(file + (result.report.length ? "\n  " + result.report.join("\n  ") : ": written"));
}
end(0);
