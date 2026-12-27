// Tells how long the browser needs for each frame of the card, in the engine of Safari or in Chrome.
//
// node tools/speed/speed.mjs <safari|chrome> <width> <height>
//
// It needs `sbt web/fullLinkJS` first, and `safari` needs a Mac with Xcode. A frame must be ready in 16.7 ms for 60 frames in a
// second. A phone is some times slower than a computer, so the goal on a computer is about 4 ms. Safari needs much longer than
// Chrome to copy a canvas to the graphics chip, so measure both.
import { execFileSync, spawn } from "node:child_process";
import { createServer } from "node:http";
import { existsSync, mkdtempSync, readFileSync, readdirSync, statSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, normalize, resolve } from "node:path";
import { fileURLToPath } from "node:url";

const here = dirname(fileURLToPath(import.meta.url)), root = resolve(here, "../..");
const [engine, width, height] = process.argv.slice(2), work = mkdtempSync(join(tmpdir(), "new-year-speed-"));
const find = folder => readdirSync(folder, { withFileTypes: true }).flatMap(entry =>
  entry.isDirectory() ? find(join(folder, entry.name)) : entry.name === "stills.js" ? [join(folder, entry.name)] : []);
const [linked] = find(join(root, "target/out")).filter(path => path.includes("web-opt"));
if (!linked) throw new Error("Run `sbt web/fullLinkJS` first");

let browser;
const end = code => { browser?.kill(); process.exit(code); };
const show = ({ error, size, seconds }) => {
  if (error) { console.error(error); return end(1); }
  const sorted = list => [...list].sort((a, b) => a - b), all = sorted(seconds.flat());
  const line = (name, list) => console.log(`  ${name.padEnd(5)} mean ${(list.reduce((a, b) => a + b, 0) / list.length).toFixed(1)} ms, 95 % below ${list[Math.floor(list.length * .95)].toFixed(1)}, slowest ${list.at(-1).toFixed(1)}`);
  console.log(`${engine}, ${size.join("x")} pixels`);
  seconds.forEach((list, i) => line(`${i} s`, sorted(list)));
  line("all", all);
  console.log(`  frames over 16.7 ms: ${all.filter(x => x > 16.7).length} of ${all.length}`);
  end(0);
};
const server = createServer((request, response) => {
  if (request.method === "POST") {
    let body = "";
    return request.on("data", part => (body += part)).on("end", () => { response.end(); show(JSON.parse(body)); });
  }
  const file = join(root, normalize(new URL(request.url, "http://x").pathname));
  if (!existsSync(file) || !statSync(file).isFile()) return response.writeHead(404).end();
  response.writeHead(200, { "content-type": file.endsWith(".js") ? "text/javascript" : "text/html" }).end(readFileSync(file));
});
server.listen(0, "127.0.0.1", () => {
  const url = `http://127.0.0.1:${server.address().port}/tools/speed/speed.html?w=${width}&h=${height}&module=${encodeURIComponent(linked.slice(root.length))}`;
  if (engine === "safari") {
    execFileSync("swiftc", ["-O", join(here, "webkit.swift"), "-o", join(work, "webkit")], { stdio: "ignore" });
    browser = spawn(join(work, "webkit"), [url], { stdio: "ignore" });
  } else
    browser = spawn(process.env.CHROME ?? "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
      ["--headless=new", "--no-first-run", "--mute-audio", `--user-data-dir=${work}`, url], { stdio: "ignore" });
});
setTimeout(() => { console.error("Time limit"); end(1); }, 58000);
