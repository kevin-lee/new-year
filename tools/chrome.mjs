// A small web server and headless Chrome, for the tools in this folder.
import { spawn } from "node:child_process";
import { existsSync, mkdtempSync, readFileSync, statSync } from "node:fs";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { extname, join, normalize } from "node:path";

const types = {
  ".html": "text/html", ".js": "text/javascript", ".css": "text/css", ".svg": "image/svg+xml", ".png": "image/png",
  ".jpg": "image/jpeg", ".mp3": "audio/mpeg", ".woff2": "font/woff2",
};
export const sleep = ms => new Promise(done => setTimeout(done, ms));

// `fileOf` gives the file for a path. After `limit` milliseconds, everything stops with an error.
export const start = async (fileOf, limit) => {
  const server = createServer((request, response) => {
    const file = fileOf(normalize(decodeURIComponent(new URL(request.url, "http://x").pathname)));
    if (!existsSync(file) || !statSync(file).isFile()) return response.writeHead(404).end();
    const type = { "content-type": types[extname(file)] ?? "application/octet-stream", "accept-ranges": "bytes" }, data = readFileSync(file);
    // A browser asks for a part of a song, and it can go to another place in the song only with this answer.
    const [, from, to] = /^bytes=(\d+)-(\d*)$/.exec(request.headers.range ?? "") ?? [];
    if (!from || +from >= data.length) return response.writeHead(200, type).end(data);
    const last = Math.min(to ? +to : data.length - 1, data.length - 1);
    response.writeHead(206, { ...type, "content-range": `bytes ${from}-${last}/${data.length}` }).end(data.subarray(+from, last + 1));
  }).listen(0, "127.0.0.1");
  await new Promise(done => server.on("listening", done));

  const profile = mkdtempSync(join(tmpdir(), "new-year-")), portFile = join(profile, "DevToolsActivePort");
  const chrome = spawn(process.env.CHROME ?? "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
    // Chrome also gives frames to a window behind another one.
    ["--headless=new", "--no-first-run", "--mute-audio", "--disable-backgrounding-occluded-windows", "--disable-renderer-backgrounding", "--remote-debugging-port=0", `--user-data-dir=${profile}`, "about:blank"],
    { stdio: "ignore" });
  const end = code => { chrome.kill(); server.close(); process.exit(code); };
  setTimeout(() => { console.error("Time limit"); end(1); }, limit).unref();
  process.on("uncaughtException", error => { console.error(error); end(1); });
  while (!existsSync(portFile)) await sleep(50);
  await sleep(150);
  const port = readFileSync(portFile, "utf8").split("\n")[0];

  // A new tab, or a new window when another page opens it. Only the front tab of a window gets frames, so pages that work at the
  // same time need their own windows. `errors` has the errors of the page.
  const open = async opener => {
    const address = opener
      ? `ws://127.0.0.1:${port}/devtools/page/${(await opener.send("Target.createTarget", { url: "about:blank", newWindow: true })).result.targetId}`
      : (await (await fetch(`http://127.0.0.1:${port}/json/new?about:blank`, { method: "PUT" })).json()).webSocketDebuggerUrl;
    const socket = new WebSocket(address);
    await new Promise(done => (socket.onopen = done));
    let last = 0;
    const waiting = new Map(), errors = [];
    const report = text => { errors.push(text); console.error("page: " + text); };
    socket.onmessage = message => {
      const data = JSON.parse(message.data);
      if (data.id) waiting.get(data.id)?.(data);
      else if (data.method === "Runtime.exceptionThrown") report(data.params.exceptionDetails.exception?.description?.slice(0, 700) ?? "exception");
      else if (data.method === "Runtime.consoleAPICalled" && data.params.type === "error")
        report(data.params.args.map(a => a.value ?? a.description).join(" ").slice(0, 700));
      else if (data.method === "Log.entryAdded" && data.params.entry.level === "error") report(data.params.entry.text + " " + (data.params.entry.url ?? ""));
    };
    const send = (method, params = {}) =>
      new Promise(done => { waiting.set(++last, done); socket.send(JSON.stringify({ id: last, method, params })); });
    const run = async code => {
      const { result } = await send("Runtime.evaluate",
        { expression: `(async () => { ${code} })()`, awaitPromise: true, returnByValue: true });
      if (result.exceptionDetails) throw new Error(result.exceptionDetails.exception?.description);
      return result.result.value;
    };
    for (const domain of ["Runtime", "Page", "Log"]) await send(domain + ".enable");
    return { send, run, errors };
  };
  return { open, end, site: `http://127.0.0.1:${server.address().port}` };
};
