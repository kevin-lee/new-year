// Clicks through the built site in headless Chrome, as a sender and as a receiver.
//
// node tools/flow.mjs <dist folder> <out folder> <flow|focus|lost|broken|kept|silent|away|links|long|memory|languages|site|speed> <width> <height> [calm] [--lang ko] [--slow <n>]
//
// flow:  the form, the link, the card, Skip, Watch again and Send your own. It checks each step and writes screenshots.
// focus: the keyboard focus after Skip, at the end of the card and after a copy, and what a screen reader hears about the copy.
// lost:  the browser takes the WebGL context of the picture away and gives it back, or does not give it back.
// broken: the drawing fails in the first frame, while the card plays, or after a loss of the context. The visitor gets the letter,
//        and its heading gets the focus when no control has it.
//        A browser with no `roundRect` plays the card.
// kept:  the drawing fails while the visitor uses the form, the link or a pop-up. The focus, the typed text and the pop-up stay.
// silent: the browser has no Web Audio, refuses it, or each sound fails. The card plays with no sound.
// away:  the visitor leaves the page and comes back, with and without a loss of the context. The card must not skip a part.
// links: the small link for LinkedIn and Discord: the copy, the card that it opens, and the way from there to a new card.
// long:  a link that is too long for a QR code: the page tells it, the link opens the card, and shorter names get a code again.
// memory: plays the whole card, and checks that the canvases that the drawing no longer needs are gone.
// languages: a card in each language of the folder `i18n`: the words, the direction and the fonts of the message, the places and the
//        buttons, in the card and in the letter. Each text is inside of the page, and covers no other one. The lines of the letter do
//        not touch each other. It writes 2 pictures for each language: the rocket and the letter.
// site: the site in each language: the form, the page with the link and the pop-ups. The language and the direction of the page, the
//        fonts of the hand-written texts, and the hints, which must fit in their inputs. No text is wider than its place. It writes
//        3 pictures for each language: the form, the languages of the site and the link.
// speed: plays the whole card, and tells the frames per second of each part.
// --slow makes the processor n times slower. The graphics chip keeps its speed, so this is not the speed of a phone. See `tools/speed`.
// calm:  the visitor asked the device for less motion. The card moves also then.
import { mkdirSync, readdirSync, readFileSync, writeFileSync } from "node:fs";
import { join, resolve } from "node:path";
import { sleep, start } from "./chrome.mjs";

const args = process.argv.slice(2), at = args.indexOf("--lang"), lang = at < 0 ? "en" : args.splice(at, 2)[1];
const slowAt = args.indexOf("--slow"), slow = slowAt < 0 ? 1 : +args.splice(slowAt, 2)[1];
const [dist, out, what, w, h, calm] = args, width = +w, height = +h, phone = width < 500;
mkdirSync(out, { recursive: true });
const { open, end, site } = await start(path => join(resolve(dist), path === "/" ? "index.html" : path === "/card" ? "card.html" : path), { languages: 290000, site: 150000 }[what] ?? 58000);
const first = await open(), { send, run, errors } = first;
await send("Emulation.setDeviceMetricsOverride", { width, height, deviceScaleFactor: phone ? 3 : 2, mobile: phone });
await send("Emulation.setEmulatedMedia", { features: [{ name: "prefers-reduced-motion", value: calm ? "reduce" : "no-preference" }] });
await send("Emulation.setLocaleOverride", { locale: lang });
const name = `${what}-${width}x${height}-${lang}${calm ? "-calm" : ""}`;
let failed = 0, count = 0;
const check = (label, ok, detail = "") => { if (!ok) failed++; console.log(`${ok ? "ok  " : "FAIL"} ${label}${ok || !detail ? "" : ": " + detail}`); };
const shot = async label => {
  const { result } = await send("Page.captureScreenshot", { format: "jpeg", quality: 85 });
  writeFileSync(join(out, `${name}-${++count}-${label}.jpg`), Buffer.from(result.data, "base64"));
};
const wait = async (code, label) => {
  const found = await run(`const end = performance.now() + 9000; while (performance.now() < end) { const x = (() => { ${code} })(); if (x) return x; await new Promise(r => setTimeout(r, 30)); } return null;`);
  if (!found) check(label, false, "it did not come");
  return found;
};
// A real click of the mouse, so that the browser takes it as an action of the visitor.
const click = async (find, label) => {
  const place = await wait(`const e = ${find}; if (!e) return null; const r = e.getBoundingClientRect(); return r.width ? [r.x + r.width / 2, r.y + r.height / 2] : null;`, label);
  if (!place) return;
  for (const type of ["mousePressed", "mouseReleased"]) await send("Input.dispatchMouseEvent", { type, x: place[0], y: place[1], button: "left", clickCount: 1 });
};
const type = async (id, text) => { await run(`document.getElementById("${id}").focus()`); await send("Input.insertText", { text }); };
const press = async (key, code, text) => { for (const type of ["keyDown", "keyUp"]) await send("Input.dispatchKeyEvent", { type, key, code: key, windowsVirtualKeyCode: code, ...(text && type === "keyDown" ? { text } : {}) }); };
const id = x => `document.getElementById("${x}")`;
const button = text => `[...document.querySelectorAll("button")].find(b => b.textContent.trim() === ${JSON.stringify(text)})`;
const T = lang === "ko"
  ? { visit: "받는 분의 화면 미리 보기", skip: "건너뛰기", again: "다시 보기", back: "링크로 돌아가기", own: "나도 보내기", dear: "Emma에게,", title: "새해 카드 보내기" }
  : { visit: "See it as they will", skip: "Skip", again: "Watch again", back: "Back to the link", own: "Send your own", dear: "Dear Emma,", title: "Send a New Year card" };
await send("Page.addScriptToEvaluateOnNewDocument", { source: `
  Object.defineProperty(navigator, "languages", { get: () => ["${lang}"] });
  // Headless Chrome has no screen to keep on, so this counts the requests.
  window.awake = { now: 0, all: 0 };
  Object.defineProperty(navigator, "wakeLock", { value: { request: async () => { awake.now++; awake.all++; const lock = new EventTarget(); lock.release = async () => { awake.now--; lock.dispatchEvent(new Event("release")); }; return lock; } } });
  const Real = window.AudioContext; window.audio = [];
  window.AudioContext = class extends Real { constructor(...a) { super(...a); window.audio.push(this); } decodeAudioData(...a) { return super.decodeAudioData(...a).then(b => { (window.decoded ??= []).push(b.duration); return b; }); }
    createMediaElementSource(song) { window.song = song; return super.createMediaElementSource(song); }
    createOscillator() { window.tones = (window.tones ?? 0) + 1; return super.createOscillator(); } };` });
const code = Buffer.from(JSON.stringify(["Noah", "Emma", lang === "ko" ? "to" : "dear", lang])).toString("base64url");
const card = `${site}/#/2027/${code}`;
const rocket = () => wait(`return document.getElementById("loading").classList.contains("gone") && ${id("rocket")} && true`, "the rocket waits");

if (what === "flow") {
  await send("Page.navigate", { url: site + "/" });
  await wait(`return document.getElementById("loading")?.classList.contains("gone")`, "the site loads");
  await sleep(800);
  check("the form has its title", (await run(`return document.querySelector("h1")?.textContent`)) === T.title, await run(`return document.querySelector("h1")?.textContent`));
  await click(id("make-card"), "the button of the form");
  await sleep(150);
  check("an empty form shows what is missing", await run(`return [...document.querySelectorAll(".error")].filter(e => e.textContent).length === 2`));
  await type("card-from", "Noah"); await type("card-to", "Emma"); await sleep(400);
  await shot("form");
  await click(id("make-card"), "the button of the form");
  const url = await wait(`return document.getElementById("share-url")?.value`, "the link");
  check("the link has the card after #", url === card, url);
  await wait(`return document.querySelector("img.qr")?.naturalWidth > 100`, "the QR code");
  await shot("link");
  await click(button(T.visit), "the button that shows the card"); await rocket(); await sleep(500);
  check("the sender can go back to the link", !!(await run(`return !!(${button(T.back)})`)));
  check("the screen can go off before the tap", (await run(`return window.awake.now`)) === 0);
  check("no sound before the tap", (await run(`return window.audio.map(a => a.state).join()`)) === "suspended");
  await shot("rocket");
  await click(id("rocket"), "the rocket"); await sleep(2600);
  check("1 audio context runs after the tap", (await run(`return window.audio.map(a => a.state).join()`)) === "running", await run(`return window.audio.map(a => a.state).join()`));
  check("all 4 recordings are ready", (await run(`return (window.decoded ?? []).length`)) === 4);
  // How many seconds of the song played, and whether it plays now.
  const song = () => run(`return { at: window.song.currentTime, plays: !window.song.paused && !window.song.ended }`);
  const tapped = await song();
  check("the music plays after the tap", tapped.plays && tapped.at > 1, JSON.stringify(tapped));
  check("the screen stays on while the card plays", (await run(`return window.awake.now`)) === 1);
  check("Sydney shows its name and its clock", (await run(`return document.querySelector(".place").innerText`)).includes("00:00"));
  // The picture of the card must also move for a visitor who asked the device for less motion.
  const pictures = await run(`const c = document.querySelector("canvas"), small = document.createElement("canvas"); small.width = 97; small.height = 131; const g = small.getContext("2d"), seen = new Set();
    for (let i = 0; i < 12; i++) { await new Promise(r => requestAnimationFrame(r)); g.drawImage(c, 0, 0, 97, 131); seen.add(small.toDataURL()); } return seen.size;`);
  check("the card moves in each frame", pictures >= 10, pictures + " different pictures in 12 frames");
  await shot("sydney");
  await click(button(T.skip), "Skip"); await sleep(100);
  const tones = await run(`return window.tones`);
  await sleep(800);
  check("Skip goes away at the sunrise", await run(`return !(${button(T.skip)})`));
  const skipped = await song();
  check("the music goes on after Skip", skipped.plays && skipped.at > tapped.at, JSON.stringify(skipped));
  await wait(`return !!(${button(T.again)})`, "the end");
  check("the sunrise has no generated tune with the music", (await run(`return window.tones`)) === tones);
  await sleep(6500);
  const later = await song();
  check("the music plays on after the end of the card", later.plays && later.at > skipped.at + 6, JSON.stringify(later));
  check("the screen stays on while the music plays", (await run(`return window.awake.now`)) === 1);
  await run(`window.song.currentTime = window.song.duration - 1;`); await sleep(2500);
  const over = await song();
  check("the song plays to its end, and only once", !over.plays && over.at > 200, JSON.stringify(over));
  check("the screen can go off after the end of the song", (await run(`return window.awake.now`)) === 0);
  check("a screen reader gets the message", (await run(`return document.querySelector("main .sr[aria-live]").textContent`)).startsWith(T.dear));
  await shot("end");
  await click(button(T.again), "Watch again"); await rocket();
  await click(id("rocket"), "the rocket"); await sleep(1500);
  const again = await song();
  check("the next start plays the song from its beginning", again.plays && again.at > 0 && again.at < 3, JSON.stringify(again));
  await click(button(T.skip), "Skip"); await click(button(T.again), "Watch again"); await rocket(); await sleep(400);
  check("Watch again stops the music", !(await song()).plays);
  check("Watch again shows the rocket", await run(`return !!(${id("rocket")})`));
  await click(button(T.back), "Back to the link");
  check("the same link is there again", (await wait(`return document.getElementById("share-url")?.value`, "the link again")) === card);
  // A Korean card has Korean buttons also in an English browser, and an English card has English ones in a Korean browser.
  const other = lang === "ko" ? ["en", "dear", "Tap the rocket"] : ["ko", "to", "로켓을 눌러 보세요"];
  await send("Page.navigate", { url: "about:blank" });
  await send("Page.navigate", { url: `${site}/#/2027/${Buffer.from(JSON.stringify(["Noah", "Emma", other[1], other[0]])).toString("base64url")}` }); await rocket();
  check("the rocket speaks the language of the card", (await run(`return ${id("rocket")}.innerText.trim()`)) === other[2], await run(`return ${id("rocket")}.innerText`));
  // The receiver.
  await send("Page.navigate", { url: "about:blank" }); await send("Page.navigate", { url: card }); await rocket();
  check("the receiver has no way back to a link", await run(`return !(${button(T.back)})`));
  check("the title has the name", (await run(`return document.title`)).includes("Emma"), await run(`return document.title`));
  // Right after the loading screen, 1 short touch must be enough.
  const place = await run(`const r = ${id("rocket")}.getBoundingClientRect(); return [r.x + r.width / 2, r.y + r.height / 2];`);
  await send("Emulation.setTouchEmulationEnabled", { enabled: true });
  await send("Input.dispatchTouchEvent", { type: "touchStart", touchPoints: [{ x: place[0], y: place[1] }] });
  await send("Input.dispatchTouchEvent", { type: "touchEnd", touchPoints: [] });
  await sleep(300);
  check("the first touch starts the card with sound", await run(`return !!(${id("skip")}) && window.audio.at(-1).state === "running" && window.awake.now === 1`));
  await click(button(T.skip), "Skip");
  await click(button(T.own), "Send your own");
  await wait(`return document.getElementById("card-from")`, "the form");
  check("Send your own opens an empty form", await run(`return document.getElementById("card-from").value === "" && document.getElementById("card-to").value === "" && location.hash === "#/"`));
  await click(id("built-with-button"), "the badge"); await sleep(400);
  await shot("built-with");
  await run(`document.querySelector("dialog").close()`);
  await send("Page.navigate", { url: "about:blank" }); await send("Page.navigate", { url: card.slice(0, -5) });
  await wait(`return document.querySelector(".notice")`, "a broken link shows a notice");
} else if (what === "links") {
  // Headless Chrome has no clipboard for the page, so this keeps the text. With `refuse`, no way to copy works.
  await send("Page.addScriptToEvaluateOnNewDocument", { source: `
    Object.defineProperty(navigator, "clipboard", { value: { writeText: async text => { if (window.refuse) throw new Error("refused"); window.copied = text; } } });
    document.execCommand = () => !window.refuse;` });
  const fresh = async address => { await send("Page.navigate", { url: "about:blank" }); await send("Page.navigate", { url: address }); };
  const other = `document.querySelector(".other-link button")`, normal = `document.querySelector(".link button")`;
  const makeCard = async () => {
    await wait(`return document.getElementById("loading")?.classList.contains("gone") && ${id("card-from")}`, "the form");
    await sleep(800); await type("card-from", "Noah"); await type("card-to", "Emma"); await sleep(400);
    await run(`${id("make-card")}.scrollIntoView()`); // On a small phone, the form scrolls.
    await click(id("make-card"), "the button of the form");
    await wait(`return document.querySelector("img.qr")?.naturalWidth > 100`, "the QR code");
  };
  const text = element => run(`return ${element}.textContent`);
  await fresh(site + "/"); await makeCard(); await sleep(200);
  const before = await text(other);
  const [tall, seen] = await run(`const c = document.querySelector("section.card"); return [c.scrollHeight, c.clientHeight];`);
  check("the page with the link does not scroll", tall <= seen, `${tall} of ${seen} pixels show`);
  await shot("link");
  await click(other, "the small button"); await sleep(200);
  const link = await run(`return window.copied`);
  check("the small button copies the link with the query", link?.startsWith(site + "/card?m="), link);
  check("only the small button tells the copy", (await text(other)) !== before && (await text(normal)) === before);
  await sleep(2000);
  check("the small button gets its text back", (await text(other)) === before);
  await click(normal, "the green button"); await sleep(200);
  check("the green button copies the normal link", (await run(`return window.copied`)) === card, await run(`return window.copied`));
  await run(`window.refuse = true`); await click(other, "the small button"); await sleep(300);
  check("a refused copy shows the address, and it is selected", await run(`const e = ${id("other-url")}; return e.getBoundingClientRect().height > 20 && e.selectionEnd - e.selectionStart === e.value.length`));
  await shot("refused");
  // The receiver, with a part that an app added to the link.
  await fresh(link + "&fbclid=x"); await rocket();
  check("the query is after #", await run(`return location.search === "" && location.hash.startsWith("#?m=")`), await run(`return location.href`));
  check("search engines may not list the card", await run(`return document.querySelector("meta[name=robots]").content === "noindex"`));
  check("the page has no address for a preview", await run(`return !document.querySelector("meta[property='og:url']")`));
  check("the title has the name", (await run(`return document.title`)).includes("Emma"), await run(`return document.title`));
  await click(id("rocket"), "the rocket"); await click(button(T.skip), "Skip"); await click(button(T.own), "Send your own");
  await makeCard();
  check("a new card from there has the normal link", (await run(`return ${id("share-url")}.value`)) === card, await run(`return ${id("share-url")}.value`));
  check("and the same other link", (await run(`return ${id("other-url")}.value`)) === link);
  await fresh(link.slice(0, -5)); await wait(`return document.querySelector(".notice")`, "a broken link shows a notice");
  check("a broken link has no query too", await run(`return location.search === ""`));
} else if (what === "focus") {
  // With `refuse`, no way to copy works. With `hold`, the clipboard answers only after `release`.
  await send("Page.addScriptToEvaluateOnNewDocument", { source: `
    Object.defineProperty(navigator, "clipboard", { value: { writeText: async () => { if (window.hold) await new Promise(done => window.release = done); if (window.refuse) throw new Error("refused"); } } });
    document.execCommand = () => !window.refuse;` });
  const focused = () => run(`const e = document.activeElement; return e.id || e.closest(".other-link, .link")?.className || e.tagName`);
  const has = async (label, expected) => { const found = await focused(); check(label, found === expected, found); };
  const enter = () => press("Enter", 13, "\r");
  const tabTo = async element => { for (let i = 0; i < 25 && !(await run(`return document.activeElement === ${element}`)); i++) await press("Tab", 9); };
  const fresh = async address => { await send("Page.navigate", { url: "about:blank" }); await send("Page.navigate", { url: address }); };
  const ended = async () => { await wait(`return ${id("again")}`, "the end"); await sleep(200); };
  await fresh(card); await rocket(); await sleep(300);
  await tabTo(id("rocket")); await enter(); await sleep(400);
  await has("Skip has the focus while the card plays", "skip");
  await enter(); await sleep(300);
  check("the sunrise has no button", await run(`return !document.querySelector("main button")`));
  await ended();
  await has("Watch again has the focus at the end", "again");
  check("the focus has a ring for the keyboard", await run(`return document.activeElement.matches(":focus-visible")`));
  await shot("end");
  await press("Tab", 9); await sleep(300);
  check("Tab goes to the next button and stays there", await run(`return document.activeElement === ${button(T.own)}`));
  await run(`${id("again")}.focus()`); await enter(); await rocket(); await sleep(200);
  await has("the rocket has the focus after Watch again", "rocket");
  // The sunrise has no control, so the check adds one that the visitor can choose.
  await enter(); await sleep(400); await enter(); await sleep(300);
  await run(`const b = document.createElement("button"); b.id = "chosen"; document.body.append(b); b.focus()`);
  await ended();
  await has("a control that the visitor chose keeps the focus at the end", "chosen");
  // The copy.
  await fresh(site + "/"); await wait(`return document.getElementById("loading")?.classList.contains("gone") && ${id("card-from")}`, "the form");
  await sleep(500); await type("card-from", "Noah"); await type("card-to", "Emma"); await sleep(300);
  await tabTo(id("make-card")); await enter(); await wait(`return document.querySelector("img.qr")?.naturalWidth > 100`, "the QR code");
  // The page moves the focus to its title a moment after it shows. Nobody presses Tab faster than that, but this script does.
  await wait(`return document.activeElement.id === "share-title"`, "the focus on the title of the link");
  const S = lang === "ko" ? { copied: "링크를 복사했어요.", selected: "링크를 복사하지 못했어요." } : { copied: "The link is copied.", selected: "The link is not copied." };
  const said = () => run(`return [...document.querySelectorAll("section [role=status]")].map(e => e.textContent).join("|")`);
  check("a screen reader hears nothing before a copy", (await said()) === "|", await said());
  for (const [place, text] of [["link", S.copied + "|"], ["other-link", "|" + S.copied]]) {
    const pressed = `document.querySelector(".${place} button")`;
    await tabTo(pressed); await enter(); await sleep(200);
    await has(`the button in .${place} has the focus after the copy`, place);
    check(`and it is the button, not the input`, await run(`return document.activeElement === ${pressed}`));
    check(`a screen reader hears the copy of .${place}`, (await said()) === text, await said());
    await sleep(1900);
    check("and the text goes away", (await said()) === "|", await said());
  }
  await run(`window.hold = true`); await run(`document.querySelector(".link button").focus()`); await enter(); await sleep(100);
  await tabTo(button(T.visit)); await run(`window.release(); window.hold = false`); await sleep(200);
  check("a control that the visitor chose keeps the focus after a late copy", await run(`return document.activeElement === ${button(T.visit)}`));
  await sleep(1900); await run(`window.refuse = true; document.querySelector(".link button").focus()`); await enter(); await sleep(200);
  await has("the link keeps the focus after a refused copy", "share-url");
  check("the link is selected", await run(`const e = ${id("share-url")}; return e.selectionEnd - e.selectionStart === e.value.length`));
  check("a screen reader hears that the copy failed", (await said()).startsWith(S.selected), await said());
  await shot("refused");
} else if (what === "long") {
  const family = "👨‍👩‍👧‍👦".repeat(21), clear = x => run(`const e = ${id(x)}; e.focus(); e.select()`);
  const texts = lang === "ko"
    ? { lead: "QR 코드는 만들 수 없어요", save: "QR 코드 저장", change: "이름 바꾸기" }
    : { lead: "too long for a QR code", save: "Save QR code", change: "Change the names" };
  const lead = () => run(`return document.querySelector(".card .lead").textContent`);
  await send("Page.navigate", { url: site + "/" });
  await wait(`return document.getElementById("loading")?.classList.contains("gone") && ${id("card-from")}`, "the form");
  await sleep(800); await type("card-from", family); await type("card-to", family); await sleep(400);
  await run(`${id("make-card")}.scrollIntoView()`);
  await click(id("make-card"), "the button of the form");
  const long = await wait(`return document.getElementById("share-url")?.value`, "the link"); await sleep(300);
  check("the link has more than 1,452 characters", long.length > 1452, long.length);
  check("the page tells that the link is too long", (await lead()).includes(texts.lead), await lead());
  check("the page has no box for the code", await run(`return !document.querySelector(".qr")`));
  check("the page has no button that saves the code", await run(`return !(${button(texts.save)})`));
  await shot("too-long");
  await click(button(T.visit), "the button that shows the card"); await rocket();
  check("the link still opens the card", (await run(`return location.href`)) === long);
  await click(button(T.back), "Back to the link"); await wait(`return ${id("share-url")}`, "the link again");
  check("the page tells it again after the card", (await lead()).includes(texts.lead), await lead());
  await click(button(texts.change), "the button that changes the names"); await wait(`return ${id("card-from")}`, "the form");
  await clear("card-from"); await type("card-from", "Noah"); await clear("card-to"); await type("card-to", "Emma"); await sleep(400);
  await run(`${id("make-card")}.scrollIntoView()`);
  await click(id("make-card"), "the button of the form");
  await wait(`return document.querySelector("img.qr")?.naturalWidth > 100`, "the QR code of the shorter link");
  check("the shorter link has the normal text and the button", !(await lead()).includes(texts.lead) && (await run(`return !!(${button(texts.save)})`)));
  await shot("shorter");
} else if (what === "lost") {
  const fresh = async () => { await send("Page.navigate", { url: "about:blank" }); await send("Page.navigate", { url: card }); };
  // After a loss, the canvas does not give the extension any more, so the page keeps it.
  const lose = () => run(`window.loss = document.querySelector("canvas").getContext("webgl2").getExtension("WEBGL_lose_context"); window.loss.loseContext();`);
  const giveBack = () => run(`window.loss.restoreContext();`);
  // Headless Chrome never hides its page, so the page only says that it is hidden.
  const hide = away => run(`Object.defineProperty(document, "hidden", { configurable: true, get: () => ${away} }); document.dispatchEvent(new Event("visibilitychange"));`);
  const sound = () => run(`return window.audio.map(a => a.state).join()`);
  // The colors of a small copy of the canvas, and how many of 12 frames are different.
  const look = () => run(`const c = document.querySelector("canvas"); if (!c) return { colors: 0, moves: 0 }; const small = document.createElement("canvas"); small.width = 97; small.height = 131; const g = small.getContext("2d", { willReadFrequently: true }), seen = new Set(); let colors = 0;
    for (let i = 0; i < 12; i++) { await new Promise(r => requestAnimationFrame(r)); g.drawImage(c, 0, 0, 97, 131); colors = new Set(new Uint32Array(g.getImageData(0, 0, 97, 131).data.buffer)).size; seen.add(small.toDataURL()); } return { colors, moves: seen.size };`);
  const alive = async label => { const { colors, moves } = await look(); check(label, colors > 50 && moves >= 10, `${colors} colors, ${moves} different pictures in 12 frames`); };
  const letter = () => run(`return document.querySelector(".letter")?.innerText ?? ""`);
  const place = () => run(`return document.querySelector(".place")?.innerText ?? ""`);

  // The receiver goes to another app in Sydney, and comes back when Seoul would show.
  await fresh(); await rocket(); await click(id("rocket"), "the rocket"); await sleep(1500);
  await alive("the card plays");
  await hide(true); await lose(); await sleep(4500);
  check("no letter while the page is hidden", (await letter()) === "");
  check("no sound while the page is hidden", (await sound()) === "suspended", await sound());
  await hide(false); await sleep(300);
  check("no sound without the picture", (await sound()) === "suspended", await sound());
  await giveBack(); await sleep(500);
  await alive("the picture is back");
  check("the card continues from the same moment", (await place()).includes("Sydney") || (await place()).includes("시드니"), await place());
  check("the sound is back", (await sound()) === "running", await sound());
  check("the screen stays on", (await run(`return window.awake.now`)) === 1);
  await shot("back");
  await click(button(T.skip), "Skip"); await wait(`return !!(${button(T.again)})`, "the end");
  await alive("the end has its picture"); await shot("end");

  // The context does not come back.
  await click(button(T.again), "Watch again"); await rocket(); await click(id("rocket"), "the rocket"); await sleep(1500);
  await lose(); await sleep(1000);
  check("the page waits for the picture first", (await letter()) === "" && (await sound()) === "suspended", await sound());
  await hide(true); await sleep(3500);
  check("the wait stops while the page is hidden", (await letter()) === "");
  await hide(false); await sleep(1000);
  check("the whole wait starts again when the visitor is back", (await letter()) === "");
  await wait(`return document.querySelector(".letter")`, "the letter"); await sleep(300);
  check("the letter has the message", (await letter()).includes(T.dear), await letter());
  check("the letter has no animation and no sound", (await run(`return !document.getElementById("picture")`)) && (await sound()) === "suspended", await sound());
  check("the screen can go off with the letter", (await run(`return window.awake.now`)) === 0);
  check("the letter has the badge", await run(`return !!(${id("built-with-button")})`));
  await shot("letter");
  await click(button(T.own), "Send your own");
  await wait(`return document.getElementById("card-from")`, "the form after the letter");

  // The rocket still waits for the tap, and then the loading screen still shows.
  await fresh(); await rocket(); await lose(); await sleep(300); await giveBack(); await sleep(500);
  await alive("the rocket is back");
  check("no sound before the tap", (await sound()) === "suspended", await sound());
  await click(id("rocket"), "the rocket"); await sleep(500);
  check("the tap still starts the card", (await run(`return !!(${id("skip")})`)) && (await sound()) === "running", await sound());
  await fresh(); await wait(`return window.audio?.length`, "the painter");
  check("the loading screen shows", await run(`return !document.getElementById("loading").classList.contains("gone")`));
  await lose(); await sleep(300); await giveBack(); await rocket(); await sleep(300);
  await alive("the picture is there after a loss behind the loading screen");
} else if (what === "broken") {
  // Each part gets a new page. `before` runs before the scripts of the page.
  const fresh = async (before, address = card) => {
    const { result } = await send("Page.addScriptToEvaluateOnNewDocument", { source: before });
    await send("Page.navigate", { url: "about:blank" }); await send("Page.navigate", { url: address });
    await wait(`return document.readyState === "complete"`, "the page");
    await send("Page.removeScriptToEvaluateOnNewDocument", { identifier: result.identifier });
  };
  const gone = `document.getElementById("loading").classList.contains("gone")`;
  const letter = () => run(`return document.querySelector(".letter")?.innerText ?? ""`);
  // Each frame uses this function of the graphics chip.
  const fail = `window.draws = WebGL2RenderingContext.prototype.drawArrays; WebGL2RenderingContext.prototype.drawArrays = () => { throw new Error("the drawing fails"); };`;
  const work = `WebGL2RenderingContext.prototype.drawArrays = window.draws;`;
  const lose = `window.loss = document.querySelector("canvas").getContext("webgl2").getExtension("WEBGL_lose_context"); window.loss.loseContext();`;
  const alive = async label => {
    const seen = await run(`const c = document.querySelector("canvas"); if (!c) return 0; const small = document.createElement("canvas"); small.width = 97; small.height = 131; const g = small.getContext("2d"), all = new Set();
      for (let i = 0; i < 12; i++) { await new Promise(r => requestAnimationFrame(r)); g.drawImage(c, 0, 0, 97, 131); all.add(small.toDataURL()); } return all.size;`);
    check(label, seen >= 10, seen + " different pictures in 12 frames");
  };
  const lettered = async label => {
    await wait(`return ${gone} && document.querySelector(".letter")`, label);
    check(`${label}: the letter has the message, and no animation`, (await letter()).includes(T.dear) && (await run(`return !document.getElementById("picture")`)), await letter());
    const colors = await run(`await new Promise(r => setTimeout(r, 300)); const c = document.getElementById("letter-picture"); return c.width > 100 ? new Set(new Uint32Array(c.getContext("2d").getImageData(0, 0, c.width, c.height).data.buffer)).size : 0;`);
    check(`${label}: the letter has its picture`, colors > 1000, colors + " colors");
    check(`${label}: the screen can go off`, (await run(`return window.awake.now`)) === 0);
    check(`${label}: the console has the error`, errors.some(e => e.includes("the drawing fails")));
    errors.length = 0;
  };
  const play = async () => { await rocket(); await click(id("rocket"), "the rocket"); await sleep(1200); };

  await fresh(`delete CanvasRenderingContext2D.prototype.roundRect;`); await play();
  await alive("the card plays with no roundRect");
  check("no errors with no roundRect", errors.length === 0);
  errors.length = 0;

  await fresh(fail); await lettered("an error in the first frame"); await sleep(1000); await shot("letter");
  // `?debug=text` shows the letter in a browser that can draw the card.
  await fresh("", card.replace("/#/", "/?debug=text#/")); await wait(`return ${gone} && document.querySelector(".letter")`, "the letter with ?debug=text"); await sleep(300);
  check("?debug=text shows the letter with its picture", (await letter()).includes(T.dear) && (await run(`return document.getElementById("letter-picture").width > 100 && !document.getElementById("picture")`)), await letter());
  check("no errors with ?debug=text", errors.length === 0);
  await fresh("", site + "/?debug=text"); await wait(`return ${gone} && document.getElementById("card-from")`, "the form with ?debug=text");
  await type("card-from", "Noah"); await type("card-to", "Emma"); await sleep(300); await click(id("make-card"), "the button of the form");
  const shared = await wait(`return document.getElementById("share-url")?.value`, "the link with ?debug=text");
  check("a link to share never has the debug option", shared === card, shared);

  // The 2D canvas can fail too. The words stay.
  await fresh(fail + `CanvasRenderingContext2D.prototype.createPattern = () => { throw new Error("no letter picture"); };`);
  await wait(`return ${gone} && document.querySelector(".letter-window")?.hidden`, "the window of the letter goes away when its picture fails");
  check("the words stay when the picture of the letter fails", (await letter()).includes(T.dear), await letter());
  errors.length = 0;
  await fresh(fail, site + "/");
  await wait(`return ${gone} && document.getElementById("card-from")`, "the form after an error in the first frame");
  errors.length = 0;

  const focused = () => run(`const e = document.activeElement; return e.id || e.className || e.tagName`);
  const has = async (label, expected) => { const found = await focused(); check(label, found === expected, found); };
  await fresh(""); await play(); await has("Skip has the focus while the card plays", "skip");
  await run(fail); await lettered("an error while the card plays");
  await has("the heading of the letter has the focus after an error while the card plays", "letter-title");
  await press("Tab", 9); await has("Tab goes to the button of the letter", "own");
  check("the letter has the badge", await run(`return !!(${id("built-with-button")})`));

  await fresh(""); await rocket(); await run(`${id("rocket")}.focus()`); await run(fail); await lettered("an error while the rocket waits");
  await has("the heading of the letter has the focus after an error while the rocket waits", "letter-title");
  // The page builds its own controls again, so the check adds one that the visitor can choose.
  await fresh(""); await play(); await run(`const b = document.createElement("button"); b.id = "chosen"; document.body.append(b); b.focus()`);
  await run(fail); await lettered("an error while another control has the focus");
  await has("a control that the visitor chose keeps the focus when the letter comes", "chosen");

  await fresh(""); await play(); await run(lose); await sleep(300);
  await run(fail + `window.loss.restoreContext();`); await lettered("an error after the context is back");

  // A new size of the page needs new pictures on the graphics chip.
  await fresh(""); await play();
  await run(`WebGL2RenderingContext.prototype.createFramebuffer = () => { throw new Error("the drawing fails"); };`);
  await send("Emulation.setDeviceMetricsOverride", { width: height, height: width, deviceScaleFactor: 1, mobile: phone });
  await lettered("an error after a new size of the page");
  await send("Emulation.setDeviceMetricsOverride", { width, height, deviceScaleFactor: phone ? 3 : 2, mobile: phone });

  // The context can be lost before the page hears about it. Then the picture can still come back.
  await fresh(""); await play();
  await run(`const get = WebGL2RenderingContext.prototype.isContextLost; WebGL2RenderingContext.prototype.isContextLost = () => true; ${fail} await new Promise(r => setTimeout(r, 200)); ${work} WebGL2RenderingContext.prototype.isContextLost = get; ${lose}`);
  await sleep(500);
  check("an error of a lost context does not show the letter", (await letter()) === "");
  await run(`window.loss.restoreContext();`); await sleep(500);
  await alive("the card continues after an error of a lost context");
  errors.length = 0;
} else if (what === "kept") {
  // Each part gets a new page. `fail` makes the drawing fail, and compares the page before and after it.
  const fresh = async address => {
    await send("Page.navigate", { url: "about:blank" }); await send("Page.navigate", { url: address });
    await wait(`return document.readyState === "complete" && document.getElementById("loading").classList.contains("gone")`, "the page");
  };
  const state = () => run(`const e = document.activeElement, d = document.querySelector("dialog"); return { focus: e.id || e.className || e.tagName, value: e.value ?? "", caret: e.selectionStart ?? -1, dialog: d ? [d.id, d.open, d.matches(":modal"), d.contains(e)].join() : "" };`);
  const fail = async label => {
    const before = await state();
    // An element that comes back is the same element, so this looks for each one that leaves the page.
    await run(`const kept = [document.activeElement, ...document.querySelectorAll("dialog, #built-with-button")]; window.left = [];
      new MutationObserver(all => all.forEach(m => m.removedNodes.forEach(n => kept.forEach(k => { if (n.contains(k)) left.push(k.id || k.className || k.tagName); })))).observe(document.body, { childList: true, subtree: true });
      WebGL2RenderingContext.prototype.drawArrays = () => { throw new Error("the drawing fails"); };`);
    await wait(`return document.querySelector(".app.flat") && true`, `${label}: the page with no picture`); await sleep(200);
    const after = await state(), left = await run(`return left.join()`);
    check(`${label}: the picture is gone`, await run(`return !document.getElementById("picture")`));
    check(`${label}: the focus, the text and the pop-up stay`, before.focus !== "BODY" && JSON.stringify(after) === JSON.stringify(before), JSON.stringify({ before, after }));
    check(`${label}: no element leaves the page`, left === "", left);
    check(`${label}: the console has the error`, errors.some(e => e.includes("the drawing fails")));
    errors.length = 0;
  };
  // The pop-up must be modal before the failure, or the check above says nothing.
  const popUp = async (opener, dialog) => { await click(id(opener), opener); await wait(`return ${id(dialog)}?.matches(":modal")`, dialog); await sleep(200); };
  const escape = async (label, dialog, opener) => {
    await press("Escape", 27); await sleep(300);
    check(`${label}: Escape closes the pop-up`, await run(`return !${id(dialog)}`));
    const { focus } = await state();
    check(`${label}: the button of the pop-up has the focus again`, focus === opener, focus);
  };

  await fresh(site + "/"); await type("card-from", "Noah"); await press("ArrowLeft", 37); await sleep(200);
  await fail("the form"); await send("Input.insertText", { text: "x" });
  check("the form: the visitor can type on at the same place", (await run(`return ${id("card-from")}.value`)) === "Noaxh");
  await shot("form");

  await fresh(site + "/"); await popUp("message-language", "languages-dialog");
  await fail("the languages"); await shot("languages"); await escape("the languages", "languages-dialog", "message-language");

  await fresh(site + "/"); await popUp("site-language", "languages-dialog");
  await fail("the languages of the site"); await escape("the languages of the site", "languages-dialog", "site-language");

  // The language of the site by its English name, with the keyboard only. Then the language of the message, and From gets the focus.
  await fresh(site + "/"); await popUp("site-language", "languages-dialog"); await send("Input.insertText", { text: "germ" }); await sleep(200); await press("Enter", 13, "\r"); await sleep(400);
  check("the search changes the language of the site", (await run(`return document.documentElement.lang + document.querySelector("h1").textContent`)) === "deEine Neujahrskarte verschicken", await run(`return document.documentElement.lang + document.querySelector("h1").textContent`));
  check("the button of the site has the focus again", (await state()).focus === "site-language" && !(await state()).dialog, JSON.stringify(await state()));
  await send("Input.dispatchKeyEvent", { type: "keyDown", key: "Enter", code: "Enter", windowsVirtualKeyCode: 13, text: "\r", autoRepeat: true }); await sleep(300);
  check("a held Enter key does not open the languages of the site again", await run(`return !document.getElementById("languages-dialog")`));
  await send("Input.dispatchKeyEvent", { type: "keyUp", key: "Enter", code: "Enter", windowsVirtualKeyCode: 13 });
  for (const code of ["ko", "de"]) {
    await popUp("site-language", "languages-dialog"); const row = `document.querySelector('#language-list li:has([lang="${code}"])')`;
    await run(`${row}.scrollIntoView({ block: "center" })`); await sleep(100); await click(row, code); await sleep(400);
    check(`a click on ${code} changes the language of the site and closes the pop-up`, (await run(`return document.documentElement.lang`)) === code && !(await state()).dialog, JSON.stringify(await state()));
  }
  await popUp("message-language", "languages-dialog"); await send("Input.insertText", { text: "french" }); await sleep(200); await press("Enter", 13, "\r"); await sleep(400);
  check("From has the focus after the language of the message, with its hint", await run(`const e = document.activeElement; return e.id === "card-from" && e.placeholder === "Dein Name"`), JSON.stringify(await state()));
  // The sender has a German site and sends a French card. The receiver, also in the same browser, sees all in French.
  const look = () => run(`return [document.documentElement.lang, ${id("built-with-button")}?.title, localStorage.getItem("new-year.language")].join("|")`);
  await type("card-from", "Noah"); await type("card-to", "Emma"); await sleep(200); await run(`${id("make-card")}.scrollIntoView()`); await click(id("make-card"), "the button of the form");
  const french = await wait(`return ${id("share-url")}?.value`, "the French link"), sender = await look();
  check("the link is in the language of the sender", sender.startsWith("de|") && sender.endsWith("|de"), sender);
  await fresh(french); await rocket(); const receiver = await look();
  check("the card and the badge are in French, and the browser keeps the choice of the sender", receiver.startsWith("fr|") && receiver.endsWith("|de") && receiver.split("|")[1] !== sender.split("|")[1], receiver);
  await popUp("built-with-button", "built-with"); await shot("french-badge"); await press("Escape", 27); await sleep(300);
  await click(id("rocket"), "the rocket"); await sleep(600); await click(id("skip"), "Skip"); await wait(`return !!${id("again")}`, "the end");
  await click(`document.querySelector("button.own")`, "Send your own"); await wait(`return !!${id("card-from")}`, "the form");
  const form = await run(`return [document.documentElement.lang, ...["site-language", "message-language"].map(x => document.getElementById(x).textContent)].join("|")`);
  check("the form of the receiver starts in French, for the site and for the message", form === "fr|Français|Français", form); await shot("french-form");
  await run(`localStorage.clear()`);

  await fresh(site + "/"); await popUp("built-with-button", "built-with");
  await fail("the badge on the form"); await escape("the badge on the form", "built-with", "built-with-button");

  await fresh(site + "/"); await type("card-from", "Noah"); await type("card-to", "Emma"); await sleep(200); await click(id("make-card"), "the button of the form");
  await wait(`return !!${id("share-url")}`, "the link"); await sleep(300); await run(`${id("share-url")}.focus()`);
  await fail("the link"); await shot("link");

  await fresh(card); await rocket(); await popUp("built-with-button", "built-with");
  await fail("the badge on the rocket"); await shot("badge"); await escape("the badge on the rocket", "built-with", "built-with-button");
  check("the badge on the rocket: the letter is behind the pop-up", (await run(`return document.querySelector(".letter")?.innerText ?? ""`)).includes(T.dear));

  await fresh(card); await rocket(); await click(id("rocket"), "the rocket"); await sleep(600); await click(button(T.skip), "Skip");
  await wait(`return !!(${button(T.again)})`, "the end"); await popUp("built-with-button", "built-with");
  await fail("the badge at the end"); await escape("the badge at the end", "built-with", "built-with-button");
} else if (what === "silent") {
  // Each part gets a new page. `before` runs before the scripts of the page.
  const part = async (label, before, reported) => {
    const { result } = await send("Page.addScriptToEvaluateOnNewDocument", { source: before });
    await send("Page.navigate", { url: "about:blank" }); await send("Page.navigate", { url: card }); await rocket();
    await send("Page.removeScriptToEvaluateOnNewDocument", { identifier: result.identifier });
    await click(id("rocket"), "the rocket"); await sleep(1500);
    const moves = await run(`const c = document.querySelector("canvas"); if (!c) return 0; const small = document.createElement("canvas"); small.width = 97; small.height = 131; const g = small.getContext("2d"), seen = new Set();
      for (let i = 0; i < 12; i++) { await new Promise(r => requestAnimationFrame(r)); g.drawImage(c, 0, 0, 97, 131); seen.add(small.toDataURL()); } return seen.size;`);
    check(`${label}: the card plays`, moves >= 10, moves + " different pictures in 12 frames");
    check(`${label}: the screen stays on`, (await run(`return window.awake.now`)) === 1);
    await click(button(T.skip), "Skip"); await wait(`return !!(${button(T.again)})`, `${label}: the end`);
    check(`${label}: no letter`, await run(`return !document.querySelector(".letter") && !!document.getElementById("picture")`));
    // The console gets each line of a stack trace as its own message. The sound is tried 2 times, and each frame must not write an error.
    const found = errors.filter(e => !/^\s*at /.test(e));
    check(`${label}: the console has only the 2 errors of the sound`, found.length === 2 && found.every(e => e.includes(reported)), found.join(" | "));
    errors.length = 0;
  };
  await part("no AudioContext", `delete window.AudioContext;`, "AudioContext");
  await part("a refused AudioContext", `window.AudioContext = class { constructor() { throw new Error("no Web Audio"); } };`, "no Web Audio");
  await part("a sound that fails", `AudioContext.prototype.createBufferSource = () => { throw new Error("no sound"); }; AudioContext.prototype.createOscillator = AudioContext.prototype.createBufferSource;`, "no sound");
  await shot("end");
} else if (what === "away") {
  // A hidden page gets no frames. Headless Chrome never hides its page, so this keeps the frames until the visitor is back.
  await send("Page.addScriptToEvaluateOnNewDocument", { source: `
    window.away = false;
    const ask = window.requestAnimationFrame.bind(window), cancel = window.cancelAnimationFrame.bind(window), held = new Map();
    window.requestAnimationFrame = f => { const id = ask(t => { if (window.away) held.set(id, f); else f(t); }); return id; };
    window.cancelAnimationFrame = id => { held.delete(id); cancel(id); };
    Object.defineProperty(document, "hidden", { get: () => window.away });
    window.go = () => { window.away = false; const all = [...held.values()]; held.clear(); ask(t => all.forEach(f => f(t))); };
    window.leave = away => { window.away = away; document.dispatchEvent(new Event("visibilitychange")); if (!away) go(); };
    window.times = {};
    setInterval(() => { const text = document.querySelector(".place")?.innerText ?? "";
      if (document.getElementById("skip")) times.start ??= performance.now();
      if (times.start && !/Sydney|시드니/.test(text)) times.end ??= performance.now(); }, 5);` });
  // How many seconds Sydney shows, without the time in which the card waits.
  const sydney = async pause => {
    await send("Page.navigate", { url: "about:blank" }); await send("Page.navigate", { url: card }); await rocket();
    await click(id("rocket"), "the rocket"); await sleep(1500);
    const waited = await run(`const from = performance.now(), wait = ms => new Promise(r => setTimeout(r, ms)); ${pause} return performance.now() - from;`);
    const { start, end } = await wait(`return times.end && times`, "the end of Sydney") ?? {};
    return (end - start - waited) / 1000;
  };
  const whole = await sydney("");
  const near = (label, seconds) => check(label, Math.abs(seconds - whole) < 0.3, `Sydney has ${seconds.toFixed(2)} s, and ${whole.toFixed(2)} s with no break`);
  near("the card skips nothing after the page was hidden", await sydney(`leave(true); await wait(2500); leave(false);`));
  const lose = `const loss = document.querySelector("canvas").getContext("webgl2").getExtension("WEBGL_lose_context"); `;
  near("the card skips nothing after a loss on a hidden page", await sydney(lose + `leave(true); loss.loseContext(); await wait(2500); leave(false); await wait(300); loss.restoreContext(); await wait(50);`));
  // A phone can show some frames before it tells the page about the loss.
  near("the card skips nothing when the loss comes after the return", await sydney(lose + `leave(true); await wait(2500); leave(false); await wait(100); loss.loseContext(); await wait(300); loss.restoreContext(); await wait(50);`));
  // The browser can also stop the frames for a moment and not tell the page.
  near("the card skips at most a bit after a break with no event", await sydney(`window.away = true; await wait(2500); go();`));
} else if (what === "memory") {
  // `Pen` forgets a strip that nobody used for 240 frames. The page and this check do not count the same frames, so some more are fine.
  const longest = 260;
  await send("Page.addScriptToEvaluateOnNewDocument", { source: `
    window.canvases = []; window.frame_ = 0;
    const of = canvas => canvases.find(c => c.ref.deref() === canvas), make = Document.prototype.createElement, context = HTMLCanvasElement.prototype.getContext, copy = WebGL2RenderingContext.prototype.texSubImage2D;
    Document.prototype.createElement = function (name, ...a) { const made = make.call(this, name, ...a); if (made instanceof HTMLCanvasElement) canvases.push({ ref: new WeakRef(made) }); return made; };
    HTMLCanvasElement.prototype.getContext = function (kind, ...a) { const c = of(this); if (c) c.kind = kind; return context.call(this, kind, ...a); };
    // Only a strip of a sheet goes to the graphics chip this way.
    WebGL2RenderingContext.prototype.texSubImage2D = function (...a) { const c = of(a.at(-1)); if (c) c.used = frame_; return copy.apply(this, a); };
    const count = () => { frame_++; requestAnimationFrame(count); }; requestAnimationFrame(count);` });
  await send("Page.navigate", { url: card }); await wait(`return !!document.getElementById("loading")`, "the page"); await rocket();
  const look = async label => {
    await send("HeapProfiler.collectGarbage"); await sleep(50); await send("HeapProfiler.collectGarbage");
    const seen = await run(`const live = canvases.map(c => ({ ...c, canvas: c.ref.deref() })).filter(c => c.canvas), strips = live.filter(c => c.used !== undefined);
      return { made: canvases.length, live: live.length, mb: live.reduce((sum, c) => sum + c.canvas.width * c.canvas.height * 4 / 1e6, 0), stages: live.filter(c => c.kind === "webgl2").length, strips: strips.length, old: strips.filter(c => frame_ - c.used > ${longest}).length };`);
    console.log(`  ${label}: ${seen.live} of ${seen.made} canvases, ${seen.mb.toFixed(1)} MB, ${seen.strips} of them strips`);
    check(`${label}, the stage of the postcards is gone`, seen.stages === 1, seen.stages + " WebGL canvases");
    check(`${label}, no strip is there that nobody used for ${longest} frames`, seen.old === 0, seen.old + " old strips");
  };
  await look("before the tap");
  await click(id("rocket"), "the rocket"); await sleep(12000);
  await look("in Seoul"); await sleep(12000);
  await look("at the calendar"); await sleep(16000);
  await look("after the end");
} else if (what === "site") {
  const folder = resolve(import.meta.dirname, "../i18n"), all = readdirSync(folder).filter(file => file.endsWith(".json")).map(file => JSON.parse(readFileSync(join(folder, file), "utf8"))).filter(l => l.site);
  const rightToLeft = ["ar", "fa", "he", "ur", "pa-Arab"], todo = [...all];
  const one = async (tab, l) => {
    const wrong = [], say = (ok, text) => { if (!ok) wrong.push(text); }, { form, link, builtWith } = l.site;
    const until = code => tab.run(`const end = performance.now() + 15000; while (performance.now() < end) { const x = (() => { ${code} })(); if (x) return x; await new Promise(r => setTimeout(r, 20)); } throw new Error(${JSON.stringify(code)});`);
    const picture = async label => writeFileSync(join(out, `${name}-${label}-${l.code}.jpg`), Buffer.from((await tab.send("Page.captureScreenshot", { format: "jpeg", quality: 80 })).result.data, "base64"));
    const press = async code => { await tab.run(`${code}.click()`); };
    const fonts = async selector => {
      const { result: { root } } = await tab.send("DOM.getDocument"), { result: { nodeId } } = await tab.send("DOM.querySelector", { nodeId: root.nodeId, selector });
      const found = (await tab.send("CSS.getPlatformFontsForNode", { nodeId })).result.fonts.filter(f => !f.isCustomFont).map(f => f.familyName);
      say(!found.length, `${selector}: a font of the device: ${found}`);
    };
    // The texts that are cut, and the ones that are outside of the page or of their box.
    const cut = async (box, part) => {
      const found = await tab.run(`const box = document.querySelector(${JSON.stringify(box)}), b = box.getBoundingClientRect(), bad = [];
        if (box.scrollWidth > box.clientWidth) bad.push("the box scrolls to the side");
        if (b.x < 0 || b.right > innerWidth + .5) bad.push("the box is outside of the page");
        for (const e of box.querySelectorAll("h1, h2, h3, p, label, legend, button, li, span:not(.piece)")) {
          // The addresses of the libraries are cut on purpose.
          if (e.closest(".sr") || !e.textContent.trim() || e.querySelector(".built-with-host") || e.matches(".built-with-host")) continue;
          const range = document.createRange(); range.selectNodeContents(e); const r = range.getBoundingClientRect();
          if (r.width && (r.x < b.x || r.right > b.right + .5 || e.tagName === "BUTTON" && (r.width > e.clientWidth + 1 || r.height > e.clientHeight + 1))) bad.push(e.textContent.slice(0, 40));
        } return bad;`);
      say(!found.length, `${part}: ${found.join(", ")}`);
    };
    await tab.send("DOM.enable"); await tab.send("CSS.enable");
    await tab.send("Page.navigate", { url: "about:blank" }); await tab.send("Page.navigate", { url: `${site}/?visitor=${l.code}` });
    await until(`const e = document.getElementById("loading"); return e?.classList.contains("gone") && getComputedStyle(e).opacity === "0" && document.querySelector("h1")`);
    const page = await tab.run(`await document.fonts.ready; const e = document.documentElement; return { lang: e.lang, dir: e.dir, title: document.querySelector("h1").textContent, tab: document.title, loading: document.getElementById("loading-title").textContent,
      from: document.getElementById("card-from").placeholder, to: document.getElementById("card-to").placeholder };`);
    say(page.lang === l.code && page.dir === (rightToLeft.includes(l.code) ? "rtl" : "ltr"), `the page has ${page.lang} and ${page.dir}`);
    say(page.title === form.title && page.tab === form.title && page.loading === l.site.page.loadingTitle, `the titles are ${page.title}, ${page.tab} and ${page.loading}`);
    say(page.from === (l.message.signature === "{sender}" ? form.fromHintExample : form.fromHint) && page.to === form.toHint, `the hints are ${page.from} and ${page.to}`);
    // The browser tells nothing about a hint, so each one is on the page as a text for a moment, with the font of the input.
    for (const hint of ["fromHint", "fromHintAsTyped", "fromHintExample", "toHint"].filter(h => form[h])) {
      const [wide, place, high, line] = await tab.run(`const input = document.getElementById("card-from"), s = getComputedStyle(input), e = document.createElement("span"); e.id = "hint"; e.textContent = ${JSON.stringify(form[hint])};
        e.style.cssText = "position:fixed;top:0;left:0;white-space:pre;font:" + s.font; document.body.append(e); await document.fonts.load(s.font, e.textContent); await document.fonts.ready; await new Promise(r => requestAnimationFrame(r));
        const c = document.createElement("canvas").getContext("2d"); c.font = s.font; const m = c.measureText(e.textContent);
        return [e.getBoundingClientRect().width, input.clientWidth - parseFloat(s.paddingLeft) - parseFloat(s.paddingRight), m.actualBoundingBoxAscent + m.actualBoundingBoxDescent, input.clientHeight];`);
      await fonts("#hint"); await tab.run(`document.getElementById("hint").remove()`);
      say(wide <= place, `${hint} is ${wide.toFixed(0)} px wide, and the input has ${place} px`); say(high <= line, `${hint} is ${high.toFixed(0)} px high, and the input has ${line} px`);
    }
    await fonts("h1"); await cut("form.card", "the form");
    say(await tab.run(`const [a, b] = ["#site-language", "#built-with-button"].map(s => document.querySelector(s).getBoundingClientRect()); return a.right <= innerWidth && b.x >= 0 && (b.right <= a.x || a.right <= b.x || a.bottom <= b.y || b.bottom <= a.y)`), "the language of the site and the badge are over each other");
    await press(`document.getElementById("make-card")`); await sleep(60); await cut("form.card", "the errors");
    await tab.run(`for (const [id, text] of [["card-from", "Noah"], ["card-to", "Emma"]]) { const e = document.getElementById(id); e.value = text; e.dispatchEvent(new Event("input", { bubbles: true })); }`); await sleep(80);
    await picture("form"); await press(`document.getElementById("site-language")`); await until(`return document.getElementById("languages-dialog")?.open`); await sleep(60);
    await cut("#languages-dialog", "the pop-up with the languages of the site"); await fonts("#languages-title"); await picture("languages");
    say(await tab.run(`return document.querySelectorAll("#language-list li").length`) === all.length && await tab.run(`return document.querySelector("#language-list [aria-current] .native").textContent`) === l.nativeName, "the list of the languages of the site");
    await tab.run(`document.getElementById("languages-dialog").close()`); await until(`return !document.getElementById("languages-dialog")`);
    await press(`document.getElementById("message-language")`); await until(`return document.getElementById("languages-dialog")?.open`); await sleep(60);
    await cut("#languages-dialog", "the pop-up with the languages"); await fonts("#languages-title");
    say(await tab.run(`const e = document.getElementById("language-search"), c = document.createElement("canvas").getContext("2d"), s = getComputedStyle(e); c.font = s.font; return c.measureText(e.placeholder).width <= e.clientWidth - 24`), "the hint of the search is too wide");
    await tab.run(`document.getElementById("languages-dialog").close()`); await until(`return !document.getElementById("languages-dialog")`);
    await press(`document.getElementById("built-with-button")`); await until(`return document.getElementById("built-with")?.open`); await sleep(60); await cut("#built-with", "the pop-up with the libraries"); await fonts("#built-with-title");
    say(await tab.run(`return document.querySelector(".built-with-about").closest("[lang]").lang`) === (l.site.libraries ? l.code : "en"), "the language of the texts about the libraries is wrong");
    await tab.run(`document.getElementById("built-with").close()`); await until(`return !document.getElementById("built-with")`);
    await press(`document.getElementById("make-card")`); await until(`return document.querySelector("img.qr")?.naturalWidth > 100`); await sleep(60);
    await cut("section.card", "the page with the link"); await fonts("h1");
    say(await tab.run(`return document.querySelector("h1").textContent`) === link.ready.replace("{name}", "Emma"), "the title of the link");
    const free = await tab.run(`return document.getElementById("share-url").clientWidth`); say(free >= 90, `the link has only ${free} px next to its button`);
    await picture("link"); return wrong;
  };
  await Promise.all(Array.from({ length: 6 }, async () => {
    const tab = await open(first);
    await tab.send("Emulation.setDeviceMetricsOverride", { width, height, deviceScaleFactor: 1, mobile: phone });
    await tab.send("Page.addScriptToEvaluateOnNewDocument", { source: `Object.defineProperty(navigator, "languages", { get: () => [new URLSearchParams(location.search).get("visitor") ?? "en"] });` });
    for (let l; (l = todo.shift());) { const wrong = await one(tab, l).catch(error => [error.message.slice(0, 300)]); check(`${l.code} ${l.englishName}`, !wrong.length, wrong.join("\n       ")); }
    check("no errors on the page", tab.errors.length === 0);
  }));
} else if (what === "languages") {
  const folder = resolve(import.meta.dirname, "../i18n"), all = readdirSync(folder).filter(file => file.endsWith(".json")).map(file => JSON.parse(readFileSync(join(folder, file), "utf8")));
  // Languages with no spaces between the words, as in `WordSpacing`.
  const joined = code => ["ja", "zh", "yue", "nan", "th", "lo", "km", "my"].includes(code.split("-")[0]), rightToLeft = ["ar", "fa", "he", "ur", "pa-Arab"];
  const plain = (l, text) => text.replaceAll("|", joined(l.code) ? "" : " "), names = { from: "Noah", to: "Emma" };
  const messageOf = l => [l.message.greetings[0].text.replace("{name}", names.to), plain(l, l.message.newYear), plain(l, l.message.wish), l.message.signature.replace("{sender}", names.from)];
  // Several languages at a time, each in its own window, because each card needs some seconds.
  const tabs = await Promise.all(Array.from({ length: 6 }, async () => {
    const tab = await open(first);
    await tab.send("Emulation.setDeviceMetricsOverride", { width, height, deviceScaleFactor: 1, mobile: phone });
    // The card plays 8 times faster: the clock of the frames has only its own time. It stops itself at the place with the name `stopAt`,
    // so that a slow computer misses no place.
    await tab.send("Page.addScriptToEvaluateOnNewDocument", { source: `Object.defineProperty(navigator, "languages", { get: () => ["en"] }); window.fast = 1;
      const ask = window.requestAnimationFrame.bind(window); let clock = 0, last = 0;
      window.requestAnimationFrame = f => ask(t => {
        if (window.stopAt && document.querySelector(".place-name")?.textContent === window.stopAt) window.fast = 0;
        if (t !== last) { clock += Math.min(95, (t - last) * window.fast); last = t; } f(clock); });` });
    return tab;
  }));
  // The boxes of the letters, and what is wrong with them. A browser tells the fonts that it really used only through this domain.
  const shown = `const box = e => { const r = document.createRange(); r.selectNodeContents(e); const b = r.getBoundingClientRect(); return { x: b.x, y: b.y, r: b.right, b: b.bottom }; };
    const inside = b => b.x >= 0 && b.y >= 0 && b.r <= innerWidth + .5 && b.b <= innerHeight + .5, apart = (a, b) => a.r <= b.x || b.r <= a.x || a.b <= b.y || b.b <= a.y;`;
  // The smallest free place between a letter of the letter page and a letter below it, as a part of the smaller one. A canvas tells
  // how high each letter is. `MessageLayout` keeps the same distance on the card.
  const closest = `const c = document.createElement("canvas").getContext("2d"), lines = [];
    for (const p of document.querySelectorAll(".letter-words > p")) {
      const s = getComputedStyle(p), size = parseFloat(s.fontSize), own = []; c.font = "400 " + s.fontSize + " " + s.fontFamily;
      for (const walk = document.createTreeWalker(p, NodeFilter.SHOW_TEXT); walk.nextNode();) for (const { segment, index } of new Intl.Segmenter(p.lang).segment(walk.currentNode.data)) {
        const r = document.createRange(); r.setStart(walk.currentNode, index); r.setEnd(walk.currentNode, index + segment.length);
        const b = r.getClientRects()[0]; if (!b || !segment.trim()) continue;
        const m = c.measureText(segment), base = b.top + m.fontBoundingBoxAscent; let line = own.find(l => Math.abs(l.base - base) < size * .4);
        if (!line) own.push(line = { base, letters: [] });
        line.letters.push({ size, x: b.left, r: b.right, y: base - m.actualBoundingBoxAscent, b: base + m.actualBoundingBoxDescent });
      }
      lines.push(...own.map(l => l.letters));
    }
    return Math.min(...lines.slice(1).flatMap((low, i) => lines[i].flatMap(a => low.filter(b => a.x < b.r && b.x < a.r).map(b => (b.y - a.b) / Math.min(a.size, b.size)))));`;
  const fontsOf = async (tab, selector) => {
    const { result: { root } } = await tab.send("DOM.getDocument"), { result: { nodeIds } } = await tab.send("DOM.querySelectorAll", { nodeId: root.nodeId, selector });
    const used = await Promise.all(nodeIds.map(nodeId => tab.send("CSS.getPlatformFontsForNode", { nodeId })));
    return [...new Set(used.flatMap(u => u.result.fonts.map(f => (f.isCustomFont ? "" : "of the device: ") + f.familyName)))];
  };
  const until = (tab, code) => tab.run(`const end = performance.now() + 15000; while (performance.now() < end) { const x = (() => { ${code} })(); if (x) return x; await new Promise(r => setTimeout(r, 20)); } throw new Error(${JSON.stringify(code)});`);
  const picture = async (tab, label, l) => writeFileSync(join(out, `${name}-${label}-${l.code}.jpg`), Buffer.from((await tab.send("Page.captureScreenshot", { format: "jpeg", quality: 80 })).result.data, "base64"));
  const one = async (tab, l) => {
    const wrong = [], say = (ok, text) => { if (!ok) wrong.push(text); };
    const address = part => `${site}/${part}#/2027/${Buffer.from(JSON.stringify([names.from, names.to, l.message.greetings[0].id, l.code])).toString("base64url")}`;
    const fresh = async part => { await tab.send("Page.navigate", { url: "about:blank" }); await tab.send("Page.navigate", { url: address(part) }); await until(tab, `const e = document.getElementById("loading"); return e?.classList.contains("gone") && getComputedStyle(e).opacity === "0"`); };
    const right = async (selector, text, part) => {
      const found = await tab.run(`const e = document.querySelector(${JSON.stringify(selector)}); if (!e) return null; const o = e.closest("[lang]"); return { text: e.textContent, lang: o.lang, dir: getComputedStyle(e).direction };`);
      say(found?.text === text && found.lang === l.code && found.dir === (rightToLeft.includes(l.code) ? "rtl" : "ltr"), `${part}: ${JSON.stringify(found)}`);
      const fonts = await fontsOf(tab, selector);
      say(fonts.length && !fonts.some(f => f.startsWith("of the device")), `${part}: the fonts are ${fonts}`);
    };
    await tab.send("DOM.enable"); await tab.send("CSS.enable");
    await fresh(""); await until(tab, `return document.getElementById("rocket")`); await sleep(150);
    await right("#rocket span", l.buttons.tap, "the rocket");
    say(await tab.run(shown + `return inside(box(document.querySelector("#rocket span")))`), "the text at the rocket is not inside of the page");
    say(await tab.run(shown + `const text = box(document.querySelector("#rocket span")); return ["rocket", "built-with-button"].every(id => { const r = document.getElementById(id).getBoundingClientRect(); return apart(text, { x: r.x, y: r.y, r: r.right, b: r.bottom }); })`), "the text at the rocket is over the ring or the badge");
    await picture(tab, "rocket", l);
    await tab.run(`document.getElementById("rocket").click()`); await until(tab, `return document.getElementById("skip")`);
    for (const place of ["sydney", "seoul", "london"]) {
      await tab.run(`window.stopAt = ${JSON.stringify(l.places[place])}; window.fast = 8`); await until(tab, `return window.fast === 0`); await sleep(60);
      await right(".place-name", l.places[place], place);
      say(await tab.run(shown + `const a = box(document.querySelector(".place")), b = document.getElementById("skip").getBoundingClientRect(); return inside(a) && b.right <= innerWidth && apart(a, { x: b.x, y: b.y, r: b.right, b: b.bottom })`), `${place}: the name is not inside of the page, or Skip covers it`);
    }
    await right("#skip", l.buttons.skip, "Skip");
    await tab.run(`document.getElementById("skip").click(); window.stopAt = null; window.fast = 8`); await until(tab, `return document.getElementById("again")`);
    await right("#again", l.buttons.again, "Watch again"); await right(".end .own", l.buttons.sendYourOwn, "Send your own");
    say(await tab.run(shown + `const [a, b] = [...document.querySelectorAll(".end button")].map(e => { const r = e.getBoundingClientRect(); return { x: r.x, y: r.y, r: r.right, b: r.bottom }; }); return inside(a) && inside(b) && apart(a, b)`), "the buttons at the end are not inside of the page, or 1 covers the other");
    const heard = await tab.run(`return [...document.querySelectorAll("main .sr[aria-live] p")].map(e => e.textContent)`);
    say(JSON.stringify(heard) === JSON.stringify(messageOf(l)), `a screen reader hears ${JSON.stringify(heard)}`);
    await fresh("?debug=text"); await until(tab, `return document.querySelector(".letter")`); await sleep(150);
    for (const [selector, text] of [["year", l.calendar.redSheepYear.replace("{year}", "2027")], ...["greeting", "new-year", "wish", "signature"].map((s, i) => [s, messageOf(l)[i]])]) await right(".letter-" + selector, text, "the letter, " + selector);
    await right(".letter .own", l.buttons.sendYourOwn, "the letter, Send your own");
    say(await tab.run(shown + `const paper = document.querySelector(".letter-paper").getBoundingClientRect(); return [...document.querySelectorAll(".letter-words > *")].map(box).every(b => b.x >= paper.x + 10 && b.r <= paper.right - 10)`), "the letter: a text is wider than the paper");
    const free = await tab.run(closest); say(free >= .05, `the letter: the free place between 2 lines is ${free.toFixed(3)}`);
    await picture(tab, "letter", l);
    check(l.code.padEnd(12) + l.englishName, wrong.length === 0 && tab.errors.length === 0, [...wrong, ...tab.errors].join("\n       "));
    tab.errors.length = 0;
  };
  const waiting = [...all];
  await Promise.all(tabs.map(async tab => { while (waiting.length) { const l = waiting.shift(); try { await one(tab, l); } catch (error) { check(l.code, false, String(error)); } } }));
  check(`${all.length} languages`, all.length === 70);
} else {
  await send("Page.navigate", { url: card }); await rocket(); await sleep(2500);
  await run(`window.frames_ = []; let last = performance.now(); const f = () => { const now = performance.now(); window.frames_.push([now, now - last]); last = now; requestAnimationFrame(f); }; requestAnimationFrame(f);`);
  if (slow > 1) await send("Emulation.setCPUThrottlingRate", { rate: slow });
  await click(id("rocket"), "the rocket");
  await wait(`return ${id("skip")} && true`, "the start"); const begun = await run(`return performance.now()`);
  await sleep(36500);
  const frames = await run(`return window.frames_`);
  const parts = { wait: [-2, 0], Sydney: [0, 5.2], "Seoul far": [5.2, 8.1], "Seoul close": [8.1, 14.9], London: [14.9, 22.9], calendar: [22.9, 26], sunrise: [26, 29.1], letters: [29.1, 34.3] };
  console.log(name + ", GPU " + (await run(`const g = document.createElement("canvas").getContext("webgl2"); return g.getParameter(g.getExtension("WEBGL_debug_renderer_info").UNMASKED_RENDERER_WEBGL)`)));
  for (const [part, [a, b]] of Object.entries(parts)) {
    const mine = frames.filter(([t]) => t >= begun + a * 1000 && t < begun + b * 1000).map(([, d]) => d);
    if (!mine.length) continue;
    const fps = 1000 * mine.length / mine.reduce((x, y) => x + y, 0);
    console.log(`  ${part.padEnd(12)} ${fps.toFixed(0)} frames per second, slowest ${Math.max(...mine).toFixed(0)} ms, over 25 ms: ${mine.filter(d => d > 25).length} of ${mine.length}`);
  }
}
check("no errors on the page", errors.length === 0);
end(failed ? 1 : 0);
