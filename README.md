# New Year card

A site to send a Happy New Year card with a link: https://new-year.kevinly.dev

1. The sender selects the language of the message, types the names (From and To), and selects how the message starts. The hint in From depends on the language, so the language is the first input. For a card with no name, the sender selects `Send without a name`.
2. The site shows a link and its QR code. A link with more than 1,452 characters, for example with 21 family emoji in each name, needs a QR code that is hard to scan, so the page shows no code and tells the sender. The sender can look at the card first.
3. The link opens the card. The receiver taps the rocket, and a 34-second animation starts with sound and background music: the fireworks in Sydney, the Bosingak bell in Seoul, Big Ben in London, a calendar that turns to 1 January 2027, and the first sunrise with the message.
4. `Skip` goes to the sunrise. At the end there are `Watch again` and `Send your own`.

There is no backend. The names are in the link, so anyone who has the link can read them. In the normal link, they are after `#`, and the browser does not send that part to the web host (GitHub Pages). The link for LinkedIn and Discord sends them to the web host (see [The link for LinkedIn and Discord](#the-link-for-linkedin-and-discord)). The site can use Google Analytics, and it does not send the names there (see [Google Analytics](#google-analytics)).

## Build

You need Java 21, sbt and Node.js 24.

| Task | Command |
|---|---|
| Install the npm packages | `npm ci` |
| Start the site for development | `npm run dev` |
| Start it for a phone in the same network, with HTTPS | `npm run dev:phone` |
| Run the tests | `sbt testFull` |
| Format and lint | `sbt scalafixAll`, then `sbt scalafmtAll` |
| Build the site into `dist/` | `npm run build` |

`npm run dev:phone` has its own port, 5443, so it can run beside `npm run dev`. Its certificate is made on your computer, so the phone shows a warning the first time. Over plain HTTP the card works too, but the phone can dim the screen while it plays (`ScreenLight`).

`npm run dev`, `npm run dev:phone` and `npm run build` first run `sbt gen/run`, which writes `index.html` and `card.html`. Do not edit these files, edit `IndexHtml.scala`. Vite starts its own sbt. If an sbt server of this project already runs, stop it first with `sbt --client shutdown`.

## Code

- `modules/core` is the pure logic: the timeline (`CardTime`), the fireworks, the colors, the layout of the message, the names and the link. Its tests run on the JVM and in Node.js.
- `modules/languages` checks the files in `i18n` and writes the Scala code of the languages for `core`.
- `modules/web` is the site: `app` has the state and the decisions (Tyrian), `view` has the pages, `paint` draws the card, and `util` has the browser parts. `CardPlayer` is the clock of the card, and `SoundService` plays the sounds.
- `modules/gen` writes `index.html` and `card.html` on the JVM.
- `tools` has scripts that look at the site in headless Chrome.

## The drawing

Every part of a scene is a sheet of paper that throws a shadow on the sheets below it (`Pen.sheet`). A phone needs much longer to draw a sheet than to move it, so:

- `Pen` draws a sheet on a 2D canvas and sends it to the graphics chip as a picture. It draws the sheet again only when its content changes. `Refresh` says when that is, and a sheet with a small change waits for a frame with less work (`Pen.Budget`).
- `Stage` moves, turns and scales the pictures on the graphics chip and gives them their shadows. So a new movement belongs in the `place` of a sheet (`Lay`), not in its drawing.
- The chip draws the sparks, the snow, the lights (`Shapes`), the water and the sky itself.
- The scene that comes next is drawn early, a bit in each frame (`CardPainter.drawNext`).
- At the end of each frame, a WebGL2 shader (`PaperShader`) gives the picture its paper grain and adds the light of the sparks and the sun.
- When most frames come late, the picture gets less sharp (`Pace`).
- The browser can take the WebGL context away, for example while a phone shows another app. `CardPlayer` then stops the card and its sounds, makes a new `CardPainter` when the context comes back, and continues from the same moment. When it does not come back in 3 seconds, the visitor reads the message as a text.
- When the drawing fails, in the first frame or later, `CardPlayer` stops the card, and the visitor gets the letter: the message as a text on a paper card. `LetterPainter` draws the animal of the year on it with a 2D canvas only. When this fails too, the words stay. To see the letter in any browser, put `?debug=text` before the `#` of a card, for example `http://localhost:5173/?debug=text#/2027/...`.

After a change of the drawing, measure the time for each frame in Safari's engine and in Chrome. The goal on a computer is about 4 ms, because a phone is slower:

```sh
sbt web/fullLinkJS
node tools/speed/speed.mjs safari 390 760
node tools/speed/speed.mjs chrome 390 760
```

With `Effort.Exact`, all sheets are new in each frame, and the frame depends only on its time, the content and the size of the picture. So a still of the site can be compared with the approved mock-up:

```sh
sbt web/fastLinkJS
node tools/stills/stills.mjs <out folder> seoul 960 540 en "7.6,13.5" --mock <card.html of the mock-up>
```

`node tools/flow.mjs dist <out folder> flow 390 844` clicks through the built site, `focus` in place of `flow` checks the keyboard focus, `lost` takes the WebGL context away, `broken` makes the drawing fail, `kept` checks that the form and the pop-ups stay as they are then, `silent` makes the sound fail, `away` leaves the page and comes back, `links` checks the link for LinkedIn and Discord, `long` checks a link that is too long for a QR code, `memory` checks that the canvases that the drawing no longer needs are gone, `languages` checks a card in each language, `site` checks the site in each language, and `speed` measures the frames per second.

Rules for each change:

- The sun never has rays, in any scene, icon or preview picture. Rays can look like the Rising Sun flag. Use only a soft glow.
- Firework bursts start at least 0.4 seconds apart, so there are never more than 3 flashes in 1 second. `FireworksSpec` checks it.
- The signs in Seoul stay in Korean in every language.

The card also moves for a visitor who asks the device for less motion (`prefers-reduced-motion`). The visitor starts it with a tap, and `Skip` goes to the end. So do not add a rule for this setting.

## Languages

The site and a card can be in 70 languages. The site takes the first language of the browser that it has, and the visitor can select another one with the button that has a globe. A card shows the site in the language of the card, and so does the form that the receiver opens from it, because the receiver understands this language (`Model.shownSite`). Its pop-up and the one of the language of the message have the same search (`LanguagesView`). Each language is one file in the folder `i18n`, and the build checks it:

- `message` has the greetings, the wish and the signature. The signature can be only `{sender}`, for example when the right words around the name depend on the receiver, such as `드림` or `가` in Korean, and `Love,` or `From` in English. Then the sender types them in From, and the hint there says so (`fromHintAsTyped` or `fromHintExample`).
- `places` has the names of the 3 places, `calendar` has the texts of the wall calendar, and `buttons` has the texts of the buttons on the card.
- `site` has the texts of the site: the form, the page with the link, the titles of a card and the pop-ups. `libraries` in it tells what the site uses each library for. Only English and Korean have it, and the other languages show the English texts there.
- The hint in From is `fromHintExample` when the message is in the language of the site, for example `Example: Love, Noah`. Only a language whose signature is `{sender}` has this text. In the other languages the card adds the closing words, so the hint is `fromHint`, which asks only for the name. A hint must fit in its input: about 280 pixels on a phone with a width of 360.
- `backTranslation` has the main texts and the texts of `site` translated back to English, for a reviewer who does not know the language. `confidence` and `notes` are for the reviewer too. The site uses none of them.

`newYear` and `wish` have a `|` where a new line starts, and `newYearTall` and `wishTall` have the same words with shorter lines for a phone. The `|` is in the place of a space. In a language with no spaces between the words, such as Japanese and Thai (see `WordSpacing`), it is in the place of nothing, and a space before the `|` is a part of the text.

Two AI models, GPT-6.2 Sol and Gemini 4 Neon, translated the 68 languages other than English and Korean, each one alone, first the card and then the site. The files have the best parts of both, and both models checked them again. No native speaker has checked them, so corrections are welcome.

Do not change or remove the code of a language or the `id` of a greeting. The links that people already have use them. `LanguagesSpec` has all of them, so add a new language there too.

A name can be in any script, and `MessageFont` chooses the fonts. A letter that the main font does not have changes the font of the whole card. After a change of a text, look at the card in each language:

```sh
sbt web/fastLinkJS
node tools/stills/stills.mjs <out folder> phone 390 844 all "23.4,25.9,34.3"
npm run build
node tools/flow.mjs dist <out folder> languages 390 844
```

The first tool draws both pages of the calendar and the message. The second one checks the words, the fonts and the places of the texts on the page.

After a change of a text in `site`, look at the site in each language too. The tool checks the direction, the fonts and the width of the texts, and that each hint fits in its input:

```sh
node tools/flow.mjs dist <out folder> site 360 740
```

The signs in the drawing have their characters in `font-signs.css`, so the first picture does not wait for large fonts. After a change of a sign, run `uv run --with 'fonttools[woff]' tools/fonts/signs.py`.

## Links and years

A normal link is `#/<year>/<code>`, and the code has the names, the greeting and the language. People keep their links, so each change must keep them readable. `RouteSpec` has examples.

For a card of the next year, add the year to `CardYear` with its animal. The compiler then shows where the drawing of the animal is missing (`CalendarPage.animal`). The old links still show their own year.

### The link for LinkedIn and Discord

| Link | Address | The web host gets the names |
|---|---|---|
| The green button `Copy link`, also the QR code and `Share` | `/#/<year>/<code>` | No |
| The small text `Copy link` after `Only for LinkedIn or Discord`, at the end of the page | `/card?m=<code>` | Yes |

With the normal link, the preview in LinkedIn and Discord opens the first page and not the card. The tests of the Christmas site showed this ([kevin-lee/xmas#36](https://github.com/kevin-lee/xmas/issues/36)). An app does not run the script of the page, and `og:url` in `index.html` has the address of the first page. So the other link opens `card.html`, which is `index.html` with no `og:url`. It also asks search engines not to list it, and it moves the query after `#` before the Google tag loads (see [Google Analytics](#google-analytics)).

`LinkCode` makes the code in the query, and the code also has the year. A Base64 decoder cannot read it, but it is not encryption, because this repository has the code that reads it.

## Sounds

One tap on the rocket starts one `AudioContext`, and all sounds go through it, because an iPhone allows the sound only then. `SoundPlan` has the time of each sound. `static/public/assets/audio/sources.txt` tells where the recordings come from. All other sounds are generated in the browser.

The background music is the song Morning Hope. It starts with the tap, `Skip` does not stop it, and it plays once until its end, also after the last message. The browser streams it (`Song`), because the whole decoded song takes about 80 MB, and it downloads the song only after the tap. The screen stays on until the end of the song, because a phone that turns its screen off stops the music. The generated chords and notes of the sunrise are in another key, so they play only when the music did not begin before them. `MusicVolume` in `SoundService` is its volume. To make the file again from the original song:

```sh
ffmpeg -ss 0.7 -i <song> -map 0:a -map_metadata -1 -c:a copy static/public/assets/audio/morning-hope.mp3
```

## Preview of a shared link

A message app shows `static/public/assets/link-preview.jpg` for each link. The build does not make it. To make it again:

```sh
node tools/stills/stills.mjs <out folder> link-preview 1200 630 en "5.75" --headline "Happy New Year!"
```

Apps keep a preview that they already loaded. To make them load a new picture, give the file a new name.

## Deploy

A pull request starts `.github/workflows/ci.yml`, which checks the format, runs the tests and builds the site. A push to `main` starts `.github/workflows/deploy.yml`, which runs the same checks again and publishes the site to the `gh-pages` branch only when they pass. `static/public/CNAME` has the address of the site.

### Google Analytics

The site uses Google Analytics 4 when the repository has the Actions secret `GA_TRACKING_ID`, with one Measurement ID or more IDs separated by commas. With no secret, and in a local build, the page has no Google tag.

The address and the title of a card have names, so the site sends each page view itself with a fixed address and title (`TrackedPage`). These rules keep the names away from Google:

- The tab title has no name until the Google tag of each ID is ready, because the tag sends the title when it starts.
- The tag can read the part of the address after `#`, and it sends the address of a form. So the form has `action="./"`, and no form or link of the site may have the address of a card.
- The tag sends the address of the page with its query, also in a first page view that it sends by itself. So no address may have a name in the query while the tag runs. `card.html` moves its query after `#` first, and `index.html` does the same when the query has a card.

In the GA4 data stream, turn off Enhanced measurement, Page views, "Page changes based on browser history events".

## License

The code is under the [MIT License](LICENSE). These parts are not under it:

- The logos in `static/public/assets/logos` and `static/public/assets/scala-logo.svg`. They belong to their owners, and the site uses them only to name the projects.
- The recordings in `static/public/assets/audio`. The Korean bell is under the Korea Open Government License (KOGL) Type 1, and its source must be named. The background music, `morning-hope.mp3`, is by kevinly, made with Google Flow Music, and it has no open license. The others are Creative Commons Zero (CC0). `sources.txt` in the same folder has the sources.
- The fonts, which are under the SIL Open Font License. `static/public/assets/font-licenses.txt` has the notices.
- The libraries that the script of the built site has, for example Cats, Scala.js and `qrcode-generator`. `static/public/assets/library-licenses.txt` has their notices.

`LicenseNoticesSpec` compares the notices of the npm packages with both files, so an update that changes one fails the tests until the file is correct. For the Scala libraries it compares only the names, because their packages have no license file. So check their notices by hand after an update.
