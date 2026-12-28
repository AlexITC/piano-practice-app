# Piano Practice

Browser tools for practising piano, played on a real piano over MIDI. Three pages, one static site:

- **Sight reading** (`index.html`): endless random sheet music that advances as you play.
- **Practice a MIDI file** (`practice.html`): a Synthesia-style view with an 88-key keyboard and falling notes that wait for you.
- **Song library** (`gallery.html`): a folder of your MIDI files shown as cards with covers; each opens in the practice page.
- **Practice with a video** (`video.html`): a video file with a loop, speed, mute and the piano's lowest keys as a remote control (restart, previous/next section, half, double). The video waits at the loop start until you play any key. The file stays on your computer; the browser must be able to play its format. A YouTube link works too (the player and Google's script load only once you open a link; some videos cannot be embedded).

The app is frontend-only: a static site built from one Scala.js module. There is no server and no database; settings live in the browser (`localStorage`) or in the page URL. The pages load [PostHog](https://posthog.com) web analytics (EU cloud, `frontend/src/main/static/analytics.js`), which records page views. A `before_send` hook removes the query string and fragment from every URL first, so a song name or the settings in a link are not sent.

Live site: <https://alexitc.github.io/piano-practice-app/>

## Features

### Sight reading

- Endless random grand-staff music that scrolls as you play, keeping the current note in the middle; played notes stay visible in grey.
- Hand modes: right, left or both. In both-hands mode each step has one or two notes.
- Input: on-screen piano keyboard (mouse or computer keys, with black keys and a marked middle C) or a real piano over Web MIDI, connected automatically.
- Sound through Web Audio, with a mute toggle and a "Piano sound" checkbox (on the practice page: Mute on the bar, Piano sound in the settings popover; off gives the earlier plain synth sound): recorded grand piano notes (Salamander Grand Piano, CC BY 3.0, see below) that follow key velocity and, when a take plays back, the sustain pedal; wrong-key feedback on the staff and the keyboard.
- Streak and records (single hand and both hands), and note names in English or Spanish (`C4` / `Do4`), kept in `localStorage`.

### Practice a MIDI file

- Load a `.mid` file (formats 0 and 1), or a MusicXML score (`.musicxml`, `.xml`, or compressed `.mxl`; each staff of each part becomes a track, ties are joined, grace notes are played as short notes, trills, mordents, turns and rolled chords are played out ("Grace notes" and "Ornaments" lists choose Required, Shown only or Hidden for those notes; the defaults are Required for grace notes and Shown only for ornaments, where the extra notes fall but are not asked for in Practise mode), repeats, numbered endings, D.C., D.S., Fine and To Coda are followed), by choosing it or dropping it on the page; each track or channel gets its own colour. Notes fall onto an 88-key keyboard and the song waits until you play the right keys, black keys included.
- Per track: "I play it", "Plays itself" (it sounds as the song passes) or "Hidden".
- Loop any range of bars and beats, typed or dragged on a timeline strip; it defaults to the whole song. Tempo and zoom sliders. The tempo slider is a speed percent of the written tempo (100 is as written, 50 halves every section) and shows the written tempo at the playhead, like "♩=120 · 50% = 60". Tempo changes (MusicXML tempo marks and metronome marks, MIDI tempo events) and time signature changes are followed: the falling notes, bar lines and numbers, loops, times and auto-play all use them. Tempo changes are steps; a text-only "rit." is not applied.
- Listen mode plays every track by itself so you can find the passage you want; Practise mode is the wait mode. Space pauses and resumes, the arrow keys seek a beat (Shift: a bar) and Home goes to the loop start. Seek by clicking the timeline strip, typing a bar.beat, or dragging or scrolling the falling notes; while paused, "Set loop start here" and "Set loop end here" mark the loop.
- Slide a loop along the strip by dragging inside it, or step it by its own length with Previous and Next.
- Easy mode: one note of a chord is enough to move on (wrong notes still do not). The track chips and one compact bar (play, mode, tempo, loop buttons, Mute, a MIDI status dot and a gear) sit above the piano, and the pages have no big title, so the keyboard stays in view. The gear (or the S key; Esc or a click outside closes it) opens a settings popover over the lane with the Practice, Look, Sound and MIDI, Loop and Tools groups (Easy, Fingering, Grace notes, Ornaments, Hands, Loop start, Zoom, Effects, Piano sound, the MIDI device and its status, exact loop fields, Record, saving in the folder, Reset to defaults). Every control has a tooltip. "Sound output" (Sound and MIDI group) chooses where the song's own sound goes: Speakers (default), MIDI (your piano only, so you hear it in headphones plugged into the piano), Both or None; Mute silences the choice. MIDI output needs the piano to accept MIDI over USB, and with the piano's local control on it can sound twice, only for notes you play yourself (those are never sent). It is picked by the input device's name, else the first output, with a select when there are several. Saved with the song's settings and in the link as `out=midi|both|none`; notes are released when playback pauses, seeks, loops, the song or setting changes, Mute is toggled or the page closes.
- Loop start: right away, or hold until you play a key.
- Effects: Plain, Neon, Sparks, Flames, Fireworks, Ripple, Lightning, Confetti, with a strength setting. Fast repeats of one pitch alternate in tone and show a `×N` badge; notes on black keys are darker with an outline.
- Settings are kept in the URL (`speed`, `zoom`, `from`/`to`, `tracks`, `fx`, `level`, `start`, `easy`, `split`, `fingers`, `grace`, `ornaments`), so a link reproduces them; "Reset to defaults" clears them. An old `bpm` value in a link or saved settings still works: it becomes a percent of the song's first tempo. They are also remembered per song in the browser (by file content, so a renamed or re-dropped file finds them), and a library song can keep a `<title>.settings.json` in its folder (use "Save settings in the folder", Chrome or Edge). A link with settings wins over the remembered ones. Songs open on their first four bars. A song with one track (both hands together) has a "Hands" list that splits it into right and left hand at a pitch (C3 to C5, middle C is C4), so each hand can be practised or played on its own. A MusicXML score that carries finger numbers shows them on the falling notes (a "Fingering" checkbox hides them). A score with grace notes plays them as short notes (slashed ones just before the main note, unslashed ones taking part of its length); the "Grace notes" list (Required: wait mode asks for them, Shown only: they fall and sound but are not asked for, Hidden) sets what they do; in links `grace=0|show|req` and `ornaments=0|show|req`, where an old `0` still means Hidden and a missing value means the default. From the piano, the lowest keys are shortcuts (the "Piano shortcuts" button in the status row shows them): A0+B0+C1 restart the loop, A0+B0 and B0+C1 go to the previous and next section, A0+A#0 halves it and A#0+B0 doubles it (keeping the start, the end moves right). Loop drags on the strip snap to whole bars (hold Shift for beats), and each loop end has -1/+1 bar buttons. You can record yourself: A7+B7+C8 (the top three white keys) or the Record button starts and stops a take, the last five are listed with a Play button (practice is held where it was while one plays, and any key or click stops it) and a Download link for a `.mid` file with velocities and the sustain pedal.
- Keeps the screen awake while you play (released after a minute without keys), while the app plays by itself (Listen mode, auto-play tracks, a take) and while a video plays on the video page; asked again when you return to the tab.

### Song library

- Choose a folder once (Chrome/Edge, File System Access API); `Name.mid` (or `.musicxml`, `.mxl`) is the title and `Name.jpg`, `.png` or `.webp` next to it is the cover. Songs without a cover get a generated one.

## Project structure

| Module | Path | What it is |
|---|---|---|
| `frontend` | `frontend/` | The whole app: a Scala.js single-page app using [Laminar](https://laminar.dev), plus the pure logic (package `sightreading.shared`: settings, note generator, score state machine, MIDI file parser, practice engine, effects) in plain Scala files with no DOM use. |
| `root` | `.` | Aggregates `frontend`, so plain `sbt compile`, `sbt test` and `sbt dist` work. |

## Prerequisites

- **[SDKMAN!](https://sdkman.io)**: manages JDK and sbt. `.sdkmanrc` pins **Temurin JDK 25** and **sbt 1.13.1**. These pins date from when the project had a backend; they are kept as they are, and relaxing them later is possible.
- **[nvm](https://github.com/nvm-sh/nvm)**: manages Node. `.nvmrc` selects the latest LTS (26.x at the time of writing). Node is needed to run the tests (they run on Scala.js); building the app does not need it.
- *Optional:* **Docker** with Compose (Rancher Desktop works), to serve the built site. The JDK's `jwebserver` works instead.

In every new terminal, from the project root:

```sh
sdk env install   # first time only: installs the pinned JDK/sbt if missing
sdk env           # selects them for this shell
nvm install       # first time only: installs the Node LTS from .nvmrc
nvm use
java -version     # must report 25.x
```

(`sdkman_auto_env=true` in `~/.sdkman/etc/config` makes SDKMAN switch automatically when you `cd` here.)

## Build and run

`sbt dist` builds the static site into `dist/` (`index.html`, `practice.html`, `gallery.html`, `video.html`, `main.js`, `main.js.map`, `vexflow.js`). Any static file server can serve that folder.

One command to build and serve it on <http://localhost:8080> with Docker (`docker-compose.yml` runs `nginx:1.28-alpine` with `./dist` mounted read-only):

```sh
sbt dist && docker compose up -d
docker compose down   # to stop
```

Without Docker, use the JDK's built-in server:

```sh
sbt dist && jwebserver -d "$PWD/dist" -p 8080
```

Web MIDI needs a secure context; `http://localhost` counts as one, so both options above work. After editing code, run `sbt dist` again and reload the page (the server serves `dist/` directly, no restart needed).

## Everyday commands

| Task | Command |
|---|---|
| Compile | `sbt compile` |
| Run the unit tests (Scala.js on Node) | `sbt test` |
| Build the static site into `dist/` | `sbt dist` |
| Link the JS bundle only | `sbt frontend/fastLinkJS` |

## Project layout

```
.sdkmanrc / .nvmrc          pinned JDK, sbt and Node versions
docker-compose.yml          serves dist/ on localhost:8080 (nginx)
build.sbt                   the frontend module and the `dist` task
project/                    sbt version and plugin (Scala.js)
frontend/src/main/scala/    sightreading/frontend: Laminar UI (Main, ui/, input/, audio/, notation/, library/, system/)
                            (storage/ is the only code that touches localStorage)
                            sightreading/shared: pure logic, no DOM
frontend/src/main/static/   the three HTML pages and the vendored vexflow.js (copied into dist/)
frontend/src/test/scala/    munit tests for the pure logic
.github/workflows/          CI (lint, tests, build) and the GitHub Pages deploy
```

## Known limitations

- Web MIDI works in Chrome, Edge and Firefox, not Safari, and needs HTTPS or localhost. Firefox only asks to add its small MIDI add-on while a piano is plugged in and switched on; with none present it refuses, and "Try again" asks once the piano is there.
- Browsers only start audio after a user click; the app shows "Click anywhere to enable sound" until then.
- The layout is fixed-width and needs a screen at least 1024 px wide; narrower windows show a message instead of the app.
- The site is deployed to GitHub Pages from `main` (`.github/workflows/pages.yml`); the build uses `fastLinkJS` (a production build would use `fullLinkJS`).
- The song library needs the File System Access API (Chrome/Edge); without it, `practice.html` still opens a single file.

## Credits

- Piano sound: [Salamander Grand Piano](https://sfzinstruments.github.io/pianos/salamander) by Alexander Holm, [CC BY 3.0](https://creativecommons.org/licenses/by/3.0/), in the compressed form published by Tone.js (`frontend/src/main/static/samples/`).
