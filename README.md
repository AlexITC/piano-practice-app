# Sight-Reading Trainer

A browser app for practising piano sight reading. It generates endless random sheet music; you play it on an on-screen keyboard or a real piano over MIDI, and the music advances as you play. See [docs/prd.md](docs/prd.md) for the product scope.

The app is frontend-only: a static site built from one Scala.js module. There is no server and no database; settings live in the browser (see [ADR-006](docs/adr/006-frontend-only.md)).

## Features

- Endless random grand-staff music that scrolls as you play, keeping the current note in the middle; played notes stay visible in grey.
- Hand modes: right, left or both. In both-hands mode each step has one or two notes.
- Input: on-screen piano keyboard (mouse or computer keys, with black keys and a marked middle C) or a real piano over Web MIDI, connected automatically. With MIDI, both hands are played together; with the virtual keyboard, one after the other.
- Sound through Web Audio, with a mute toggle.
- Wrong-key feedback on the staff and the keyboard.
- Streak and records (single hand and both hands), kept in `localStorage`.
- Note names in English or Spanish (`C4` / `Do4`).

Settings (hand mode, mute, note language) and records are remembered in the browser.

## Project structure

| Module | Path | What it is |
|---|---|---|
| `frontend` | `frontend/` | The whole app: a Scala.js single-page app using [Laminar](https://laminar.dev), plus the pure logic (package `sightreading.shared`: settings, note generator, score state machine) in plain Scala files with no DOM use. |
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

`sbt dist` builds the static site into `dist/` (`index.html`, `main.js`, `main.js.map`, `vexflow.js`). Any static file server can serve that folder.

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
frontend/src/main/scala/    sightreading/frontend: Laminar UI (Main, ui/, input/, audio/, notation/)
                            (storage/ is the only code that touches localStorage)
                            sightreading/shared: pure logic, no DOM
frontend/src/main/static/   index.html and the vendored vexflow.js (copied into dist/)
frontend/src/test/scala/    munit tests for the pure logic
docs/                       PRD, ADRs, user stories, dependency licenses
REFLECTION.md               notes on how the project was built
```

## Known limitations

- Web MIDI works in Chrome/Edge (and Firefox), not Safari, and needs HTTPS or localhost.
- Browsers only start audio after a user click; the app shows "Click anywhere to enable sound" until then.
- The layout is fixed-width and needs a screen at least 1024 px wide; narrower windows show a message instead of the app.
- ADRs 001–005 describe the original backend design and are superseded by [ADR-006](docs/adr/006-frontend-only.md).
- There is no hosting or deployment setup; the build uses `fastLinkJS` (a production build would use `fullLinkJS`).
