# AGENTS.md

A racing game that COBOL draws in the browser. `README.md` says what each program does.

| Path | What |
|---|---|
| `cob/` | the game: `RACE` (CPU, cobgl's JavaScript target) and the GPU programs `ROAD`, `CARS`, `BODY`, `LENS` |
| `site/` | the page: `app.js` runs RACE, feeds the stage and edits the code; `sound.js` synthesizes every sound |
| `tools/` | `sim.mjs` drives a whole night with the robot; `glsl.mjs` validates the shaders |
| `vendor/cobgl/` | cobgl's `src/`, unchanged, at `COMMIT` |

Rules:

- If a picture can be computed in COBOL, compute it in COBOL. The page only passes numbers and text.
- RACE decides everything; the GPU programs only paint what it put in `ROWS`, `SPRITES`, `SCENE` and `HUD`.
- A number worth playing with goes in WORKING-STORAGE with a `VALUE` and an 88 `THRU` range: that makes it a slider.
- Every program has to compile in GnuCOBOL as well. Fixed format, columns 8 to 72, no continuation lines.
- Keep the track, cars and look original. Don't edit `vendor/`; fix cobgl and copy it again.
- Deploying to Pages waits for the repository variable `PAGES_LIVE`.
