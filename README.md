# Batch Window Racer

A racing game through the nightly batch window, drawn by COBOL.

**Play it: [cobolverse.github.io/batch-window-racer](https://cobolverse.github.io/batch-window-racer/)**

It's 01:00 and your job is last in the queue. Overtake the other jobs, steer round the ABENDs, keep your return code low
enough to be let into the pits, and end before the online day starts at 06:00 and cancels you.

There are no images and no sound files. Five COBOL programs make the game, and four of them run on your graphics card, once
for every pixel of every frame. [cobgl](https://github.com/cobolverse/cobgl) compiles them as the page loads, and again when
you change one. The code is next to the road: your job's car is the WORKING-STORAGE at the top of `RACE`, and an edit is on
the road a moment later, while you drive.

| Program | |
|---|---|
| [`RACE`](cob/RACE.cbl) | the game, on the CPU: the car you can edit, the night's job stream as a track, the physics, the other jobs, and what the camera sees, one line of road for every row of the screen |
| [`ROAD`](cob/ROAD.cbl) | the sky over the machine room, the raised floor, the road and the tunnels |
| [`CARS`](cob/CARS.cbl) | a vertex program: puts every sprite RACE placed on the screen |
| [`BODY`](cob/BODY.cbl) | paints inside each sprite: jobs, your job, racks, tape drives, gantries, ABENDs, sparks |
| [`LENS`](cob/LENS.cbl) | the camera: shake, tilt, speed smear, streaks, flashes, and the console on top |

## The night

- **The track** is the job stream: `STEP010 IEFBR14` to `STEP099 CLEANUP`, one stretch of road per step, its name on a gantry.
  `DB2REORG` and the end of `ARCHIVE` are tunnels.
- **The other jobs** are 22 cars with job names on their plates. Pass one and you move up the queue and earn boost; pass close
  at speed for a near miss and more.
- **ABENDs** lie on the road. `S0C7` is a pool of bad packed decimal that spins you, `S0C4` a wall of storage you may not touch,
  `B37` a lane closed for want of space. Each adds to your return code, and a return code of 16 is `ABEND U0016`: you restart
  from a checkpoint and lose twelve minutes.
- **The pits** are steps with `COND=(n,LT)`. As in JCL, the step is bypassed when `n` is less than your return code, so a
  battered job is turned away. A pit that runs refills your CPU time and brings the return code back down.
- **CPU time** is your fuel. Run out and it's `S322`.

## Things to try

- Turn the sliders under the road. Each is a `VALUE` with an 88 `THRU` range in the open program.
- In `RACE`, give your job `TOP-SPEED` 480 and `GRIP` 0.3, or `MAX-RC` 64 and drive through everything.
- `HAZARD-RATE` 1 fills the night with ABENDs. `JOB-PACE` 2 makes the queue fight back.
- In `LENS`, `SPEED-BLUR` 3 and `SPEED-LINES` 3.
- Click into the code: while you type, a robot drives, so you can watch your edit.
- "Copy a link to my version" puts your COBOL in the link.

Keys: arrows or WASD, Space to boost, Enter to submit, P to pause, M to mute. A gamepad works, and a phone gets buttons.

## Work on it

```sh
python3 site/build.py --out _site && python3 -m http.server -d _site   # play it
node tools/sim.mjs                                                     # the robot drives a whole night through RACE
node tools/glsl.mjs                                                    # the GLSL is valid (needs glslang-tools)
npm install --no-save playwright-core@1 && node site/check.mjs _site   # plays, edits and shares it in Chrome
```

CI also has GnuCOBOL compile every program. `vendor/cobgl` is an unchanged copy of cobgl's `src/` at the commit in
[`COMMIT`](vendor/cobgl/COMMIT). Fix it there.
