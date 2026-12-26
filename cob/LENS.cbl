       IDENTIFICATION DIVISION.
       PROGRAM-ID. LENS.
      *----------------------------------------------------------------
      * The last pass. It looks at the WORLD through a shaking,
      * tilting lens that smears with speed, flashes when you hit
      * something, and prints the job's console over the top.
      *----------------------------------------------------------------
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      * Change these while you drive.
       01 SPEED-BLUR           COMP-1 VALUE 1.
          88 SPEED-BLUR-RANGE  VALUE 0 THRU 3.
       01 SPEED-LINES          COMP-1 VALUE 1.
          88 SPEED-LINES-RANGE VALUE 0 THRU 3.
       01 SPLIT-COLOUR         COMP-1 VALUE 1.
          88 SPLIT-COLOUR-RANGE VALUE 0 THRU 4.
       01 SCANLINES            COMP-1 VALUE 0.25.
          88 SCANLINES-RANGE   VALUE 0 THRU 1.
       01 HUD-SIZE             COMP-1 VALUE 1.
          88 HUD-SIZE-RANGE    VALUE 0.5 THRU 2.
       01 PHOSPHOR-R           COMP-1 VALUE 1.
          88 PHOSPHOR-R-RANGE  VALUE 0 THRU 1.
       01 PHOSPHOR-G           COMP-1 VALUE 0.69.
          88 PHOSPHOR-G-RANGE  VALUE 0 THRU 1.
       01 PHOSPHOR-B           COMP-1 VALUE 0.1.
          88 PHOSPHOR-B-RANGE  VALUE 0 THRU 1.

       LOCAL-STORAGE SECTION.
       01 PX                   COMP-1.
       01 PY                   COMP-1.
       01 QX                   COMP-1.
       01 QY                   COMP-1.
       01 DX                   COMP-1.
       01 DY                   COMP-1.
       01 SX                   COMP-1.
       01 SY                   COMP-1.
       01 RAD                  COMP-1.
       01 PULL                 COMP-1.
       01 SPLIT                COMP-1.
       01 R                    COMP-1.
       01 G                    COMP-1.
       01 B                    COMP-1.
       01 A                    COMP-1.
       01 C                    COMP-1.
       01 D                    COMP-1.
       01 E                    COMP-1.
       01 W                    COMP-1.
       01 K                    PIC S9(4) COMP-5.
       01 ROW-NO               PIC S9(9) COMP-5.
       01 COL-NO               PIC S9(9) COMP-5.
       01 GRID                 COMP-1.
       01 TX                   COMP-1.
       01 TY                   COMP-1.
       01 CW                   COMP-1.
       01 CHH                  COMP-1.
       01 TN                   COMP-1.
       01 TR                   COMP-1.
       01 TG                   COMP-1.
       01 TB                   COMP-1.
       01 FADE                 COMP-1.
       01 POP                  COMP-1.
       01 LEFT-X               COMP-1.
       01 BAR-X                COMP-1.
       01 BAR-Y                COMP-1.
       01 BAR-W                COMP-1.
       01 BAR-H                COMP-1.
       01 BAR-FULL             COMP-1.
       01 INSIDE               PIC S9(4) COMP-5.
       01 SPOT.
          05 SPOT-X            COMP-1.
          05 SPOT-Y            COMP-1.
       01 INK                  COMP-1.
       01 SHADE                COMP-1.

       LINKAGE SECTION.
       01 FX.
          05 SCREEN-W          COMP-1.
          05 SCREEN-H          COMP-1.
          05 SPEED-FX          COMP-1.
          05 BOOST-GLOW        COMP-1.
          05 SHAKE-X           COMP-1.
          05 SHAKE-Y           COMP-1.
          05 ROLL              COMP-1.
          05 FLASH-NOW         COMP-1.
          05 FLASH-RED         COMP-1.
          05 FLASH-GREEN       COMP-1.
          05 FLASH-BLUE        COMP-1.
          05 VANISH-X          COMP-1.
          05 HORIZON-Y         COMP-1.
          05 MSG-POP           COMP-1.
          05 BIG-POP           COMP-1.
          05 SHOW-MODE         COMP-1.
          05 CPU-LEFT          COMP-1.
          05 WINDOW-LEFT       COMP-1.
          05 BOOST-LEFT        COMP-1.
          05 RC-LEFT           COMP-1.
          05 KMH-NOW           COMP-1.
          05 PIT-FX            COMP-1.
          05 SCREEN-CLOCK      COMP-1.
       01 HUD.
          05 HUD-STEP          PIC X(16).
          05 HUD-MSG           PIC X(32).
          05 HUD-SUB           PIC X(32).
          05 HUD-BIG           PIC X(16).
          05 HUD-CLOCK         PIC X(5).
          05 HUD-POS           PIC X(5).
          05 HUD-SPEED         PIC X(3).
          05 HUD-RC            PIC X(5).
          05 HUD-COND          PIC X(12).
       01 WORLD.
          05 WORLD-ROW         OCCURS 2160.
             10 WORLD-COL      OCCURS 3840.
                15 WORLD-R     COMP-1.
                15 WORLD-G     COMP-1.
                15 WORLD-B     COMP-1.
       01 PIXEL.
          05 PIXEL-X           COMP-1.
          05 PIXEL-Y           COMP-1.
       01 COLOR-OUT.
          05 OUT-R             COMP-1.
          05 OUT-G             COMP-1.
          05 OUT-B             COMP-1.
       PROCEDURE DIVISION USING FX HUD WORLD PIXEL COLOR-OUT.
       MAIN-LINE.
           PERFORM AIM-LENS
           PERFORM SMEAR
           PERFORM STREAKS
           PERFORM DARKEN-EDGES
           PERFORM FLASH
           COMPUTE GRID = SCREEN-H / 100 * HUD-SIZE
           IF SHOW-MODE = 0
               PERFORM TITLE
           ELSE
               PERFORM CONSOLE-HUD
           END-IF
           PERFORM BIG-WORDS
           MOVE R TO OUT-R
           MOVE G TO OUT-G
           MOVE B TO OUT-B
           GOBACK.

      *    Where in the WORLD this pixel looks: tilted and shaken.
       AIM-LENS.
           COMPUTE PX = PIXEL-X - SCREEN-W / 2
           COMPUTE PY = PIXEL-Y - SCREEN-H / 2
           COMPUTE C = FUNCTION COS(ROLL)
           COMPUTE D = FUNCTION SIN(ROLL)
           COMPUTE E = 1 - 0.04 * BOOST-GLOW
           COMPUTE QX = SCREEN-W / 2 + (PX * C - PY * D) * E + SHAKE-X
           COMPUTE QY = SCREEN-H / 2 + (PX * D + PY * C) * E + SHAKE-Y
           COMPUTE DX = QX - VANISH-X
           COMPUTE DY = QY - HORIZON-Y
           COMPUTE RAD = FUNCTION SQRT(DX * DX + DY * DY) / SCREEN-H.

      *    Speed smears the picture away from where the road goes.
       SMEAR.
           COMPUTE PULL = SPEED-BLUR * (0.035 * SPEED-FX + 0.07
                   * BOOST-GLOW) * FUNCTION MIN(1, RAD * 1.6)
           COMPUTE SPLIT = SPLIT-COLOUR * 0.006 * BOOST-GLOW
                   + 0.0015 * SPEED-FX
           MOVE 0 TO R G B W
           PERFORM VARYING K FROM 0 BY 1 UNTIL K > 5
               COMPUTE E = K / 6
               COMPUTE A = 1 - E * 0.7
               COMPUTE SX = QX - DX * PULL * E
               COMPUTE SY = QY - DY * PULL * E
               COMPUTE TX = SX + DX * SPLIT
               COMPUTE TY = SY + DY * SPLIT
               PERFORM LOOK-AT
               COMPUTE R = R + WORLD-R (ROW-NO, COL-NO) * A
               MOVE SX TO TX
               MOVE SY TO TY
               PERFORM LOOK-AT
               COMPUTE G = G + WORLD-G (ROW-NO, COL-NO) * A
               COMPUTE TX = SX - DX * SPLIT
               COMPUTE TY = SY - DY * SPLIT
               PERFORM LOOK-AT
               COMPUTE B = B + WORLD-B (ROW-NO, COL-NO) * A
               COMPUTE W = W + A
           END-PERFORM
           COMPUTE R = R / W
           COMPUTE G = G / W
           COMPUTE B = B / W.

       LOOK-AT.
           COMPUTE COL-NO = 1 + FUNCTION INTEGER(FUNCTION MAX(0,
                   FUNCTION MIN(SCREEN-W - 1, TX)))
           COMPUTE ROW-NO = 1 + FUNCTION INTEGER(FUNCTION MAX(0,
                   FUNCTION MIN(SCREEN-H - 1, TY))).

      *    Lines of light flying out of the vanishing point.
       STREAKS.
           COMPUTE E = SPEED-LINES * (0.25 * SPEED-FX * SPEED-FX
                   + 0.9 * BOOST-GLOW)
           IF E > 0.01 AND RAD > 0.22
               COMPUTE C = FUNCTION ATAN(DY
                       / (FUNCTION ABS(DX) + 0.001))
               IF DX < 0
                   COMPUTE C = 3.14159265 - C
               END-IF
               COMPUTE K = FUNCTION INTEGER(C * 38)
               COMPUTE D = FUNCTION FRACTION-PART(FUNCTION ABS(
                       FUNCTION SIN(K * 12.9898) * 43758.5))
               IF D > 0.72
                   COMPUTE A = FUNCTION FRACTION-PART(RAD * 1.5
                           - SCREEN-CLOCK * (2.5 + D * 3) + D * 7)
                   COMPUTE A = FUNCTION MAX(0, 1 - A * 4)
                           * FUNCTION MAX(0, 1 - FUNCTION ABS(
                           FUNCTION FRACTION-PART(C * 38) - 0.5) * 5)
                           * FUNCTION MIN(1, (RAD - 0.22) * 4) * E
                   COMPUTE R = R + A * (0.6 + 0.3 * (1 - BOOST-GLOW))
                   COMPUTE G = G + A * 0.75
                   COMPUTE B = B + A * 1.0
               END-IF
           END-IF.

       DARKEN-EDGES.
           COMPUTE PX = PIXEL-X / SCREEN-W - 0.5
           COMPUTE PY = PIXEL-Y / SCREEN-H - 0.5
           COMPUTE E = 1 - (PX * PX + PY * PY) * (0.9 + 0.5 * SPEED-FX)
           COMPUTE R = R * E + BOOST-GLOW * (1 - E) * 0.05
           COMPUTE G = G * E + BOOST-GLOW * (1 - E) * 0.12
           COMPUTE B = B * E + BOOST-GLOW * (1 - E) * 0.35
      *    The pit's green light.
           COMPUTE R = R * (1 - PIT-FX * 0.08)
           COMPUTE G = G + PIT-FX * (1 - E) * 0.25
      *    A faint raster, like a 3270 tube.
           COMPUTE E = 1 - SCANLINES * 0.12 * (0.5 + 0.5
                   * FUNCTION COS(PIXEL-Y * 2.0944))
           COMPUTE R = R * E
           COMPUTE G = G * E
           COMPUTE B = B * E.

       FLASH.
           COMPUTE R = R + (FLASH-RED - R) * FLASH-NOW * 0.6
           COMPUTE G = G + (FLASH-GREEN - G) * FLASH-NOW * 0.6
           COMPUTE B = B + (FLASH-BLUE - B) * FLASH-NOW * 0.6.

      *----------------------------------------------------------------
      * Text. TX, TY is the bottom left of the first letter, CW by CHH
      * the size of one, TN how many. SPOT-AT says whether this pixel
      * is in the box; INK-ON paints TR, TG, TB with a drop shadow.
      *----------------------------------------------------------------
       SPOT-AT.
           MOVE 0 TO INSIDE
           IF PIXEL-X >= TX - CW * 0.2
              AND PIXEL-X < TX + CW * (TN + 0.2)
              AND PIXEL-Y >= TY - CHH * 0.2 AND PIXEL-Y < TY + CHH * 1.1
               MOVE 1 TO INSIDE
           END-IF
           COMPUTE SPOT-X = (PIXEL-X - TX) / CW
           COMPUTE SPOT-Y = (PIXEL-Y - TY) / CHH.

       INK-ON.
           IF SHADE > 0
               COMPUTE R = R * (1 - 0.75 * FADE)
               COMPUTE G = G * (1 - 0.75 * FADE)
               COMPUTE B = B * (1 - 0.75 * FADE)
           END-IF
           IF INK > 0
               COMPUTE R = R + (TR - R) * FADE
               COMPUTE G = G + (TG - G) * FADE
               COMPUTE B = B + (TB - B) * FADE
           END-IF.

      *    Before shadow: SPOT moved a little left and up.
       SHIFT-SPOT.
           MOVE INK TO SHADE
           COMPUTE SPOT-X = SPOT-X + 0.14
           COMPUTE SPOT-Y = SPOT-Y + 0.14.

       PHOSPHOR.
           MOVE PHOSPHOR-R TO TR
           MOVE PHOSPHOR-G TO TG
           MOVE PHOSPHOR-B TO TB.

      *    A bar: BAR-X, BAR-Y, BAR-W by BAR-H, BAR-FULL of it lit.
       BAR.
           IF PIXEL-X >= BAR-X AND PIXEL-X < BAR-X + BAR-W
              AND PIXEL-Y >= BAR-Y AND PIXEL-Y < BAR-Y + BAR-H
               COMPUTE R = R * 0.3
               COMPUTE G = G * 0.3
               COMPUTE B = B * 0.3
               IF PIXEL-X < BAR-X + BAR-W * BAR-FULL
                  AND FUNCTION FRACTION-PART((PIXEL-X - BAR-X) / GRID)
                      < 0.8
                   MOVE TR TO R
                   MOVE TG TO G
                   MOVE TB TO B
               END-IF
           END-IF.

      *    Green when there's plenty, amber, then red.
       GAUGE-COLOUR.
           COMPUTE TR = FUNCTION MIN(1, 2 - BAR-FULL * 2)
           COMPUTE TG = FUNCTION MIN(1, BAR-FULL * 2) * 0.85
           COMPUTE TB = 0.12
           IF BAR-FULL < 0.25 AND FUNCTION FRACTION-PART(SCREEN-CLOCK
              * 3) < 0.5
               MOVE 1 TO TR TG TB
           END-IF.

      *----------------------------------------------------------------
      * The console while you drive.
      *----------------------------------------------------------------
       CONSOLE-HUD.
           MOVE 1 TO FADE
           COMPUTE LEFT-X = GRID * 3
      *    Your place in the queue.
           COMPUTE CW = GRID * 1.6
           COMPUTE CHH = GRID * 1.6
           MOVE LEFT-X TO TX
           COMPUTE TY = SCREEN-H - GRID * 4.5
           MOVE 5 TO TN
           PERFORM SPOT-AT
           IF INSIDE > 0
               PERFORM PHOSPHOR
               CALL "DRAW-TEXT" USING "QUEUE" SPOT INK
               PERFORM SHIFT-SPOT
               CALL "DRAW-TEXT" USING "QUEUE" SPOT INK
               PERFORM INK-ON
           END-IF
           COMPUTE CW = GRID * 5
           COMPUTE CHH = GRID * 5
           COMPUTE TY = SCREEN-H - GRID * 11
           PERFORM SPOT-AT
           IF INSIDE > 0
               MOVE 1 TO TR TG TB
               CALL "DRAW-TEXT" USING HUD-POS SPOT INK
               PERFORM SHIFT-SPOT
               CALL "DRAW-TEXT" USING HUD-POS SPOT INK
               PERFORM INK-ON
           END-IF
      *    The batch window: the clock, and the time left.
           COMPUTE CW = GRID * 4.2
           COMPUTE CHH = GRID * 4.2
           COMPUTE TX = SCREEN-W / 2 - CW * 2.5
           COMPUTE TY = SCREEN-H - GRID * 7.5
           PERFORM SPOT-AT
           IF INSIDE > 0
               PERFORM PHOSPHOR
               CALL "DRAW-TEXT" USING HUD-CLOCK SPOT INK
               PERFORM SHIFT-SPOT
               CALL "DRAW-TEXT" USING HUD-CLOCK SPOT INK
               PERFORM INK-ON
           END-IF
           COMPUTE BAR-W = GRID * 34
           COMPUTE BAR-X = SCREEN-W / 2 - BAR-W / 2
           COMPUTE BAR-Y = SCREEN-H - GRID * 10
           COMPUTE BAR-H = GRID * 1.2
           MOVE WINDOW-LEFT TO BAR-FULL
           PERFORM GAUGE-COLOUR
           PERFORM BAR
           COMPUTE CW = GRID * 1.3
           COMPUTE CHH = GRID * 1.3
           COMPUTE TX = BAR-X + BAR-W - CW * 12
           COMPUTE TY = BAR-Y - GRID * 2
           MOVE 12 TO TN
           PERFORM SPOT-AT
           IF INSIDE > 0
               PERFORM PHOSPHOR
               CALL "DRAW-TEXT" USING "ONLINE 06:00" SPOT INK
               PERFORM INK-ON
           END-IF
      *    The step you're in.
           COMPUTE CW = GRID * 1.9
           COMPUTE CHH = GRID * 1.9
           COMPUTE TX = SCREEN-W - GRID * 3 - CW * 16
           COMPUTE TY = SCREEN-H - GRID * 4.5
           MOVE 16 TO TN
           PERFORM SPOT-AT
           IF INSIDE > 0
               MOVE 0.55 TO TR
               MOVE 0.8 TO TG
               MOVE 1 TO TB
               CALL "DRAW-TEXT" USING HUD-STEP SPOT INK
               PERFORM SHIFT-SPOT
               CALL "DRAW-TEXT" USING HUD-STEP SPOT INK
               PERFORM INK-ON
           END-IF
      *    Speed, big, bottom right.
           COMPUTE CW = GRID * 8
           COMPUTE CHH = GRID * 9
           COMPUTE TX = SCREEN-W - GRID * 4 - CW * 3 - GRID * 6
           COMPUTE TY = GRID * 4
           MOVE 3 TO TN
           PERFORM SPOT-AT
           IF INSIDE > 0
               MOVE 1 TO TR TG TB
               IF BOOST-GLOW > 0.3
                   MOVE 0.55 TO TR
                   MOVE 0.85 TO TG
               END-IF
               CALL "DRAW-TEXT" USING HUD-SPEED SPOT INK
               PERFORM SHIFT-SPOT
               CALL "DRAW-TEXT" USING HUD-SPEED SPOT INK
               PERFORM INK-ON
           END-IF
           COMPUTE CW = GRID * 1.5
           COMPUTE CHH = GRID * 1.5
           COMPUTE TX = SCREEN-W - GRID * 4 - CW * 4
           COMPUTE TY = GRID * 4
           MOVE 4 TO TN
           PERFORM SPOT-AT
           IF INSIDE > 0
               PERFORM PHOSPHOR
               CALL "DRAW-TEXT" USING "KM/H" SPOT INK
               PERFORM INK-ON
           END-IF
           COMPUTE BAR-W = GRID * 30
           COMPUTE BAR-X = SCREEN-W - GRID * 4 - BAR-W
           COMPUTE BAR-Y = GRID * 2
           COMPUTE BAR-H = GRID * 1
           COMPUTE BAR-FULL = FUNCTION MIN(1, KMH-NOW / 400)
           PERFORM PHOSPHOR
           IF BOOST-GLOW > 0.3
               MOVE 0.4 TO TR
               MOVE 0.8 TO TG
               MOVE 1 TO TB
           END-IF
           PERFORM BAR
      *    CPU time, boost and return code, bottom left.
           MOVE 0 TO K
           PERFORM 3 TIMES
               COMPUTE BAR-X = LEFT-X + GRID * 7
               COMPUTE BAR-Y = GRID * (3 + K * 3.6)
               COMPUTE BAR-W = GRID * 24
               COMPUTE BAR-H = GRID * 1.6
               EVALUATE K
                   WHEN 0
                       MOVE RC-LEFT TO BAR-FULL
                   WHEN 1
                       MOVE BOOST-LEFT TO BAR-FULL
                   WHEN OTHER
                       MOVE CPU-LEFT TO BAR-FULL
               END-EVALUATE
               PERFORM GAUGE-COLOUR
               IF K = 1
                   MOVE 0.35 TO TR
                   MOVE 0.75 TO TG
                   MOVE 1 TO TB
               END-IF
               PERFORM BAR
               COMPUTE CW = GRID * 1.6
               COMPUTE CHH = GRID * 1.6
               MOVE LEFT-X TO TX
               MOVE BAR-Y TO TY
               MOVE 5 TO TN
               PERFORM SPOT-AT
               IF INSIDE > 0
                   PERFORM PHOSPHOR
                   EVALUATE K
                       WHEN 0
                           CALL "DRAW-TEXT" USING HUD-RC SPOT INK
                       WHEN 1
                           CALL "DRAW-TEXT" USING "BOOST" SPOT INK
                       WHEN OTHER
                           CALL "DRAW-TEXT" USING "CPU" SPOT INK
                   END-EVALUATE
                   PERFORM INK-ON
               END-IF
               ADD 1 TO K
           END-PERFORM
      *    The latest message, popping in and fading out.
           COMPUTE FADE = FUNCTION MAX(0, FUNCTION MIN(1,
                   (3.2 - MSG-POP) / 0.6))
           IF FADE > 0
               COMPUTE POP = 1 + 0.6 * FUNCTION EXP(0 - MSG-POP * 9)
               COMPUTE CW = GRID * 2.6 * POP
               COMPUTE CHH = GRID * 2.8 * POP
               COMPUTE TX = SCREEN-W / 2 - CW * 16
               COMPUTE TY = SCREEN-H * 0.68
               MOVE 32 TO TN
               PERFORM SPOT-AT
               IF INSIDE > 0
                   MOVE 1 TO TR TG TB
                   CALL "DRAW-TEXT" USING HUD-MSG SPOT INK
                   PERFORM SHIFT-SPOT
                   CALL "DRAW-TEXT" USING HUD-MSG SPOT INK
                   PERFORM INK-ON
               END-IF
               COMPUTE CW = GRID * 1.7
               COMPUTE CHH = GRID * 1.8
               COMPUTE TX = SCREEN-W / 2 - CW * 16
               COMPUTE TY = SCREEN-H * 0.68 - GRID * 3.4
               PERFORM SPOT-AT
               IF INSIDE > 0
                   PERFORM PHOSPHOR
                   CALL "DRAW-TEXT" USING HUD-SUB SPOT INK
                   PERFORM SHIFT-SPOT
                   CALL "DRAW-TEXT" USING HUD-SUB SPOT INK
                   PERFORM INK-ON
               END-IF
           END-IF.

      *----------------------------------------------------------------
      * The title, while the robot drives.
      *----------------------------------------------------------------
       TITLE.
           MOVE 1 TO FADE
           COMPUTE CW = FUNCTION MIN(GRID * 7, SCREEN-W / 20)
           COMPUTE CHH = CW * 1.15
           COMPUTE TX = SCREEN-W / 2 - CW * 6
           COMPUTE TY = SCREEN-H * 0.62 + CHH * 1.1
           MOVE 12 TO TN
           PERFORM SPOT-AT
           IF INSIDE > 0
               MOVE 1 TO TR TG TB
               CALL "DRAW-TEXT" USING "BATCH WINDOW" SPOT INK
               PERFORM SHIFT-SPOT
               CALL "DRAW-TEXT" USING "BATCH WINDOW" SPOT INK
               PERFORM INK-ON
           END-IF
           COMPUTE TX = SCREEN-W / 2 - CW * 2.5
           COMPUTE TY = SCREEN-H * 0.62
           MOVE 5 TO TN
           PERFORM SPOT-AT
           IF INSIDE > 0
               PERFORM PHOSPHOR
               CALL "DRAW-TEXT" USING "RACER" SPOT INK
               PERFORM SHIFT-SPOT
               CALL "DRAW-TEXT" USING "RACER" SPOT INK
               PERFORM INK-ON
           END-IF
           COMPUTE CW = FUNCTION MIN(GRID * 1.9, SCREEN-W / 40)
           COMPUTE CHH = CW
           COMPUTE TX = SCREEN-W / 2 - CW * 18
           COMPUTE TY = SCREEN-H * 0.62 - CHH * 2.2
           MOVE 36 TO TN
           PERFORM SPOT-AT
           IF INSIDE > 0
               MOVE 0.7 TO TR TG
               MOVE 0.85 TO TB
               CALL "DRAW-TEXT" USING
                    "RUN THE NIGHT'S JOBS BEFORE THE DAWN" SPOT INK
               PERFORM SHIFT-SPOT
               CALL "DRAW-TEXT" USING
                    "RUN THE NIGHT'S JOBS BEFORE THE DAWN" SPOT INK
               PERFORM INK-ON
           END-IF.

      *----------------------------------------------------------------
      * The big word: the countdown, ABEND, ENDED.
      *----------------------------------------------------------------
       BIG-WORDS.
           MOVE 1 TO FADE
           IF SHOW-MODE = 2
               COMPUTE FADE = FUNCTION MAX(0, FUNCTION MIN(1,
                       (1.6 - BIG-POP) / 0.4))
           END-IF
           IF SHOW-MODE = 0 AND FUNCTION FRACTION-PART(SCREEN-CLOCK
              * 1.2) > 0.65
               MOVE 0 TO FADE
           END-IF
           IF FADE > 0
               COMPUTE POP = 1 + 1.2 * FUNCTION EXP(0 - BIG-POP * 8)
               COMPUTE CW = FUNCTION MIN(GRID * 8, SCREEN-W / 17) * POP
               IF SHOW-MODE = 0
                   COMPUTE CW = FUNCTION MIN(GRID * 3, SCREEN-W / 26)
               END-IF
               COMPUTE CHH = CW * 1.1
               COMPUTE TN = 16
               COMPUTE TX = SCREEN-W / 2 - CW * 8
               COMPUTE TY = SCREEN-H * 0.42 - CHH / 2
               IF SHOW-MODE = 0
                   COMPUTE TY = SCREEN-H * 0.3
               END-IF
               PERFORM SPOT-AT
               IF INSIDE > 0
                   EVALUATE TRUE
                       WHEN SHOW-MODE = 3
                           MOVE 0.3 TO TR
                           MOVE 1 TO TG
                           MOVE 0.45 TO TB
                       WHEN SHOW-MODE = 4 OR SHOW-MODE = 2
                           MOVE 1 TO TR
                           MOVE 0.22 TO TG
                           MOVE 0.18 TO TB
                       WHEN OTHER
                           MOVE 1 TO TR TG TB
                   END-EVALUATE
                   IF SHOW-MODE = 2 AND HUD-BIG (1:1) = "$"
                       MOVE 0.3 TO TR
                       MOVE 1 TO TG
                       MOVE 0.45 TO TB
                   END-IF
                   CALL "DRAW-TEXT" USING HUD-BIG SPOT INK
                   PERFORM SHIFT-SPOT
                   CALL "DRAW-TEXT" USING HUD-BIG SPOT INK
                   PERFORM INK-ON
               END-IF
           END-IF.
