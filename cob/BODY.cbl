       IDENTIFICATION DIVISION.
       PROGRAM-ID. BODY.
      *----------------------------------------------------------------
      * Inside one sprite. U goes 0 to 1 left to right, V bottom to
      * top. KIND says what it is: a job, your job, a rack, a gantry,
      * an ABEND, a spark. Anything left out is see-through.
      *----------------------------------------------------------------
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      * Change these while you drive.
       01 PAINT-JOB-R          COMP-1 VALUE 0.92.
          88 PAINT-JOB-R-RANGE VALUE 0 THRU 1.
       01 PAINT-JOB-G          COMP-1 VALUE 0.86.
          88 PAINT-JOB-G-RANGE VALUE 0 THRU 1.
       01 PAINT-JOB-B          COMP-1 VALUE 0.74.
          88 PAINT-JOB-B-RANGE VALUE 0 THRU 1.
       01 TAIL-GLOW            COMP-1 VALUE 1.4.
          88 TAIL-GLOW-RANGE   VALUE 0 THRU 4.
       01 LED-RATE             COMP-1 VALUE 1.
          88 LED-RATE-RANGE    VALUE 0 THRU 6.

       LOCAL-STORAGE SECTION.
       01 U                    COMP-1.
       01 V                    COMP-1.
       01 X                    COMP-1.
       01 Y                    COMP-1.
       01 AA                   COMP-1.
       01 AV                   COMP-1.
       01 R                    COMP-1.
       01 G                    COMP-1.
       01 B                    COMP-1.
       01 A                    COMP-1.
       01 C                    COMP-1.
       01 D                    COMP-1.
       01 E                    COMP-1.
       01 HW                   COMP-1.
       01 H1                   COMP-1.
       01 H2                   COMP-1.
       01 LIT                  COMP-1.
       01 KIND-NO              PIC S9(4) COMP-5.
       01 TAG-AT               PIC S9(9) COMP-5.
       01 SLOT                 PIC S9(9) COMP-5.
       01 FR                   COMP-1.
       01 FG                   COMP-1.
       01 FB                   COMP-1.
       01 SPOT.
          05 SPOT-X            COMP-1.
          05 SPOT-Y            COMP-1.
       01 INK                  COMP-1.
       01 HEX                  PIC X(16) VALUE "0123456789ABCDEF".

       LINKAGE SECTION.
       01 LOOK.
          05 SCREEN-CLOCK      COMP-1.
          05 DAWN              COMP-1.
       01 PAINT.
          05 PAINT-U           COMP-1.
          05 PAINT-V           COMP-1.
          05 PAINT-KIND        COMP-1.
          05 PAINT-SEED        COMP-1.
          05 PAINT-FOG         COMP-1.
          05 PAINT-CLIP        COMP-1.
          05 PAINT-W           COMP-1.
          05 PAINT-H           COMP-1.
       01 TAGS.
          05 LABELS            PIC X(320).
          05 SIGNS             PIC X(384).
       01 PIXEL.
          05 PIXEL-X           COMP-1.
          05 PIXEL-Y           COMP-1.
       01 COLOR-OUT.
          05 OUT-R             COMP-1.
          05 OUT-G             COMP-1.
          05 OUT-B             COMP-1.
          05 OUT-A             COMP-1.
       PROCEDURE DIVISION USING LOOK PAINT TAGS PIXEL COLOR-OUT.
       MAIN-LINE.
           MOVE PAINT-U TO U
           MOVE PAINT-V TO V
           COMPUTE AA = 1.5 / FUNCTION MAX(1, PAINT-W)
           COMPUTE AV = 1.5 / FUNCTION MAX(1, PAINT-H)
           MOVE 0 TO R G B A
           COMPUTE KIND-NO = FUNCTION INTEGER(PAINT-KIND + 0.5)
           EVALUATE TRUE
               WHEN KIND-NO = 1
                   PERFORM JOB-CAR
               WHEN KIND-NO = 2
                   PERFORM YOUR-CAR
               WHEN KIND-NO = 3
                   PERFORM RACK
               WHEN KIND-NO = 4
                   PERFORM TAPE-DRIVE
               WHEN KIND-NO = 5
                   PERFORM LAMP-POST
               WHEN KIND-NO > 5 AND KIND-NO < 10
                   PERFORM GANTRY
               WHEN KIND-NO = 10
                   PERFORM DATA-EXCEPTION
               WHEN KIND-NO = 11
                   PERFORM PROTECTION-WALL
               WHEN KIND-NO = 12
                   PERFORM OUT-OF-SPACE
               WHEN KIND-NO = 15 OR KIND-NO = 16
                   PERFORM WRECKAGE
               WHEN KIND-NO = 17
                   PERFORM COOLER
               WHEN KIND-NO = 18
                   PERFORM OPERATOR-DESK
               WHEN KIND-NO = 19
                   PERFORM PIT-LIGHT
               WHEN KIND-NO > 20
                   PERFORM PARTICLE
           END-EVALUATE
      *    Hidden behind a nearer rise of the road.
           IF PIXEL-Y < PAINT-CLIP
               MOVE 0 TO A
           END-IF
           IF KIND-NO < 20 AND KIND-NO NOT = 2
               PERFORM ADD-FOG
           END-IF
           MOVE R TO OUT-R
           MOVE G TO OUT-G
           MOVE B TO OUT-B
           MOVE A TO OUT-A
           GOBACK.

       ADD-FOG.
           COMPUTE C = DAWN * DAWN
           COMPUTE FR = 0.07 + 0.55 * C
           COMPUTE FG = 0.09 + 0.20 * C
           COMPUTE FB = 0.20 + 0.10 * C
           COMPUTE R = R + (FR - R) * PAINT-FOG
           COMPUTE G = G + (FG - G) * PAINT-FOG
           COMPUTE B = B + (FB - B) * PAINT-FOG.

      *    A box from X1 to X2, Y1 to Y2, softened by a pixel: in E.
       BOX.
           COMPUTE C = FUNCTION MIN(U - X, HW - U) / AA
           COMPUTE D = FUNCTION MIN(V - Y, H1 - V) / AV
           COMPUTE E = FUNCTION MAX(0, FUNCTION MIN(1, C))
                   * FUNCTION MAX(0, FUNCTION MIN(1, D)).

       MIX.
           COMPUTE R = R + (FR - R) * E
           COMPUTE G = G + (FG - G) * E
           COMPUTE B = B + (FB - B) * E
           COMPUTE A = A + (1 - A) * E.

      *----------------------------------------------------------------
      * A job from behind: a low wedge, its name on the plate.
      *----------------------------------------------------------------
       JOB-CAR.
           COMPUTE SLOT = FUNCTION INTEGER(PAINT-SEED)
           COMPUTE H2 = SLOT * 2.399
           COMPUTE C = 0.5 + 0.5 * FUNCTION COS(H2)
           COMPUTE D = 0.5 + 0.5 * FUNCTION COS(H2 - 2.1)
           COMPUTE E = 0.5 + 0.5 * FUNCTION COS(H2 + 2.1)
           COMPUTE FR = 0.08 + 0.42 * C
           COMPUTE FG = 0.08 + 0.42 * D
           COMPUTE FB = 0.10 + 0.42 * E
           PERFORM CAR-SHAPE
           COMPUTE LIT = TAIL-GLOW * (0.6 + 2.8
                   * FUNCTION FRACTION-PART(PAINT-SEED))
           PERFORM TAIL-LIGHTS
           COMPUTE TAG-AT = SLOT * 8 + 1
           PERFORM PLATE.

      *    Your job: punched-card buff with a carbon stripe.
       YOUR-CAR.
           COMPUTE U = U - PAINT-SEED * 0.035 * V
           MOVE PAINT-JOB-R TO FR
           MOVE PAINT-JOB-G TO FG
           MOVE PAINT-JOB-B TO FB
           PERFORM CAR-SHAPE
           IF A > 0
               IF FUNCTION ABS(U - 0.5) < 0.06 AND V > 0.3
                   COMPUTE R = R * 0.35
                   COMPUTE G = G * 0.35
                   COMPUTE B = B * 0.4
               END-IF
      *        The holes of a punched card along the flank.
               COMPUTE C = FUNCTION FRACTION-PART(U * 24)
               IF V > 0.5 AND V < 0.56 AND C > 0.35 AND C < 0.65
                  AND FUNCTION ABS(U - 0.5) > 0.1
                  AND FUNCTION ABS(U - 0.5) < 0.40
                   COMPUTE R = R * 0.3
                   COMPUTE G = G * 0.3
                   COMPUTE B = B * 0.3
               END-IF
           END-IF
           MOVE TAIL-GLOW TO LIT
           IF PAINT-FOG >= 2
               COMPUTE LIT = TAIL-GLOW * 2.6
           END-IF
           PERFORM TAIL-LIGHTS
      *    Exhausts, and the flame when you boost.
           IF FUNCTION MOD(PAINT-FOG, 2) >= 1
               PERFORM VARYING SLOT FROM 0 BY 1 UNTIL SLOT > 1
                   COMPUTE X = 0.36 + SLOT * 0.28
                   COMPUTE C = ((U - X) / 0.07) ** 2
                           + ((V - 0.14) / 0.16) ** 2
                   COMPUTE E = FUNCTION EXP(0 - C * 1.6)
                           * (0.8 + 0.2 * FUNCTION SIN(SCREEN-CLOCK
                           * 90 + SLOT * 2))
                   COMPUTE R = R + E * 0.5
                   COMPUTE G = G + E * 0.8
                   COMPUTE B = B + E * 1.6
                   COMPUTE A = FUNCTION MAX(A, FUNCTION MIN(1, E))
               END-PERFORM
           END-IF
           MOVE 0 TO TAG-AT
           PERFORM PLATE.

       CAR-SHAPE.
      *    Shadow on the road.
           COMPUTE C = ((U - 0.5) / 0.55) ** 2 + (V / 0.09) ** 2
           IF C < 1
               COMPUTE A = 0.65 * (1 - C)
           END-IF
      *    Tyres.
           MOVE 0.04 TO X
           MOVE 0.2 TO HW
           MOVE 0.02 TO Y
           MOVE 0.26 TO H1
           PERFORM BOX
           IF E > 0
               COMPUTE C = FUNCTION FRACTION-PART(V * 8) * 0.02
               MOVE 0.02 TO FR FG FB
               PERFORM PUSH-COLOUR
           END-IF
           MOVE 0.8 TO X
           MOVE 0.96 TO HW
           PERFORM BOX
           IF E > 0
               PERFORM PUSH-COLOUR
           END-IF
      *    The body: wide at the bottom, the cabin narrower on top.
           COMPUTE X = 0.02
           COMPUTE HW = 0.98
           MOVE 0.12 TO Y
           MOVE 0.55 TO H1
           IF V > 0.45
               COMPUTE X = 0.02 + (V - 0.45) * 0.9
               COMPUTE HW = 0.98 - (V - 0.45) * 0.9
           END-IF
           PERFORM BOX
           IF E > 0
               PERFORM POP-COLOUR
               COMPUTE C = 0.55 + 0.6 * V + 0.25 * FUNCTION EXP(0 -
                       ((V - 0.5) / 0.04) ** 2)
               COMPUTE FR = FR * C
               COMPUTE FG = FG * C
               COMPUTE FB = FB * C
               PERFORM MIX
           END-IF
      *    The cabin and its rear window.
           COMPUTE X = 0.2 + (V - 0.55) * 0.5
           COMPUTE HW = 0.8 - (V - 0.55) * 0.5
           MOVE 0.55 TO Y
           MOVE 0.9 TO H1
           PERFORM BOX
           IF E > 0
               PERFORM POP-COLOUR
               COMPUTE FR = FR * 0.7
               COMPUTE FG = FG * 0.7
               COMPUTE FB = FB * 0.7
               PERFORM MIX
               COMPUTE X = 0.26 + (V - 0.6) * 0.5
               COMPUTE HW = 0.74 - (V - 0.6) * 0.5
               MOVE 0.6 TO Y
               MOVE 0.85 TO H1
               PERFORM BOX
               IF E > 0
                   COMPUTE C = 0.05 + 0.12 * FUNCTION MAX(0,
                           1 - FUNCTION ABS(U - V + 0.1) * 6)
                   MOVE C TO FR FG
                   COMPUTE FB = C + 0.05
                   PERFORM MIX
               END-IF
           END-IF.

      *    Keep the body colour while a part is painted.
       PUSH-COLOUR.
           PERFORM MIX.
       POP-COLOUR.
           IF KIND-NO = 2
               MOVE PAINT-JOB-R TO FR
               MOVE PAINT-JOB-G TO FG
               MOVE PAINT-JOB-B TO FB
           ELSE
               COMPUTE H2 = SLOT * 2.399
               COMPUTE FR = 0.08 + 0.42 * (0.5 + 0.5 * FUNCTION COS(H2))
               COMPUTE FG = 0.08 + 0.42 * (0.5 + 0.5 * FUNCTION COS(H2
                       - 2.1))
               COMPUTE FB = 0.10 + 0.42 * (0.5 + 0.5 * FUNCTION COS(H2
                       + 2.1))
           END-IF.

       TAIL-LIGHTS.
           IF V > 0.36 AND V < 0.47 AND U > 0.06 AND U < 0.94
               COMPUTE C = FUNCTION ABS(U - 0.5)
               COMPUTE E = 1
               IF C < 0.12
                   COMPUTE E = 0.25
               END-IF
               COMPUTE R = 0.25 + LIT * 0.9 * E
               COMPUTE G = 0.02 + LIT * 0.1 * E
               COMPUTE B = 0.04 + LIT * 0.12 * E
               MOVE 1 TO A
           END-IF
      *    Their glow on the air behind.
           COMPUTE C = ((V - 0.42) / 0.2) ** 2
           COMPUTE D = FUNCTION EXP(0 - C) * FUNCTION MAX(0, 1
                   - FUNCTION ABS(U - 0.5) * 1.8) * LIT * 0.25
           IF A < 0.5
               COMPUTE R = R + D
               COMPUTE A = FUNCTION MAX(A, D * 0.8)
           END-IF.

       PLATE.
           IF U > 0.33 AND U < 0.67 AND V > 0.16 AND V < 0.31
               COMPUTE R = 0.85
               COMPUTE G = 0.85
               COMPUTE B = 0.8
               MOVE 1 TO A
               IF PAINT-W > 60
                   COMPUTE SPOT-X = (U - 0.345) / 0.31 * 8
                   COMPUTE SPOT-Y = (V - 0.18) / 0.11
                   IF TAG-AT > 0
                       CALL "DRAW-TEXT" USING LABELS (TAG-AT:8) SPOT INK
                   ELSE
                       CALL "DRAW-TEXT" USING " PAYROLL" SPOT INK
                   END-IF
                   IF INK > 0
                       COMPUTE R = 0.05
                       COMPUTE G = 0.07
                       COMPUTE B = 0.2
                   END-IF
               END-IF
           END-IF.

      *----------------------------------------------------------------
      * The machine room.
      *----------------------------------------------------------------
       RACK.
           MOVE 0.02 TO X
           MOVE 0.98 TO HW
           MOVE 0 TO Y
           MOVE 1 TO H1
           PERFORM BOX
           IF E > 0
               MOVE 0.025 TO FR
               MOVE 0.028 TO FG
               MOVE 0.035 TO FB
               PERFORM MIX
      *        Rows of servers, each with a light or two.
               COMPUTE SLOT = FUNCTION INTEGER(V * 24)
               COMPUTE C = FUNCTION FRACTION-PART(V * 24)
               IF U > 0.1 AND U < 0.9 AND V > 0.05 AND V < 0.95
                   IF C < 0.12
                       COMPUTE R = 0.012
                       COMPUTE G = 0.012
                       COMPUTE B = 0.016
                   ELSE
                       COMPUTE R = 0.06
                       COMPUTE G = 0.065
                       COMPUTE B = 0.08
                       COMPUTE H1 = FUNCTION FRACTION-PART(FUNCTION ABS(
                               FUNCTION SIN(SLOT * 17.3 + PAINT-SEED
                               * 91.1) * 43758.5))
                       COMPUTE D = FUNCTION ABS(U - 0.2 - H1 * 0.5)
                       COMPUTE E = 0.5 + 0.5 * FUNCTION SIN(SCREEN-CLOCK
                               * LED-RATE * (2 + H1 * 14) + H1 * 60)
                       IF D < 0.04 AND C > 0.35 AND C < 0.75
                           IF H1 > 0.8
                               COMPUTE R = 1.0 * E + 0.1
                               COMPUTE G = 0.5 * E + 0.05
                           ELSE
                               COMPUTE G = 0.9 * E + 0.1
                               COMPUTE B = 0.35 * E + 0.05
                           END-IF
                       END-IF
                   END-IF
               END-IF
      *        A strip of blue on top.
               IF V > 0.965
                   COMPUTE R = 0.1
                   COMPUTE G = 0.35
                   COMPUTE B = 1.0
               END-IF
           END-IF.

       TAPE-DRIVE.
           MOVE 0.02 TO X
           MOVE 0.98 TO HW
           MOVE 0 TO Y
           MOVE 1 TO H1
           PERFORM BOX
           IF E > 0
               COMPUTE FR = 0.55
               COMPUTE FG = 0.56
               COMPUTE FB = 0.52
               PERFORM MIX
      *        A window with two reels turning.
               IF U > 0.1 AND U < 0.9 AND V > 0.42 AND V < 0.92
                   COMPUTE R = 0.04
                   COMPUTE G = 0.05
                   COMPUTE B = 0.07
                   PERFORM VARYING SLOT FROM 0 BY 1 UNTIL SLOT > 1
                       COMPUTE X = U - 0.3 - SLOT * 0.4
                       COMPUTE Y = (V - 0.67) * PAINT-H / PAINT-W
                       COMPUTE D = FUNCTION SQRT(X * X + Y * Y)
                       IF D < 0.17
                           COMPUTE C = FUNCTION ATAN(Y / (X + 0.0001))
                           COMPUTE E = FUNCTION COS(C * 6 + SCREEN-CLOCK
                                   * (6 - SLOT * 2))
                           COMPUTE R = 0.15 + 0.05 * E
                           COMPUTE G = 0.13 + 0.05 * E
                           COMPUTE B = 0.12
                           IF D < 0.05
                               COMPUTE R = 0.7
                               COMPUTE G = 0.7
                               COMPUTE B = 0.7
                           END-IF
                       END-IF
                   END-PERFORM
               END-IF
      *        Buttons.
               IF V > 0.25 AND V < 0.32 AND
                  FUNCTION FRACTION-PART(U * 6) > 0.5
                   COMPUTE C = FUNCTION INTEGER(U * 6)
                   IF C = 2
                       COMPUTE G = 0.9
                       MOVE 0.1 TO R B
                   ELSE
                       COMPUTE R = 0.3
                       COMPUTE G = 0.3
                       COMPUTE B = 0.32
                   END-IF
               END-IF
           END-IF.

       COOLER.
           MOVE 0.02 TO X
           MOVE 0.98 TO HW
           MOVE 0 TO Y
           MOVE 1 TO H1
           PERFORM BOX
           IF E > 0
               COMPUTE FR = 0.62
               COMPUTE FG = 0.66
               COMPUTE FB = 0.7
               PERFORM MIX
      *        The fan.
               COMPUTE X = U - 0.5
               COMPUTE Y = (V - 0.52) * PAINT-H / PAINT-W
               COMPUTE D = FUNCTION SQRT(X * X + Y * Y)
               IF D < 0.3
                   COMPUTE C = FUNCTION ATAN(Y / (X + 0.0001))
                   COMPUTE E = FUNCTION COS(C * 5 + SCREEN-CLOCK * 14)
                   COMPUTE R = 0.06 + 0.04 * E
                   COMPUTE G = 0.07 + 0.05 * E
                   COMPUTE B = 0.09 + 0.06 * E
                   IF FUNCTION FRACTION-PART(D * 40) < 0.25
                       COMPUTE R = 0.3
                       COMPUTE G = 0.32
                       COMPUTE B = 0.35
                   END-IF
               END-IF
               IF V < 0.12
                   COMPUTE R = 0.2
                   COMPUTE G = 0.6
                   COMPUTE B = 1.0
               END-IF
           END-IF.

       OPERATOR-DESK.
           MOVE 0.05 TO X
           MOVE 0.95 TO HW
           MOVE 0 TO Y
           MOVE 1 TO H1
           PERFORM BOX
           IF E > 0
               COMPUTE FR = 0.2
               COMPUTE FG = 0.21
               COMPUTE FB = 0.24
               PERFORM MIX
      *        A green screen full of messages.
               IF U > 0.14 AND U < 0.86 AND V > 0.45 AND V < 0.9
                   COMPUTE SLOT = FUNCTION INTEGER(V * 30)
                   COMPUTE H1 = FUNCTION FRACTION-PART(FUNCTION ABS(
                           FUNCTION SIN(SLOT * 9.1 + FUNCTION INTEGER(
                           U * 30) * 3.3 + FUNCTION INTEGER(SCREEN-CLOCK
                           * 3) * 1.7) * 43758.5))
                   COMPUTE R = 0.02
                   COMPUTE G = 0.08
                   COMPUTE B = 0.04
                   IF H1 > 0.45 AND FUNCTION FRACTION-PART(V * 30) > 0.3
                       COMPUTE G = 0.85
                       COMPUTE R = 0.2
                       COMPUTE B = 0.3
                   END-IF
               END-IF
           END-IF.

       LAMP-POST.
           IF FUNCTION ABS(U - 0.5) < 0.12 AND V < 0.95
               COMPUTE R = 0.18
               COMPUTE G = 0.18
               COMPUTE B = 0.2
               MOVE 1 TO A
           END-IF
      *    The lamp, and its halo.
           COMPUTE X = (U - 0.5) * PAINT-W
           COMPUTE Y = (V - 0.96) * PAINT-H
           COMPUTE D = FUNCTION SQRT(X * X + Y * Y) / PAINT-W
           COMPUTE E = FUNCTION EXP(0 - D * D * 1.2)
           COMPUTE R = R + E * 1.4
           COMPUTE G = G + E * 1.15
           COMPUTE B = B + E * 0.8
           COMPUTE A = FUNCTION MAX(A, FUNCTION MIN(1, E * 1.2)).

       PIT-LIGHT.
           IF FUNCTION ABS(U - 0.5) < 0.18 AND V < 0.8
               COMPUTE R = 0.22
               COMPUTE G = 0.2
               COMPUTE B = 0.2
               MOVE 1 TO A
           END-IF
           COMPUTE X = (U - 0.5) * PAINT-W
           COMPUTE Y = (V - 0.82) * PAINT-H
           COMPUTE D = FUNCTION SQRT(X * X + Y * Y) / PAINT-W
           COMPUTE E = FUNCTION EXP(0 - D * D * 2) * (0.6 + 0.4
                   * FUNCTION SIN(SCREEN-CLOCK * 6))
           COMPUTE R = R + E * 1.3
           COMPUTE G = G + E * 0.75
           COMPUTE A = FUNCTION MAX(A, FUNCTION MIN(1, E)).

      *----------------------------------------------------------------
      * A gantry over the road, the step's name on the board. A pit's
      * board is green if COND lets you in, red if it bypasses you.
      *----------------------------------------------------------------
       GANTRY.
           COMPUTE C = 0.012 + AA
           IF U < C * 2 OR U > 1 - C * 2
               COMPUTE R = 0.16
               COMPUTE G = 0.17
               COMPUTE B = 0.2
               MOVE 1 TO A
           END-IF
           IF V > 0.6 AND V < 0.98 AND U > 0.12 AND U < 0.88
               MOVE 1 TO A
               EVALUATE KIND-NO
                   WHEN 7
                       MOVE 0.1 TO FR
                       MOVE 1 TO FG
                       MOVE 0.35 TO FB
                   WHEN 8
                       MOVE 1 TO FR
                       MOVE 0.12 TO FG
                       MOVE 0.1 TO FB
                   WHEN 9
                       COMPUTE E = 0.6 + 0.4 * FUNCTION SIN(SCREEN-CLOCK
                               * 8)
                       COMPUTE FR = E
                       COMPUTE FG = 0.7 * E
                       MOVE 0.05 TO FB
                   WHEN OTHER
                       MOVE 0.25 TO FR
                       MOVE 0.55 TO FG
                       MOVE 1 TO FB
               END-EVALUATE
               COMPUTE R = 0.015
               COMPUTE G = 0.018
               COMPUTE B = 0.03
               IF V < 0.63 OR V > 0.95 OR U < 0.135 OR U > 0.865
                   MOVE FR TO R
                   MOVE FG TO G
                   MOVE FB TO B
               ELSE
                   COMPUTE SPOT-X = (U - 0.16) / 0.68 * 16
                   COMPUTE SPOT-Y = (V - 0.68) / 0.22
                   COMPUTE TAG-AT = FUNCTION INTEGER(PAINT-SEED) * 16
                           + 1
                   CALL "DRAW-TEXT" USING SIGNS (TAG-AT:16) SPOT INK
                   IF INK > 0
                       COMPUTE R = FR * 1.2
                       COMPUTE G = FG * 1.2
                       COMPUTE B = FB * 1.2
                   END-IF
               END-IF
           END-IF.

      *----------------------------------------------------------------
      * The ABENDs.
      *----------------------------------------------------------------
      *    S0C7: a pool of bytes that aren't packed decimal.
       DATA-EXCEPTION.
           COMPUTE X = (U - 0.5) / 0.5
           COMPUTE Y = V / 0.9
           COMPUTE D = X * X + Y * Y * 1.0
           IF D < 1 AND V < 0.9
               COMPUTE A = 0.92
               COMPUTE R = 0.02
               COMPUTE G = 0.12
               COMPUTE B = 0.05
               COMPUTE SPOT-X = U * 10
               COMPUTE SPOT-Y = FUNCTION FRACTION-PART(V * 3
                       + SCREEN-CLOCK * 0.8)
               COMPUTE SLOT = FUNCTION MOD(FUNCTION INTEGER(SPOT-X * 7
                       + FUNCTION INTEGER(V * 3 + SCREEN-CLOCK * 0.8)
                       * 13 + PAINT-SEED * 3), 16)
               COMPUTE SPOT-X = SLOT + FUNCTION FRACTION-PART(SPOT-X)
               CALL "DRAW-TEXT" USING HEX SPOT INK
               IF INK > 0
                   COMPUTE G = 0.6 + 0.4 * FUNCTION SIN(SCREEN-CLOCK
                           * 9 + U * 20)
                   COMPUTE R = 0.15
                   COMPUTE B = 0.3
               END-IF
               IF D > 0.75
                   COMPUTE G = G + (D - 0.75) * 3
                   COMPUTE R = R + (D - 0.75) * 1
               END-IF
           END-IF.

      *    S0C4: storage you may not touch, behind a striped wall.
       PROTECTION-WALL.
           MOVE 0.02 TO X
           MOVE 0.98 TO HW
           MOVE 0.02 TO Y
           MOVE 0.9 TO H1
           PERFORM BOX
           IF E > 0
               COMPUTE C = FUNCTION FRACTION-PART((U * PAINT-W + V
                       * PAINT-H) / PAINT-W * 5)
               IF C < 0.5
                   MOVE 0.85 TO FR
                   MOVE 0.08 TO FG
                   MOVE 0.08 TO FB
               ELSE
                   MOVE 0.9 TO FR
                   MOVE 0.88 TO FG
                   MOVE 0.85 TO FB
               END-IF
               PERFORM MIX
               IF V > 0.3 AND V < 0.66 AND U > 0.25 AND U < 0.75
                   COMPUTE R = 0.05
                   COMPUTE G = 0.02
                   COMPUTE B = 0.02
                   COMPUTE SPOT-X = (U - 0.27) / 0.46 * 4
                   COMPUTE SPOT-Y = (V - 0.34) / 0.28
                   CALL "DRAW-TEXT" USING "S0C4" SPOT INK
                   IF INK > 0
                       COMPUTE R = 1
                       COMPUTE G = 0.25
                       COMPUTE B = 0.2
                   END-IF
               END-IF
           END-IF
      *    A warning glow along its top.
           COMPUTE E = FUNCTION EXP(0 - ((V - 0.92) / 0.04) ** 2)
                   * (0.6 + 0.4 * FUNCTION SIN(SCREEN-CLOCK * 10))
           IF U > 0.02 AND U < 0.98
               COMPUTE R = R + E
               COMPUTE G = G + E * 0.2
               COMPUTE A = FUNCTION MAX(A, FUNCTION MIN(1, E))
           END-IF.

      *    B37: out of space. A drum of disk, the lane closed.
       OUT-OF-SPACE.
           COMPUTE X = 0.5 - (1 - V) * 0.42
           COMPUTE HW = 0.5 + (1 - V) * 0.42
           MOVE 0 TO Y
           MOVE 0.95 TO H1
           PERFORM BOX
           IF E > 0
               MOVE 1 TO FR
               MOVE 0.45 TO FG
               MOVE 0.02 TO FB
               IF FUNCTION FRACTION-PART(V * 3.2) > 0.72
                   MOVE 0.95 TO FR FG FB
               END-IF
               PERFORM MIX
           END-IF.

       WRECKAGE.
           COMPUTE SLOT = FUNCTION INTEGER(U * 7)
           COMPUTE H1 = FUNCTION FRACTION-PART(FUNCTION ABS(
                   FUNCTION SIN(SLOT * 12.9 + PAINT-SEED) * 43758.5))
           IF V < 0.2 + H1 * 0.6 AND FUNCTION FRACTION-PART(U * 7) < 0.8
               MOVE 1 TO A
               IF KIND-NO = 16
                   COMPUTE R = 0.6
                   COMPUTE G = 0.28
                   COMPUTE B = 0.02
               ELSE
                   IF H1 > 0.5
                       COMPUTE R = 0.7
                       COMPUTE G = 0.07
                       COMPUTE B = 0.06
                   ELSE
                       COMPUTE R = 0.7
                       COMPUTE G = 0.7
                       COMPUTE B = 0.66
                   END-IF
               END-IF
           END-IF.

      *----------------------------------------------------------------
      * Particles. FOG holds how much life each has left.
      *----------------------------------------------------------------
       PARTICLE.
           COMPUTE X = U - 0.5
           COMPUTE Y = V - 0.5
           COMPUTE D = FUNCTION SQRT(X * X + Y * Y) * 2
           COMPUTE LIT = FUNCTION MIN(1, PAINT-FOG * 2)
           EVALUATE KIND-NO
               WHEN 21
                   COMPUTE E = FUNCTION MAX(0, 1 - D) ** 2 * LIT
                   COMPUTE R = 1.6
                   COMPUTE G = 0.9 * (1 - D * 0.5)
                   COMPUTE B = 0.3 * (1 - D)
                   MOVE E TO A
               WHEN 22
                   COMPUTE SPOT-X = U
                           + FUNCTION INTEGER(PAINT-SEED * 16)
                   MOVE V TO SPOT-Y
                   CALL "DRAW-TEXT" USING HEX SPOT INK
                   COMPUTE R = 0.3
                   COMPUTE G = 1.2
                   COMPUTE B = 0.45
                   COMPUTE A = INK * LIT
               WHEN 23
                   COMPUTE E = FUNCTION MAX(0, 1 - D) * LIT * 0.35
                   COMPUTE R = 0.4
                   COMPUTE G = 0.42
                   COMPUTE B = 0.48
                   MOVE E TO A
               WHEN 24
                   COMPUTE E = FUNCTION MAX(0, 1 - D * 1.3) * LIT
                   COMPUTE R = 1
                   COMPUTE G = 0.5
                   COMPUTE B = 0.05
                   MOVE E TO A
               WHEN OTHER
                   COMPUTE E = FUNCTION MAX(0, 1 - D) ** 1.5 * LIT
                   COMPUTE R = 0.5 + 0.6 * LIT
                   COMPUTE G = 0.7 + 0.4 * LIT
                   COMPUTE B = 1.6
                   COMPUTE A = E * 0.8
           END-EVALUATE.
