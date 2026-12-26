       IDENTIFICATION DIVISION.
       PROGRAM-ID. ROAD.
      *----------------------------------------------------------------
      * The world behind the sprites, one pixel at a time: the sky
      * over the machine room, the raised floor, the road, and the
      * tunnels. RACE says, for each row of the screen, where the
      * road is and how far away (ROWS); this paints it.
      *----------------------------------------------------------------
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      * Change these while you drive.
       01 FOG-DEPTH            COMP-1 VALUE 0.55.
          88 FOG-DEPTH-RANGE   VALUE 0.05 THRU 2.
       01 LAMP-GLOW            COMP-1 VALUE 0.65.
          88 LAMP-GLOW-RANGE   VALUE 0 THRU 2.
       01 RUMBLE-LEN           COMP-1 VALUE 3.
          88 RUMBLE-LEN-RANGE  VALUE 1 THRU 12.
       01 TILE-SIZE            COMP-1 VALUE 600.
          88 TILE-SIZE-RANGE   VALUE 150 THRU 2400.
       01 STAR-COUNT           COMP-1 VALUE 0.45.
          88 STAR-COUNT-RANGE  VALUE 0 THRU 1.
       01 NEON                 COMP-1 VALUE 1.
          88 NEON-RANGE        VALUE 0 THRU 3.

       78 SEG-LEN              VALUE 200.
       78 ROAD-W               VALUE 2000.
       78 CAM-H                VALUE 1000.
       78 TUNNEL-W             VALUE 1.45.
       78 TUNNEL-H             VALUE 2300.
       78 VIEW-Z               VALUE 48000.

       LOCAL-STORAGE SECTION.
       01 ROW-NO               PIC S9(9) COMP-5.
       01 TOP-NO               PIC S9(9) COMP-5.
       01 R                    COMP-1.
       01 G                    COMP-1.
       01 B                    COMP-1.
       01 U                    COMP-1.
       01 AU                   COMP-1.
       01 WX                   COMP-1.
       01 WZ                   COMP-1.
       01 DIST                 COMP-1.
       01 FOG                  COMP-1.
       01 FR                   COMP-1.
       01 FG                   COMP-1.
       01 FB                   COMP-1.
       01 A                    COMP-1.
       01 C                    COMP-1.
       01 D                    COMP-1.
       01 E                    COMP-1.
       01 H1                   COMP-1.
       01 H2                   COMP-1.
       01 AA                   COMP-1.
       01 LAMP                 COMP-1.
       01 PIT-EDGE             COMP-1.
       01 HUE-R                COMP-1.
       01 HUE-G                COMP-1.
       01 HUE-B                COMP-1.
       01 RISE                   COMP-1.
       01 MIRROR               COMP-1.
       01 SURFACE              PIC S9(4) COMP-5.
       01 CAM-Z                COMP-1.
       01 COL-X                COMP-1.
       01 TOWER                COMP-1.
       01 TALL                 COMP-1.
       01 LED                  COMP-1.

       LINKAGE SECTION.
       01 LOOK.
          05 SCREEN-W          COMP-1.
          05 SCREEN-H          COMP-1.
          05 HORIZON-Y         COMP-1.
          05 SKY-X             COMP-1.
          05 DAWN              COMP-1.
          05 IN-TUNNEL         COMP-1.
          05 ENTRY-ROW         COMP-1.
          05 EXIT-ROW          COMP-1.
          05 SCREEN-CLOCK      COMP-1.
          05 SPEED-FX          COMP-1.
       01 ROWS.
          05 ROW-AT            OCCURS 1200.
             10 ROW-X          COMP-1.
             10 ROW-W          COMP-1.
             10 ROW-Z          COMP-1.
             10 ROW-S          COMP-1.
       01 ROW-LOOKS.
          05 LOOK-AT           OCCURS 1200.
             10 ROW-PIT        COMP-1.
             10 ROW-TUNNEL     COMP-1.
             10 ROW-STEP       COMP-1.
             10 ROW-CURVE      COMP-1.
       01 PIXEL.
          05 PIXEL-X           COMP-1.
          05 PIXEL-Y           COMP-1.
       01 COLOR-OUT.
          05 OUT-R             COMP-1.
          05 OUT-G             COMP-1.
          05 OUT-B             COMP-1.
       PROCEDURE DIVISION USING LOOK ROWS ROW-LOOKS PIXEL COLOR-OUT.
       MAIN-LINE.
           PERFORM FOG-COLOUR
           COMPUTE ROW-NO = FUNCTION INTEGER(PIXEL-Y) + 1
           MOVE 0 TO SURFACE
           IF ROW-W (ROW-NO) > 0
               MOVE 1 TO SURFACE
               IF ROW-TUNNEL (ROW-NO) > 0.5
                  AND FUNCTION ABS((PIXEL-X - ROW-X (ROW-NO))
                      / ROW-W (ROW-NO)) > TUNNEL-W
                   MOVE 3 TO SURFACE
               END-IF
           END-IF
      *    Above the road, a tunnel's ceiling mirrors its floor.
           IF SURFACE = 0 AND PIXEL-Y > HORIZON-Y
               COMPUTE RISE = PIXEL-Y - HORIZON-Y
               COMPUTE MIRROR = HORIZON-Y - RISE * CAM-H
                       / (TUNNEL-H - CAM-H)
               IF MIRROR >= 0
                   COMPUTE TOP-NO = FUNCTION INTEGER(MIRROR) + 1
                   IF ROW-W (TOP-NO) > 0 AND ROW-TUNNEL (TOP-NO) > 0.5
                       MOVE TOP-NO TO ROW-NO
                       IF FUNCTION ABS((PIXEL-X - ROW-X (ROW-NO))
                          / ROW-W (ROW-NO)) > TUNNEL-W
                           MOVE 3 TO SURFACE
                       ELSE
                           MOVE 2 TO SURFACE
                       END-IF
                   END-IF
               END-IF
           END-IF
           EVALUATE SURFACE
               WHEN 0
                   PERFORM PAINT-SKY
               WHEN 1
                   PERFORM PAINT-FLOOR
               WHEN 2
                   PERFORM PAINT-CEILING
               WHEN OTHER
                   PERFORM PAINT-WALL
           END-EVALUATE
           PERFORM PORTALS
           MOVE R TO OUT-R
           MOVE G TO OUT-G
           MOVE B TO OUT-B
           GOBACK.

       FOG-COLOUR.
      *    Night blue, warming as the online day comes up.
           COMPUTE A = DAWN * DAWN
           COMPUTE FR = 0.07 + 0.55 * A
           COMPUTE FG = 0.09 + 0.20 * A
           COMPUTE FB = 0.20 + 0.10 * A.

       PAINT-SKY.
           COMPUTE RISE = FUNCTION MAX(0, (PIXEL-Y - HORIZON-Y)
                   / SCREEN-H)
           COMPUTE A = FUNCTION EXP(0 - RISE * 6)
           COMPUTE R = 0.012 + (FR - 0.012) * A
           COMPUTE G = 0.014 + (FG - 0.014) * A
           COMPUTE B = 0.035 + (FB - 0.035) * A
      *    A band of dawn on the horizon.
           COMPUTE A = DAWN * DAWN * FUNCTION EXP(0 - RISE * 14)
           COMPUTE R = R + A * 0.9
           COMPUTE G = G + A * 0.32
           COMPUTE B = B + A * 0.25
      *    Status lights in the dark, like stars.
           COMPUTE C = FUNCTION INTEGER(PIXEL-X / SCREEN-H * 90
                   + SKY-X * 260)
           COMPUTE D = FUNCTION INTEGER(PIXEL-Y / SCREEN-H * 90)
           COMPUTE H1 = FUNCTION FRACTION-PART(FUNCTION ABS(
                   FUNCTION SIN(C * 12.9898 + D * 78.233) * 43758.5))
           IF H1 < STAR-COUNT * 0.08 * (1 - DAWN) AND RISE > 0.04
               COMPUTE E = 0.5 + 0.5 * FUNCTION SIN(SCREEN-CLOCK
                       * (1 + H1 * 40) + H1 * 90)
               COMPUTE AU = FUNCTION FRACTION-PART(PIXEL-X / SCREEN-H
                       * 90 + SKY-X * 260) - 0.5
               COMPUTE AA = FUNCTION FRACTION-PART(PIXEL-Y / SCREEN-H
                       * 90) - 0.5
               COMPUTE A = FUNCTION MAX(0, 1 - (AU * AU + AA * AA)
                       * 9) * E
               IF H1 < STAR-COUNT * 0.03
                   COMPUTE G = G + A * 0.8
                   COMPUTE R = R + A * 0.2
               ELSE
                   COMPUTE R = R + A * 0.9
                   COMPUTE G = G + A * 0.55
               END-IF
           END-IF
      *    The far machine room: towers of racks against the sky.
           COMPUTE COL-X = PIXEL-X / SCREEN-H * 14 + SKY-X * 40
           COMPUTE C = FUNCTION INTEGER(COL-X)
           COMPUTE H1 = FUNCTION FRACTION-PART(FUNCTION ABS(
                   FUNCTION SIN(C * 31.7 + 4.1) * 43758.5))
           COMPUTE TALL = 0.03 + H1 * H1 * 0.16
           IF RISE < TALL AND PIXEL-Y > HORIZON-Y
               COMPUTE A = 0.5 + 0.5 * DAWN
               COMPUTE R = 0.025 + FR * 0.3 * A
               COMPUTE G = 0.03 + FG * 0.3 * A
               COMPUTE B = 0.06 + FB * 0.3 * A
      *        Windows of LEDs on each tower.
               COMPUTE AU = FUNCTION FRACTION-PART(COL-X * 6)
               COMPUTE AA = FUNCTION FRACTION-PART(RISE * SCREEN-H / 7)
               COMPUTE D = FUNCTION INTEGER(RISE * SCREEN-H / 7)
               COMPUTE H2 = FUNCTION FRACTION-PART(FUNCTION ABS(
                       FUNCTION SIN(C * 7.1 + D * 3.7
                       + FUNCTION INTEGER(COL-X * 6) * 1.3) * 9187.3))
               COMPUTE LED = 0.5 + 0.5 * FUNCTION SIN(SCREEN-CLOCK
                       * (0.5 + H2 * 6) + H2 * 40)
               IF AU > 0.35 AND AU < 0.65 AND AA > 0.3 AND AA < 0.7
                  AND H2 > 0.55
                   IF H2 > 0.9
                       COMPUTE R = R + 0.6 * LED
                       COMPUTE G = G + 0.12 * LED
                   ELSE
                       COMPUTE G = G + 0.45 * LED
                       COMPUTE B = B + 0.30 * LED
                   END-IF
               END-IF
           END-IF.

       PAINT-FLOOR.
           COMPUTE U = (PIXEL-X - ROW-X (ROW-NO)) / ROW-W (ROW-NO)
           COMPUTE AU = FUNCTION ABS(U)
           MOVE ROW-Z (ROW-NO) TO DIST
           MOVE ROW-S (ROW-NO) TO WZ
           COMPUTE WX = U * ROAD-W
      *    How much of the road one pixel covers, for soft edges.
           COMPUTE AA = 1.2 / ROW-W (ROW-NO)
           COMPUTE PIT-EDGE = 1 + ROW-PIT (ROW-NO)
           PERFORM STEP-HUE
           COMPUTE LAMP = FUNCTION MOD(WZ, SEG-LEN * 8) / SEG-LEN
           COMPUTE LAMP = FUNCTION MIN(LAMP, 8 - LAMP)
           COMPUTE LAMP = LAMP-GLOW * FUNCTION EXP(0 - LAMP * LAMP
                   * 0.35) * (1 - ROW-TUNNEL (ROW-NO))
           IF U < 0 - 1.13 OR U > PIT-EDGE + 0.13
               PERFORM PAINT-RAISED-FLOOR
           ELSE
               PERFORM PAINT-ROAD
           END-IF
           PERFORM ADD-FOG.

       STEP-HUE.
           COMPUTE H1 = ROW-STEP (ROW-NO) * 1.7
           COMPUTE HUE-R = 0.5 + 0.5 * FUNCTION COS(H1)
           COMPUTE HUE-G = 0.5 + 0.5 * FUNCTION COS(H1 - 2.1)
           COMPUTE HUE-B = 0.5 + 0.5 * FUNCTION COS(H1 + 2.1)
           IF ROW-PIT (ROW-NO) > 0.01
               MOVE 1 TO HUE-R
               MOVE 0.62 TO HUE-G
               MOVE 0.05 TO HUE-B
           END-IF.

       PAINT-RAISED-FLOOR.
      *    Perforated tiles on pedestals, cold air glowing underneath.
           COMPUTE A = FUNCTION MOD(WX + 100000, TILE-SIZE) / TILE-SIZE
           COMPUTE C = FUNCTION MOD(WZ, TILE-SIZE) / TILE-SIZE
           COMPUTE R = 0.085
           COMPUTE G = 0.095
           COMPUTE B = 0.13
           COMPUTE D = FUNCTION MIN(FUNCTION MIN(A, 1 - A),
                   FUNCTION MIN(C, 1 - C))
           IF D < 0.03
               COMPUTE R = 0.03
               COMPUTE G = 0.04
               COMPUTE B = 0.07
           ELSE
      *        The holes, until they are too small to see.
               IF DIST < 9000
                   COMPUTE H1 = FUNCTION FRACTION-PART(A * 8) - 0.5
                   COMPUTE H2 = FUNCTION FRACTION-PART(C * 8) - 0.5
                   IF H1 * H1 + H2 * H2 < 0.06
                       COMPUTE E = 1 - DIST / 9000
                       COMPUTE R = R - 0.04 * E
                       COMPUTE G = G - 0.035 * E
                       COMPUTE B = B - 0.02 * E
                   END-IF
               END-IF
           END-IF
      *    Every fourth row of tiles is a cold aisle, lit from below.
           COMPUTE H1 = FUNCTION MOD(FUNCTION INTEGER((WX + 100000)
                   / TILE-SIZE), 4)
           IF H1 = 0
               COMPUTE E = 0.5 + 0.5 * FUNCTION SIN(WZ * 0.002
                       - SCREEN-CLOCK * 2)
               COMPUTE B = B + 0.07 * NEON * (0.6 + 0.4 * E)
               COMPUTE G = G + 0.035 * NEON * (0.6 + 0.4 * E)
           END-IF
      *    The road's glow spills onto the floor.
           COMPUTE E = FUNCTION EXP(0 - (AU - 1.1) * 3) * NEON
           IF U > 0
               COMPUTE E = FUNCTION EXP(0 - (U - PIT-EDGE - 0.1) * 3)
                       * NEON
           END-IF
           COMPUTE R = R + HUE-R * 0.10 * E + LAMP * 0.12
           COMPUTE G = G + HUE-G * 0.10 * E + LAMP * 0.10
           COMPUTE B = B + HUE-B * 0.10 * E + LAMP * 0.07.

       PAINT-ROAD.
           COMPUTE H1 = FUNCTION FRACTION-PART(FUNCTION ABS(
                   FUNCTION SIN(FUNCTION INTEGER(WX / 40) * 12.9898
                   + FUNCTION INTEGER(WZ / 40) * 78.233) * 43758.5))
           COMPUTE E = 1 - FUNCTION MIN(1, DIST / 12000)
           COMPUTE R = 0.105 + 0.025 * H1 * E
           COMPUTE G = 0.11 + 0.025 * H1 * E
           COMPUTE B = 0.125 + 0.025 * H1 * E
      *    The pit lane, hatched amber where it opens and closes.
           IF U > 1 AND ROW-PIT (ROW-NO) > 0.01
               COMPUTE R = R + 0.05
               COMPUTE G = G + 0.03
               IF ROW-PIT (ROW-NO) < 0.8
                   COMPUTE A = FUNCTION FRACTION-PART((WZ / 300)
                           + U * 2)
                   IF A < 0.5
                       COMPUTE R = R + 0.35 * HUE-R
                       COMPUTE G = G + 0.35 * HUE-G
                   END-IF
               END-IF
           END-IF
      *    Rumble strips at both edges, alternating as they rush past.
           COMPUTE A = FUNCTION MOD(FUNCTION INTEGER(WZ / (SEG-LEN
                   * RUMBLE-LEN)), 2)
           IF (AU > 1 AND U < 0) OR (U > PIT-EDGE)
              OR (U > 1 AND U < 1.13 AND ROW-PIT (ROW-NO) < 0.01)
               IF A = 0
                   COMPUTE R = 0.85
                   COMPUTE G = 0.86
                   COMPUTE B = 0.9
               ELSE
                   COMPUTE R = 0.15 + 0.85 * HUE-R * 0.6
                   COMPUTE G = 0.15 + 0.85 * HUE-G * 0.6
                   COMPUTE B = 0.15 + 0.85 * HUE-B * 0.6
               END-IF
           END-IF
      *    A neon edge line inside each rumble strip.
           COMPUTE D = FUNCTION MIN(FUNCTION ABS(U + 0.97),
                   FUNCTION ABS(U - 0.97))
           IF ROW-PIT (ROW-NO) > 0.01
               COMPUTE D = FUNCTION MIN(FUNCTION ABS(U + 0.97),
                       FUNCTION ABS(U - PIT-EDGE + 0.03))
           END-IF
           COMPUTE E = FUNCTION MAX(0, 1 - D / (0.012 + AA))
           COMPUTE R = R + E * (0.3 + 0.7 * HUE-R) * NEON
           COMPUTE G = G + E * (0.3 + 0.7 * HUE-G) * NEON
           COMPUTE B = B + E * (0.3 + 0.7 * HUE-B) * NEON
      *    Lane dashes: amber, two segments on, two off.
           COMPUTE D = FUNCTION MIN(FUNCTION ABS(U + 0.333),
                   FUNCTION ABS(U - 0.333))
           IF ROW-PIT (ROW-NO) > 0.5
               COMPUTE D = FUNCTION MIN(D, FUNCTION ABS(U - 1))
           END-IF
           IF FUNCTION MOD(FUNCTION INTEGER(WZ / (SEG-LEN * 2)), 2) = 0
               COMPUTE E = FUNCTION MAX(0, 1 - D / (0.014 + AA))
               COMPUTE R = R + (1.0 - R) * E
               COMPUTE G = G + (0.68 - G) * E
               COMPUTE B = B + (0.12 - B) * E
           END-IF
      *    Lamp pools and their reflection on the wet road.
           COMPUTE R = R + LAMP * 0.30
           COMPUTE G = G + LAMP * 0.25
           COMPUTE B = B + LAMP * 0.18
           IF ROW-TUNNEL (ROW-NO) > 0.5
      *        Sodium lights overhead, passing every second segment.
               COMPUTE A = FUNCTION MOD(WZ, SEG-LEN * 2) / SEG-LEN - 1
               COMPUTE E = FUNCTION EXP(0 - A * A * 6)
                       * FUNCTION EXP(0 - AU * AU * 1.5)
               COMPUTE R = R * 0.7 + E * 0.35
               COMPUTE G = G * 0.7 + E * 0.18
               COMPUTE B = B * 0.7 + E * 0.03
           END-IF.

       PAINT-CEILING.
           COMPUTE U = (PIXEL-X - ROW-X (ROW-NO)) / ROW-W (ROW-NO)
           COMPUTE AU = FUNCTION ABS(U)
           MOVE ROW-Z (ROW-NO) TO DIST
           MOVE ROW-S (ROW-NO) TO WZ
           COMPUTE R = 0.05
           COMPUTE G = 0.05
           COMPUTE B = 0.06
      *    Cable trays along the ceiling.
           IF FUNCTION MOD(FUNCTION INTEGER((U + 2) * 5), 2) = 0
               COMPUTE R = 0.07
               COMPUTE G = 0.075
               COMPUTE B = 0.09
           END-IF
           COMPUTE A = FUNCTION MOD(WZ, SEG-LEN * 2) / SEG-LEN - 1
           COMPUTE E = FUNCTION EXP(0 - A * A * 30)
           IF AU < 0.12
               COMPUTE R = R + E * 1.4
               COMPUTE G = G + E * 0.75
               COMPUTE B = B + E * 0.2
           END-IF
           COMPUTE E = FUNCTION EXP(0 - A * A * 4) * 0.18
           COMPUTE R = R + E
           COMPUTE G = G + E * 0.55
           PERFORM ADD-FOG.

       PAINT-WALL.
      *    The wall is nearer than the floor or ceiling behind it.
           COMPUTE U = (PIXEL-X - ROW-X (ROW-NO)) / ROW-W (ROW-NO)
           COMPUTE AU = FUNCTION ABS(U)
           COMPUTE DIST = ROW-Z (ROW-NO) * TUNNEL-W / AU
           COMPUTE CAM-Z = ROW-S (ROW-NO) - ROW-Z (ROW-NO)
           COMPUTE WZ = CAM-Z + DIST
           COMPUTE R = 0.07
           COMPUTE G = 0.07
           COMPUTE B = 0.08
      *    Panels, and a bar of light every second segment.
           COMPUTE A = FUNCTION MOD(WZ, SEG-LEN * 2) / (SEG-LEN * 2)
           IF A < 0.06
               COMPUTE R = 0.03
               COMPUTE G = 0.03
               COMPUTE B = 0.035
           END-IF
           IF A > 0.45 AND A < 0.55
               COMPUTE E = 1 - FUNCTION ABS(A - 0.5) * 20
               COMPUTE R = R + E * 1.1
               COMPUTE G = G + E * 0.55
               COMPUTE B = B + E * 0.12
           END-IF
      *    A neon strip at waist height, in the step's colour.
           PERFORM STEP-HUE
      *    How high up the wall this is, from -1 at the floor.
           COMPUTE E = (PIXEL-Y - HORIZON-Y) / (ROW-W (ROW-NO)
                   * AU / TUNNEL-W) * ROAD-W / CAM-H
           COMPUTE E = FUNCTION EXP(0 - (E + 0.55) * (E + 0.55) * 400)
           COMPUTE R = R + E * HUE-R * NEON
           COMPUTE G = G + E * HUE-G * NEON
           COMPUTE B = B + E * HUE-B * NEON
           PERFORM ADD-FOG.

       ADD-FOG.
           COMPUTE FOG = FUNCTION MIN(1, (DIST / VIEW-Z / FOG-DEPTH)
                   ** 1.4)
           IF ROW-TUNNEL (ROW-NO) > 0.5
               COMPUTE FOG = FOG * 0.4
           END-IF
           COMPUTE R = R + (FR - R) * FOG
           COMPUTE G = G + (FG - G) * FOG
           COMPUTE B = B + (FB - B) * FOG.

      *----------------------------------------------------------------
      * The face of the machine room wall around a tunnel's mouth,
      * as you come up to it, and from inside as you come out.
      *----------------------------------------------------------------
       PORTALS.
           IF ENTRY-ROW > 0
               COMPUTE TOP-NO = ENTRY-ROW + 1
               PERFORM PORTAL-FACE
           END-IF
           IF EXIT-ROW > 0
               COMPUTE TOP-NO = EXIT-ROW + 1
               PERFORM PORTAL-FACE
           END-IF.

       PORTAL-FACE.
           IF PIXEL-Y > TOP-NO - 1 AND ROW-W (TOP-NO) > 0
               COMPUTE U = (PIXEL-X - ROW-X (TOP-NO)) / ROW-W (TOP-NO)
               COMPUTE A = HORIZON-Y + (HORIZON-Y - TOP-NO)
                       * (TUNNEL-H - CAM-H) / CAM-H
      *        Behind the face: further than its floor, or sky.
               IF (SURFACE = 0 OR ROW-NO > TOP-NO
                  OR (SURFACE = 2 AND ROW-NO < TOP-NO))
                  AND (FUNCTION ABS(U) > TUNNEL-W OR PIXEL-Y > A)
                   COMPUTE DIST = ROW-Z (TOP-NO)
                   COMPUTE C = FUNCTION MOD(FUNCTION INTEGER(U * 4)
                           + FUNCTION INTEGER((PIXEL-Y - TOP-NO)
                           / ROW-W (TOP-NO) * 4), 2)
                   COMPUTE R = 0.06 + 0.015 * C
                   COMPUTE G = 0.065 + 0.015 * C
                   COMPUTE B = 0.08 + 0.015 * C
      *            A lit frame round the mouth.
                   COMPUTE D = FUNCTION MIN(FUNCTION ABS(FUNCTION ABS(U)
                           - TUNNEL-W - 0.06), FUNCTION ABS(PIXEL-Y - A
                           - ROW-W (TOP-NO) * 0.06) / ROW-W (TOP-NO))
                   IF FUNCTION ABS(U) < TUNNEL-W + 0.12
                      AND PIXEL-Y < A + ROW-W (TOP-NO) * 0.12
                       COMPUTE E = FUNCTION MAX(0, 1 - D * 30)
                       COMPUTE R = R + E * 1.0
                       COMPUTE G = G + E * 0.6
                       COMPUTE B = B + E * 0.1
                   END-IF
                   MOVE TOP-NO TO ROW-NO
                   PERFORM ADD-FOG
               END-IF
           END-IF.
