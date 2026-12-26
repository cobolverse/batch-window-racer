       IDENTIFICATION DIVISION.
       PROGRAM-ID. RACE.
      *----------------------------------------------------------------
      * The night shift. RACE lays the track out of the night's job
      * stream, drives your job and the others through it, and works
      * out what the camera sees: one line of road for every row of
      * the screen (ROWS), and every rack, job, ABEND and gantry in
      * view (SPRITES). The GPU programs only paint what this says.
      * The page CALLs it once a frame, on the CPU.
      *----------------------------------------------------------------
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      * Change these while you drive. They are your job's car.
       01 TOP-SPEED            COMP-1 VALUE 290.
          88 TOP-SPEED-RANGE   VALUE 120 THRU 480.
       01 PICKUP               COMP-1 VALUE 80.
          88 PICKUP-RANGE      VALUE 20 THRU 240.
       01 BRAKES               COMP-1 VALUE 220.
          88 BRAKES-RANGE      VALUE 60 THRU 500.
       01 GRIP                 COMP-1 VALUE 1.0.
          88 GRIP-RANGE        VALUE 0.3 THRU 2.5.
       01 BOOST-KICK           COMP-1 VALUE 1.30.
          88 BOOST-KICK-RANGE  VALUE 1 THRU 2.
       01 CPU-LIMIT            COMP-1 VALUE 70.
          88 CPU-LIMIT-RANGE   VALUE 20 THRU 300.
       01 MAX-RC               COMP-1 VALUE 16.
          88 MAX-RC-RANGE      VALUE 4 THRU 64.
      * And these are the night.
       01 WINDOW-SECONDS       COMP-1 VALUE 150.
          88 WINDOW-RANGE      VALUE 60 THRU 600.
       01 JOB-COUNT            PIC S9(4) COMP-5 VALUE 22.
          88 JOB-COUNT-RANGE   VALUE 0 THRU 40.
       01 HAZARD-RATE          COMP-1 VALUE 0.55.
          88 HAZARD-RATE-RANGE VALUE 0 THRU 1.
       01 JOB-PACE             COMP-1 VALUE 1.0.
          88 JOB-PACE-RANGE    VALUE 0.3 THRU 2.
       01 PIT-LIMIT            COMP-1 VALUE 130.
          88 PIT-LIMIT-RANGE   VALUE 40 THRU 300.

      * The world, in road units. The road is 4,000 wide.
       78 SEG-LEN              VALUE 200.
       78 ROAD-W               VALUE 2000.
       78 CAM-H                VALUE 1000.
       78 CAM-D                VALUE 0.84.
       78 VIEW                 VALUE 240.
       78 KMH                  VALUE 40.
       78 MAX-SEGS             VALUE 7000.
       78 MAX-ROWS             VALUE 1200.
       78 MAX-SPRITES          VALUE 320.
       78 MAX-PARTS            VALUE 96.
       78 TUNNEL-W             VALUE 1.45.

       01 TRACK.
          05 SEG               OCCURS 7000.
             10 SEG-CURVE      COMP-1.
             10 SEG-Y          COMP-1.
             10 SEG-STEP       PIC S9(4) COMP-5.
             10 SEG-HAZ        PIC S9(4) COMP-5.
             10 SEG-HAZ-X      COMP-1.
             10 SEG-PROP       PIC S9(4) COMP-5.
             10 SEG-PIT        COMP-1.
             10 SEG-TUNNEL     COMP-1.
             10 SEG-GANTRY     PIC S9(4) COMP-5.
       01 SEGS                 PIC S9(9) COMP-5 VALUE 0.
       01 FINISH-SEG           PIC S9(9) COMP-5 VALUE 0.
       01 BUILT                PIC S9(4) COMP-5 VALUE 0.

       01 STEP-LIST.
          05 STEP-AT           OCCURS 24.
             10 STEP-NAME      PIC X(16).
             10 STEP-KIND      PIC 9.
             10 STEP-COND      PIC 99.
       01 STEP-COUNT           PIC S9(4) COMP-5 VALUE 0.

       01 JOB-NAMES.
          05 FILLER            PIC X(32) VALUE
             "GLPOST01INVREORGPAYCALC2SORTWK01".
          05 FILLER            PIC X(32) VALUE
             "ARCHIVE7IDCAMS03DB2UNL04BACKUP99".
          05 FILLER            PIC X(32) VALUE
             "IEBGEN12LEDGER08CICSDUMPACCRUALS".
          05 FILLER            PIC X(32) VALUE
             "STMTPRT1FTPOUT02SMFDUMP2RECON007".
          05 FILLER            PIC X(32) VALUE
             "BILLRUN1TAXCALC1INTERES1DFSORT11".
          05 FILLER            PIC X(32) VALUE
             "HSMMIG01CLAIMS04MQDRAIN2ETLLOAD1".
          05 FILLER            PIC X(32) VALUE
             "RPTGEN03VSAMRORGPURGE001EODCLOSE".
          05 FILLER            PIC X(32) VALUE
             "FXRATE01COPYTAPEAUDITLOGIMSBKUP2".
          05 FILLER            PIC X(32) VALUE
             "DLYSTATSCKPT0001GDGROLL1PRINTQ02".
          05 FILLER            PIC X(32) VALUE
             "EXTRACT9MAILOUT1ROLLUP03ZAPCHECK".

      * One road piece: ENTER and LEAVE ease the bend in and out.
       01 PIECE.
          05 P-ENTER           PIC S9(5) COMP-5.
          05 P-HOLD            PIC S9(5) COMP-5.
          05 P-LEAVE           PIC S9(5) COMP-5.
          05 P-CURVE           COMP-1.
          05 P-HILL            COMP-1.
          05 P-TUNNEL          COMP-1.
          05 P-PIT             COMP-1.
       01 LAST-Y               COMP-1 VALUE 0.
       01 START-Y              COMP-1.
       01 TOTAL                PIC S9(5) COMP-5.
       01 PIECE-AT             PIC S9(5) COMP-5.
       01 EASE                 COMP-1.
       01 NEW-NAME             PIC X(16).
       01 NEW-KIND             PIC 9.
       01 NEW-COND             PIC 99.

      * Sparks, hex bytes and dust, on the screen.
       01 PARTS.
          05 PART              OCCURS 96.
             10 PART-X         COMP-1.
             10 PART-Y         COMP-1.
             10 PART-VX        COMP-1.
             10 PART-VY        COMP-1.
             10 PART-LIFE      COMP-1.
             10 PART-KIND      COMP-1.
             10 PART-SEED      COMP-1.
       01 PART-NEXT            PIC S9(4) COMP-5 VALUE 1.
       01 SPAWN-N              PIC S9(4) COMP-5.
       01 SPAWN-KIND           COMP-1.
       01 SPAWN-X              COMP-1.
       01 SPAWN-Y              COMP-1.
       01 SPAWN-POWER          COMP-1.

      * What the camera saw of each segment, near to far.
       01 SEEN.
          05 SEEN-AT           OCCURS 242.
             10 SEEN-SCALE     COMP-1.
             10 SEEN-X         COMP-1.
             10 SEEN-Y         COMP-1.
             10 SEEN-CLIP      COMP-1.
             10 SEEN-SEG       PIC S9(9) COMP-5.
       01 SEEN-COUNT           PIC S9(4) COMP-5.

       01 I                    PIC S9(9) COMP-5.
       01 J                    PIC S9(9) COMP-5.
       01 K                    PIC S9(9) COMP-5.
       01 N                    PIC S9(9) COMP-5.
       01 S                    PIC S9(9) COMP-5.
       01 R                    PIC S9(9) COMP-5.
       01 R-FROM               PIC S9(9) COMP-5.
       01 R-TO                 PIC S9(9) COMP-5.
       01 ROW-COUNT            PIC S9(9) COMP-5.
       01 BASE-SEG             PIC S9(9) COMP-5.
       01 PLAYER-SEG           PIC S9(9) COMP-5.
       01 LAST-HAZ             PIC S9(9) COMP-5.
       01 LANE-NO              PIC S9(4) COMP-5.
       01 HASH                 COMP-1.
       01 HASH-IN              COMP-1.
       01 HASH-K               COMP-1.
       01 DT                   COMP-1.
       01 PCT                  COMP-1.
       01 TOP-NOW                COMP-1.
       01 MAX-U                COMP-1.
       01 CAM-X                COMP-1.
       01 CAM-Y                COMP-1.
       01 CAM-Z                COMP-1.
       01 CAM-DEPTH            COMP-1.
       01 PLAYER-Y             COMP-1.
       01 BASE-PCT             COMP-1.
       01 PLAYER-PCT           COMP-1.
       01 CX                   COMP-1.
       01 DX                   COMP-1.
       01 Z1                   COMP-1.
       01 Z2                   COMP-1.
       01 SC1                  COMP-1.
       01 SC2                  COMP-1.
       01 SX1                  COMP-1.
       01 SX2                  COMP-1.
       01 SY1                  COMP-1.
       01 SY2                  COMP-1.
       01 SW1                  COMP-1.
       01 SW2                  COMP-1.
       01 CLIP                 COMP-1.
       01 T                    COMP-1.
       01 INV                  COMP-1.
       01 HALF-W               COMP-1.
       01 HALF-H               COMP-1.
       01 F                    COMP-1.
       01 OX                   COMP-1.
       01 OW                   COMP-1.
       01 OH                   COMP-1.
       01 OKIND                COMP-1.
       01 OSEED                COMP-1.
       01 OFOG                 COMP-1.
       01 OSC                  COMP-1.
       01 OSX                  COMP-1.
       01 OSY                  COMP-1.
       01 OCLIP                COMP-1.
       01 GAP                  COMP-1.
       01 SIDE                 COMP-1.
       01 EDGE                 COMP-1.
       01 AIM                  COMP-1.
       01 BEST                 COMP-1.
       01 WORST                COMP-1.
       01 CURVE-NOW            COMP-1.
       01 TOO-FAST             COMP-1.
       01 MINUTES              COMP-1.
       01 STEERING             COMP-1.
       01 PEDAL                COMP-1.
       01 STOPPING             COMP-1.
       01 PRESSING             COMP-1.
       01 AHEAD                COMP-1.
       01 STEP-NO              PIC S9(4) COMP-5.
       01 BYPASS               PIC S9(4) COMP-5.
       01 MSG-NEW              PIC X(32).
       01 SUB-NEW              PIC X(32).
       01 BIG-NEW              PIC X(16).
       01 NUM-TEXT.
          05 NUM-3             PIC 9(3).
          05 FILLER            PIC X VALUE SPACE.
       01 NUM-TEXT-2.
          05 NUM-2             PIC 99.
          05 FILLER            PIC X VALUE SPACE.
       01 POS-TEXT.
          05 POS-A             PIC 99.
          05 FILLER            PIC X VALUE "/".
          05 POS-B             PIC 99.
       01 RC-TEXT.
          05 FILLER            PIC X(3) VALUE "RC=".
          05 RC-SHOW           PIC 99.
       01 COND-TEXT.
          05 FILLER            PIC X(6) VALUE "COND=(".
          05 COND-SHOW         PIC 99.
          05 FILLER            PIC X(4) VALUE ",LT)".

       LINKAGE SECTION.
      * From the page: the keys, the time and the size of the screen.
       01 PAD.
          05 FRAME-DT          COMP-1.
          05 STEER             COMP-1.
          05 THROTTLE          COMP-1.
          05 BRAKE             COMP-1.
          05 BOOST             COMP-1.
          05 START-KEY         COMP-1.
          05 SCREEN-W          COMP-1.
          05 SCREEN-H          COMP-1.
          05 AUTO-PILOT        COMP-1.
      * Your job, and the night so far. The page keeps it for RACE,
      * so that an edit above doesn't lose your place.
       01 GAME.
          05 GAME-READY        COMP-1.
          05 GAME-MODE              COMP-1.
          05 COUNTDOWN         COMP-1.
          05 RACE-CLOCK        COMP-1.
          05 PENALTY           COMP-1.
          05 PLAYER-Z          COMP-1.
          05 PLAYER-X          COMP-1.
          05 SPEED             COMP-1.
          05 STEER-NOW         COMP-1.
          05 CPU-USED          COMP-1.
          05 RC                COMP-1.
          05 RC-WORST          COMP-1.
          05 BOOST-TANK        COMP-1.
          05 BOOSTING          COMP-1.
          05 PLACE-NOW          COMP-1.
          05 OVERTAKES         COMP-1.
          05 NEAR-MISSES       COMP-1.
          05 SHAKE             COMP-1.
          05 SPIN              COMP-1.
          05 HIT-STOP          COMP-1.
          05 SCRAPE            COMP-1.
          05 HIT-SEG           COMP-1.
          05 PIT-DONE          COMP-1.
          05 PIT-TICK          COMP-1.
          05 BYPASS-SAID       COMP-1.
          05 SKY-SHIFT         COMP-1.
          05 FLASH-AMT         COMP-1.
          05 FLASH-R           COMP-1.
          05 FLASH-G           COMP-1.
          05 FLASH-B           COMP-1.
          05 MSG-AGE           COMP-1.
          05 BIG-AGE           COMP-1.
          05 ENGINE-DEAD       COMP-1.
          05 RESULT            COMP-1.
          05 BOOST-FX          COMP-1.
          05 WOBBLE            COMP-1.
          05 WALL-CLOCK        COMP-1.
          05 BIG-WORD          COMP-1.
       01 JOBS.
          05 JOB-AT            OCCURS 40.
             10 JOB-Z          COMP-1.
             10 JOB-X          COMP-1.
             10 JOB-SPEED      COMP-1.
             10 JOB-AIM        COMP-1.
             10 JOB-AHEAD      COMP-1.
             10 JOB-BUMP       COMP-1.
      * What the page and the GPU programs read back.
       01 SOUNDS.
          05 SFX-HIT           COMP-1.
          05 SFX-CRASH         COMP-1.
          05 SFX-PASS          COMP-1.
          05 SFX-NEAR          COMP-1.
          05 SFX-PIT           COMP-1.
          05 SFX-BEEP          COMP-1.
          05 SFX-GO            COMP-1.
          05 SFX-ABEND         COMP-1.
          05 SFX-END           COMP-1.
          05 SFX-RUMBLE        COMP-1.
       01 SCENE.
          05 SPRITE-COUNT      COMP-1.
          05 HORIZON-Y         COMP-1.
          05 VANISH-X          COMP-1.
          05 SKY-X             COMP-1.
          05 SPEED-FX          COMP-1.
          05 BOOST-GLOW        COMP-1.
          05 SHAKE-X           COMP-1.
          05 SHAKE-Y           COMP-1.
          05 ROLL              COMP-1.
          05 FLASH-NOW         COMP-1.
          05 FLASH-RED         COMP-1.
          05 FLASH-GREEN       COMP-1.
          05 FLASH-BLUE        COMP-1.
          05 DAWN              COMP-1.
          05 IN-TUNNEL         COMP-1.
          05 ENTRY-ROW         COMP-1.
          05 EXIT-ROW          COMP-1.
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
       01 SPRITES.
          05 SPRITE-AT         OCCURS 320.
             10 SPR-X          COMP-1.
             10 SPR-Y          COMP-1.
             10 SPR-W          COMP-1.
             10 SPR-H          COMP-1.
       01 SPRITE-LOOKS.
          05 SPRITE-LOOK       OCCURS 320.
             10 SPR-KIND       COMP-1.
             10 SPR-CLIP       COMP-1.
             10 SPR-SEED       COMP-1.
             10 SPR-FOG        COMP-1.
       01 TAGS.
          05 LABELS            PIC X(320).
          05 SIGNS             PIC X(384).
       01 HUD.
          05 HUD-STEP          PIC X(16).
          05 HUD-MSG           PIC X(32).
          05 HUD-SUB           PIC X(32).
          05 HUD-BIG           PIC X(16).
          05 HUD-CLOCK.
             10 CLOCK-HH       PIC 99.
             10 FILLER         PIC X VALUE ":".
             10 CLOCK-MM       PIC 99.
          05 HUD-POS           PIC X(5).
          05 HUD-SPEED         PIC 9(3).
          05 HUD-RC            PIC X(5).
          05 HUD-COND          PIC X(12).

       PROCEDURE DIVISION USING PAD GAME JOBS SOUNDS SCENE ROWS
                                ROW-LOOKS SPRITES SPRITE-LOOKS TAGS
                                HUD.
       MAIN-LINE.
           IF BUILT = 0
               PERFORM BUILD-TRACK
               MOVE 1 TO BUILT
           END-IF
           IF GAME-READY = 0
               PERFORM NEW-RACE
               MOVE 0 TO GAME-MODE
               MOVE 1 TO GAME-READY
           END-IF
           INITIALIZE SOUNDS
           COMPUTE DT = FUNCTION MIN(FRAME-DT, 0.05)
           COMPUTE WALL-CLOCK = WALL-CLOCK + DT
           IF HIT-STOP > 0
               COMPUTE HIT-STOP = HIT-STOP - DT
               COMPUTE DT = DT * 0.12
           END-IF
           COMPUTE MAX-U = TOP-SPEED * KMH
           EVALUATE TRUE
               WHEN GAME-MODE = 0
                   PERFORM ROBOT
                   PERFORM DRIVE
                   IF START-KEY > 0
                       PERFORM NEW-RACE
                       MOVE 1 TO GAME-MODE
                       MOVE 3.99 TO COUNTDOWN
                       MOVE 1 TO SFX-BEEP
                       MOVE 0 TO BIG-AGE
                   END-IF
               WHEN GAME-MODE = 1
                   PERFORM COUNT-DOWN
               WHEN GAME-MODE = 2
                   MOVE STEER TO STEERING
                   MOVE THROTTLE TO PEDAL
                   MOVE BRAKE TO STOPPING
                   MOVE BOOST TO PRESSING
                   IF AUTO-PILOT > 0
                       PERFORM ROBOT
                   END-IF
                   PERFORM DRIVE
                   PERFORM COLLIDE
                   PERFORM PIT-LANE
                   PERFORM KEEP-TIME
               WHEN OTHER
                   PERFORM ROBOT
                   MOVE 0 TO PEDAL PRESSING
                   MOVE 0.35 TO STOPPING
                   PERFORM DRIVE
                   IF START-KEY > 0 AND BIG-AGE > 1.5
                       PERFORM NEW-RACE
                       MOVE 1 TO GAME-MODE
                       MOVE 3.99 TO COUNTDOWN
                   END-IF
           END-EVALUATE
           IF GAME-MODE NOT = 1
               PERFORM MOVE-JOBS
           END-IF
           PERFORM COUNT-PLACES
           PERFORM MOVE-PARTS
           PERFORM CAMERA
           PERFORM PROJECT
           PERFORM PLACE-SPRITES
           PERFORM WRITE-HUD
           GOBACK.

      *----------------------------------------------------------------
      * The night's job stream, step by step. Each step is a stretch
      * of road with a gantry over its first segment.
      *----------------------------------------------------------------
       BUILD-TRACK.
           MOVE 0 TO SEGS
           MOVE 0 TO STEP-COUNT
           MOVE 0 TO LAST-Y
           MOVE SPACES TO SIGNS

           MOVE "JES2 READER" TO NEW-NAME
           MOVE 0 TO NEW-KIND
           PERFORM NEW-STEP
           MOVE 0 TO P-ENTER P-LEAVE P-CURVE P-HILL P-TUNNEL P-PIT
           MOVE 60 TO P-HOLD
           PERFORM LAY-PIECE

           MOVE "STEP010 IEFBR14" TO NEW-NAME
           MOVE 1 TO NEW-KIND
           PERFORM NEW-STEP
           MOVE 30 TO P-ENTER P-LEAVE
           MOVE 60 TO P-HOLD
           MOVE 2 TO P-CURVE
           MOVE 0 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 25 TO P-ENTER P-HOLD P-LEAVE
           MOVE 0 TO P-CURVE
           MOVE 5000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE -5000 TO P-HILL
           MOVE -1.5 TO P-CURVE
           PERFORM LAY-PIECE

           MOVE "STEP020 DFSORT" TO NEW-NAME
           PERFORM NEW-STEP
           MOVE 30 TO P-ENTER P-LEAVE
           MOVE 50 TO P-HOLD
           MOVE -4 TO P-CURVE
           MOVE 0 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 4 TO P-CURVE
           PERFORM LAY-PIECE
           MOVE -3 TO P-CURVE
           MOVE 3000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 3 TO P-CURVE
           MOVE -3000 TO P-HILL
           PERFORM LAY-PIECE

           MOVE "STEP030 IEBGENER" TO NEW-NAME
           PERFORM NEW-STEP
           MOVE 25 TO P-ENTER P-LEAVE
           MOVE 40 TO P-HOLD
           MOVE 0 TO P-CURVE
           MOVE 9000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE -9000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 2 TO P-CURVE
           MOVE 7000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE -2 TO P-CURVE
           MOVE -7000 TO P-HILL
           PERFORM LAY-PIECE

           MOVE "PIT A" TO NEW-NAME
           MOVE 2 TO NEW-KIND
           MOVE 12 TO NEW-COND
           PERFORM NEW-STEP
           PERFORM PIT-PIECE

           MOVE "STEP040 IDCAMS" TO NEW-NAME
           MOVE 1 TO NEW-KIND
           PERFORM NEW-STEP
           MOVE 15 TO P-ENTER P-LEAVE
           MOVE 20 TO P-HOLD
           MOVE 6 TO P-CURVE
           PERFORM LAY-PIECE
           MOVE -6 TO P-CURVE
           PERFORM LAY-PIECE
           MOVE 5 TO P-CURVE
           PERFORM LAY-PIECE
           MOVE 0 TO P-CURVE
           MOVE 0 TO P-ENTER P-LEAVE
           MOVE 40 TO P-HOLD
           PERFORM LAY-PIECE

           MOVE "STEP050 DB2REORG" TO NEW-NAME
           PERFORM NEW-STEP
           MOVE 1 TO P-TUNNEL
           MOVE 40 TO P-ENTER P-LEAVE
           MOVE 160 TO P-HOLD
           MOVE 1.5 TO P-CURVE
           PERFORM LAY-PIECE
           MOVE -2 TO P-CURVE
           MOVE 60 TO P-HOLD
           PERFORM LAY-PIECE
           MOVE 0 TO P-TUNNEL

           MOVE "STEP060 PAYCALC" TO NEW-NAME
           PERFORM NEW-STEP
           MOVE 30 TO P-ENTER P-LEAVE
           MOVE 50 TO P-HOLD
           MOVE -3 TO P-CURVE
           MOVE 6000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 4 TO P-CURVE
           MOVE -6000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 25 TO P-ENTER P-LEAVE
           MOVE 30 TO P-HOLD
           MOVE -5 TO P-CURVE
           MOVE 0 TO P-HILL
           PERFORM LAY-PIECE

           MOVE "PIT B" TO NEW-NAME
           MOVE 2 TO NEW-KIND
           MOVE 8 TO NEW-COND
           PERFORM NEW-STEP
           PERFORM PIT-PIECE

           MOVE "STEP070 GLPOST" TO NEW-NAME
           MOVE 1 TO NEW-KIND
           PERFORM NEW-STEP
           MOVE 50 TO P-ENTER P-LEAVE
           MOVE 100 TO P-HOLD
           MOVE 2.5 TO P-CURVE
           MOVE 0 TO P-HILL
           PERFORM LAY-PIECE
           MOVE -2.5 TO P-CURVE
           MOVE 4000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 40 TO P-ENTER P-LEAVE
           MOVE 70 TO P-HOLD
           MOVE 3 TO P-CURVE
           MOVE -4000 TO P-HILL
           PERFORM LAY-PIECE

           MOVE "STEP080 BACKUP" TO NEW-NAME
           PERFORM NEW-STEP
           MOVE 20 TO P-ENTER P-LEAVE
           MOVE 25 TO P-HOLD
           MOVE 0 TO P-CURVE
           MOVE 11000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE -11000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 9000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 3 TO P-CURVE
           MOVE -9000 TO P-HILL
           PERFORM LAY-PIECE

           MOVE "PIT C" TO NEW-NAME
           MOVE 2 TO NEW-KIND
           MOVE 4 TO NEW-COND
           PERFORM NEW-STEP
           PERFORM PIT-PIECE

           MOVE "STEP090 ARCHIVE" TO NEW-NAME
           MOVE 1 TO NEW-KIND
           PERFORM NEW-STEP
           MOVE 20 TO P-ENTER P-LEAVE
           MOVE 30 TO P-HOLD
           MOVE -5 TO P-CURVE
           MOVE 0 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 5 TO P-CURVE
           PERFORM LAY-PIECE
           MOVE -6 TO P-CURVE
           MOVE 4000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 3 TO P-CURVE
           MOVE -4000 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 1 TO P-TUNNEL
           MOVE 30 TO P-ENTER P-LEAVE
           MOVE 80 TO P-HOLD
           MOVE -2.5 TO P-CURVE
           MOVE 0 TO P-HILL
           PERFORM LAY-PIECE
           MOVE 0 TO P-TUNNEL

           MOVE "STEP099 CLEANUP" TO NEW-NAME
           PERFORM NEW-STEP
           MOVE 0 TO P-ENTER P-LEAVE P-CURVE P-HILL
           MOVE 70 TO P-HOLD
           PERFORM LAY-PIECE

           MOVE "$HASP395 ENDED" TO NEW-NAME
           MOVE 3 TO NEW-KIND
           PERFORM NEW-STEP
           MOVE SEGS TO FINISH-SEG
           ADD 1 TO FINISH-SEG
           MOVE 600 TO P-HOLD
           PERFORM LAY-PIECE
           PERFORM PLACE-HAZARDS.

       NEW-STEP.
           ADD 1 TO STEP-COUNT
           MOVE NEW-NAME TO STEP-NAME (STEP-COUNT)
           MOVE NEW-KIND TO STEP-KIND (STEP-COUNT)
           MOVE NEW-COND TO STEP-COND (STEP-COUNT)
           COMPUTE J = (STEP-COUNT - 1) * 16 + 1
           MOVE NEW-NAME TO SIGNS (J:16)
           IF NEW-KIND = 2
               MOVE NEW-COND TO COND-SHOW
               MOVE "PIT " TO SIGNS (J:4)
               COMPUTE K = J + 4
               MOVE COND-TEXT TO SIGNS (K:12)
           END-IF
           COMPUTE I = SEGS + 1
           IF I <= MAX-SEGS
               MOVE STEP-COUNT TO SEG-GANTRY (I)
           END-IF.

       PIT-PIECE.
           MOVE 30 TO P-ENTER P-LEAVE
           MOVE 110 TO P-HOLD
           MOVE 0 TO P-CURVE P-HILL P-TUNNEL
           MOVE 1 TO P-PIT
           PERFORM LAY-PIECE
           MOVE 0 TO P-PIT.

       LAY-PIECE.
           MOVE LAST-Y TO START-Y
           COMPUTE TOTAL = P-ENTER + P-HOLD + P-LEAVE
           PERFORM VARYING PIECE-AT FROM 1 BY 1
                   UNTIL PIECE-AT > TOTAL OR SEGS >= MAX-SEGS
               ADD 1 TO SEGS
               MOVE STEP-COUNT TO SEG-STEP (SEGS)
               MOVE 0 TO SEG-HAZ (SEGS)
               MOVE 0 TO SEG-PROP (SEGS)
               EVALUATE TRUE
                   WHEN PIECE-AT <= P-ENTER
                       COMPUTE EASE = PIECE-AT / P-ENTER
                       COMPUTE SEG-CURVE (SEGS) = P-CURVE * EASE * EASE
                       MOVE EASE TO SEG-PIT (SEGS)
                   WHEN PIECE-AT > P-ENTER + P-HOLD
                       COMPUTE EASE = (TOTAL - PIECE-AT) / P-LEAVE
                       COMPUTE SEG-CURVE (SEGS) = P-CURVE
                               * (1 - (1 - EASE) * (1 - EASE))
                       MOVE EASE TO SEG-PIT (SEGS)
                   WHEN OTHER
                       MOVE P-CURVE TO SEG-CURVE (SEGS)
                       MOVE 1 TO SEG-PIT (SEGS)
               END-EVALUATE
               COMPUTE SEG-PIT (SEGS) = SEG-PIT (SEGS) * P-PIT
               MOVE P-TUNNEL TO SEG-TUNNEL (SEGS)
               COMPUTE EASE = PIECE-AT / TOTAL
               COMPUTE LAST-Y = START-Y + P-HILL
                       * (0.5 - FUNCTION COS(EASE * 3.14159265) / 2)
               MOVE LAST-Y TO SEG-Y (SEGS)
      *        Racks along the floor, a few to a segment.
               MOVE SEGS TO HASH-IN
               MOVE 1 TO HASH-K
               PERFORM DICE
               IF P-TUNNEL = 0 AND P-PIT = 0
                   EVALUATE TRUE
                       WHEN HASH < 0.50
                           MOVE 1 TO SEG-PROP (SEGS)
                       WHEN HASH < 0.62
                           MOVE 2 TO SEG-PROP (SEGS)
                       WHEN HASH < 0.70
                           MOVE 3 TO SEG-PROP (SEGS)
                       WHEN HASH < 0.78
                           MOVE 4 TO SEG-PROP (SEGS)
                   END-EVALUATE
               END-IF
               IF P-PIT > 0 AND FUNCTION MOD(SEGS, 6) = 0
                   MOVE 5 TO SEG-PROP (SEGS)
               END-IF
           END-PERFORM.

      *    A hash of HASH-IN and HASH-K, from 0 to 1.
       DICE.
           COMPUTE HASH = FUNCTION FRACTION-PART(FUNCTION ABS(
                   FUNCTION SIN(HASH-IN * 12.9898 + HASH-K * 78.233)
                   * 43758.5453)).

      *----------------------------------------------------------------
      * ABENDs on the road. None near the start, the pits or the end.
      * 1 is S0C7, a pool of bad data. 2 is S0C4, a wall of storage
      * you may not touch. 3 is B37, the lane closed: out of space.
      *----------------------------------------------------------------
       PLACE-HAZARDS.
           MOVE 0 TO LAST-HAZ
           PERFORM VARYING S FROM 90 BY 1 UNTIL S > FINISH-SEG - 40
               MOVE SEG-STEP (S) TO STEP-NO
               MOVE S TO HASH-IN
               MOVE 2 TO HASH-K
               PERFORM DICE
               IF STEP-KIND (STEP-NO) = 1 AND S - LAST-HAZ > 14
                  AND SEG-GANTRY (S) = 0
                  AND HASH < HAZARD-RATE
                           * (0.05 + 0.04 * SEG-TUNNEL (S))
                   MOVE S TO LAST-HAZ
                   MOVE 3 TO HASH-K
                   PERFORM DICE
                   COMPUTE LANE-NO = FUNCTION INTEGER(HASH * 2.999)
                   MOVE 4 TO HASH-K
                   PERFORM DICE
                   EVALUATE TRUE
                       WHEN HASH < 0.55
                           MOVE 1 TO SEG-HAZ (S)
                       WHEN HASH < 0.82
                           MOVE 2 TO SEG-HAZ (S)
                       WHEN OTHER
                           MOVE 3 TO SEG-HAZ (S)
                   END-EVALUATE
                   COMPUTE SEG-HAZ-X (S) = (LANE-NO - 1) * 0.667
      *            Out of space closes the lane for a while.
                   IF SEG-HAZ (S) = 3
                       PERFORM VARYING K FROM 1 BY 1 UNTIL K > 10
                           COMPUTE I = S + K * 2
                           MOVE 3 TO SEG-HAZ (I)
                           MOVE SEG-HAZ-X (S) TO SEG-HAZ-X (I)
                       END-PERFORM
                       COMPUTE LAST-HAZ = S + 20
                   END-IF
               END-IF
           END-PERFORM.

      *----------------------------------------------------------------
      * A new night: you at the reader, the others queued ahead.
      *----------------------------------------------------------------
       NEW-RACE.
           COMPUTE PLAYER-Z = SEG-LEN * 6
           MOVE 0 TO PLAYER-X SPEED STEER-NOW CPU-USED RC RC-WORST
           MOVE 0 TO RACE-CLOCK PENALTY OVERTAKES NEAR-MISSES SHAKE
           MOVE 0 TO SPIN HIT-STOP SCRAPE HIT-SEG PIT-DONE PIT-TICK
           MOVE 0 TO BYPASS-SAID FLASH-AMT ENGINE-DEAD RESULT
           MOVE 0 TO BOOSTING BOOST-FX WOBBLE BIG-WORD
           MOVE 0.35 TO BOOST-TANK
           MOVE 9 TO MSG-AGE BIG-AGE
           MOVE 0 TO STEERING PEDAL STOPPING PRESSING
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > 40
               MOVE I TO HASH-IN
               MOVE 5 TO HASH-K
               PERFORM DICE
               COMPUTE JOB-Z (I) = SEG-LEN * (14 + I * 34 + HASH * 20)
               COMPUTE LANE-NO = FUNCTION MOD(I * 7, 3)
               COMPUTE JOB-X (I) = (LANE-NO - 1) * 0.62
               MOVE JOB-X (I) TO JOB-AIM (I)
               MOVE 6 TO HASH-K
               PERFORM DICE
               COMPUTE JOB-SPEED (I) = KMH * (95 + HASH * 115)
               MOVE 1 TO JOB-AHEAD (I)
               MOVE 0 TO JOB-BUMP (I)
           END-PERFORM
           COMPUTE PLACE-NOW = JOB-COUNT + 1.

       COUNT-DOWN.
           COMPUTE J = FUNCTION INTEGER(COUNTDOWN)
           COMPUTE COUNTDOWN = COUNTDOWN - DT
           COMPUTE K = FUNCTION INTEGER(COUNTDOWN)
           IF K NOT = J AND K >= 1
               MOVE 1 TO SFX-BEEP
               MOVE 0 TO BIG-AGE
           END-IF
           COMPUTE SPEED = 0
           COMPUTE STEER-NOW = STEER-NOW * 0.9
           IF COUNTDOWN <= 1
               MOVE 2 TO GAME-MODE
               MOVE 1 TO SFX-GO
               MOVE 0 TO BIG-AGE
               MOVE 1 TO BIG-WORD
               MOVE "SUBMITTED. OVERTAKE THE QUEUE" TO MSG-NEW
               MOVE "FINISH BEFORE THE ONLINE DAY" TO SUB-NEW
               PERFORM SAY
           END-IF.

      *----------------------------------------------------------------
      * The robot drives when you don't: the title, and after the end.
      *----------------------------------------------------------------
       ROBOT.
           COMPUTE PLAYER-SEG = FUNCTION INTEGER(PLAYER-Z / SEG-LEN)
           MOVE 0 TO AIM
           MOVE 9 TO BEST
           PERFORM VARYING LANE-NO FROM 0 BY 1 UNTIL LANE-NO > 2
               COMPUTE OX = (LANE-NO - 1) * 0.62
               MOVE 0 TO WORST
               PERFORM VARYING K FROM 1 BY 1 UNTIL K > 26
                   COMPUTE S = PLAYER-SEG + K
                   IF S <= SEGS AND SEG-HAZ (S) > 0
                      AND FUNCTION ABS(SEG-HAZ-X (S) - OX) < 0.55
                       COMPUTE WORST = WORST + 8
                   END-IF
               END-PERFORM
               PERFORM VARYING I FROM 1 BY 1 UNTIL I > JOB-COUNT
                   COMPUTE GAP = JOB-Z (I) - PLAYER-Z
                   IF GAP > -500 AND GAP < SEG-LEN * 30
                      AND FUNCTION ABS(JOB-X (I) - OX) < 0.6
                       COMPUTE WORST = WORST + 3 - GAP / SEG-LEN * 0.09
                   END-IF
               END-PERFORM
               COMPUTE WORST = WORST + FUNCTION ABS(OX - PLAYER-X)
                       * 0.3
               IF WORST < BEST
                   MOVE WORST TO BEST
                   MOVE OX TO AIM
               END-IF
           END-PERFORM
           IF SEG-PIT (PLAYER-SEG) > 0.3 AND CPU-USED > CPU-LIMIT * 0.3
               MOVE 1.35 TO AIM
           END-IF
           COMPUTE STEERING = FUNCTION MAX(-1, FUNCTION MIN(1,
                   (AIM - PLAYER-X) * 3
                   + SEG-CURVE (PLAYER-SEG) * SPEED / MAX-U * 0.4))
           MOVE 1 TO PEDAL
           MOVE 0 TO STOPPING PRESSING
      *    Something right ahead: lift and brake.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > JOB-COUNT
               COMPUTE GAP = JOB-Z (I) - PLAYER-Z
               IF GAP > 0 AND GAP < SEG-LEN * 2 + SPEED * 0.25
                  AND FUNCTION ABS(JOB-X (I) - PLAYER-X) < 0.62
                  AND SPEED > JOB-SPEED (I) * JOB-PACE
                   MOVE 0 TO PEDAL
                   MOVE 1 TO STOPPING
               END-IF
           END-PERFORM
           IF SEG-PIT (PLAYER-SEG) > 0.3 AND PLAYER-X > 1
              AND SPEED > PIT-LIMIT * KMH * 0.9
               MOVE 0 TO PEDAL
               MOVE 1 TO STOPPING
           END-IF
           IF BOOST-TANK > 0.6
               MOVE 1 TO PRESSING
           END-IF.

      *----------------------------------------------------------------
      * Driving: the pedals, the bends pulling you out, the floor
      * off the road, the walls of a tunnel.
      *----------------------------------------------------------------
       DRIVE.
           COMPUTE PLAYER-SEG = FUNCTION INTEGER(PLAYER-Z / SEG-LEN)
           COMPUTE PLAYER-SEG = FUNCTION MAX(1,
                   FUNCTION MIN(SEGS - VIEW - 2, PLAYER-SEG))
           COMPUTE TOP-NOW = MAX-U * (1 - 0.3 * FUNCTION MIN(RC, MAX-RC)
                   / MAX-RC)
           COMPUTE STEER-NOW = STEER-NOW + (STEERING - STEER-NOW)
                   * FUNCTION MIN(1, DT * 9)
           MOVE 0 TO BOOSTING
           IF PRESSING > 0 AND BOOST-TANK > 0 AND ENGINE-DEAD = 0
               MOVE 1 TO BOOSTING
               COMPUTE BOOST-TANK = FUNCTION MAX(0, BOOST-TANK - DT
                       * 0.3)
               COMPUTE TOP-NOW = TOP-NOW * BOOST-KICK
           END-IF
           COMPUTE BOOST-FX = BOOST-FX + (BOOSTING - BOOST-FX)
                   * FUNCTION MIN(1, DT * 5)
           COMPUTE PCT = SPEED / MAX-U
           IF ENGINE-DEAD > 0
               MOVE 0 TO PEDAL
           END-IF
           IF PEDAL > 0
               COMPUTE SPEED = SPEED + PICKUP * KMH * DT * PEDAL
                       * (1.15 - 0.75 * SPEED / TOP-NOW)
                       * (1 + BOOSTING * 1.2)
           ELSE
               COMPUTE SPEED = SPEED - PICKUP * KMH * DT * 0.3
           END-IF
           IF STOPPING > 0
               COMPUTE SPEED = SPEED - BRAKES * KMH * DT * STOPPING
           END-IF
           IF SPEED > TOP-NOW
               COMPUTE SPEED = SPEED - (SPEED - TOP-NOW)
                       * FUNCTION MIN(1, DT * 1.5)
           END-IF
      *    The pit lane is road too, while it's open.
           COMPUTE EDGE = 1 + 0.85 * SEG-PIT (PLAYER-SEG)
           MOVE 0 TO SFX-RUMBLE
           IF PLAYER-X > EDGE OR PLAYER-X < -1
               MOVE 1 TO SFX-RUMBLE
               IF SPEED > MAX-U * 0.32
                   COMPUTE SPEED = SPEED - (SPEED - MAX-U * 0.32)
                           * FUNCTION MIN(1, DT * 2.2)
               END-IF
               COMPUTE SHAKE = FUNCTION MAX(SHAKE, 0.25 * PCT)
               IF FUNCTION MOD(WALL-CLOCK * 30, 1) < 0.5 AND PCT > 0.1
                   MOVE 1 TO SPAWN-N
                   MOVE 3 TO SPAWN-KIND
                   COMPUTE SPAWN-X = SCREEN-W / 2 + (STEER-NOW * 0.2
                           + 0.25 * FUNCTION SIGN(PLAYER-X))
                           * SCREEN-H
                   COMPUTE SPAWN-Y = SCREEN-H * 0.06
                   MOVE 0.6 TO SPAWN-POWER
                   PERFORM SPAWN
               END-IF
           END-IF
           COMPUTE SPEED = FUNCTION MAX(0, SPEED)
           COMPUTE PCT = SPEED / MAX-U
           COMPUTE PLAYER-X = PLAYER-X + STEER-NOW * DT * 2.3 * GRIP
                   * FUNCTION MIN(1, PCT * 1.8)
                   / (1 + SPIN * 2)
           COMPUTE PLAYER-X = PLAYER-X - DT * 2 * PCT * PCT
                   * SEG-CURVE (PLAYER-SEG) * 0.3 / GRIP
      *    A data exception spins you; you fight it back.
           IF SPIN > 0
               COMPUTE WOBBLE = FUNCTION SIN(WALL-CLOCK * 23) * SPIN
               COMPUTE PLAYER-X = PLAYER-X + WOBBLE * DT * 1.6
               COMPUTE SPIN = FUNCTION MAX(0, SPIN - DT * 1.1)
           ELSE
               MOVE 0 TO WOBBLE
           END-IF
           IF SEG-TUNNEL (PLAYER-SEG) > 0.5
               IF FUNCTION ABS(PLAYER-X) > TUNNEL-W - 0.32
                   COMPUTE PLAYER-X = FUNCTION SIGN(PLAYER-X)
                           * (TUNNEL-W - 0.32)
                   PERFORM SCRAPE-WALL
               END-IF
           ELSE
               IF FUNCTION ABS(PLAYER-X) > 2.8
                   COMPUTE PLAYER-X = FUNCTION SIGN(PLAYER-X) * 2.8
                   PERFORM SCRAPE-WALL
               END-IF
           END-IF
           IF GAME-MODE = 2
               COMPUTE CPU-USED = CPU-USED + DT * (0.15 + 0.85 * PEDAL
                       * PCT) * (1 + BOOSTING)
               IF CPU-USED >= CPU-LIMIT AND ENGINE-DEAD = 0
                   MOVE 1 TO ENGINE-DEAD
                   MOVE 1 TO SFX-ABEND
                   MOVE "S322 CPU TIME EXCEEDED" TO MSG-NEW
                   MOVE "THE JOB COASTS. FIND A PIT" TO SUB-NEW
                   PERFORM SAY
               END-IF
           END-IF
           COMPUTE PLAYER-Z = PLAYER-Z + SPEED * DT.

       SCRAPE-WALL.
           COMPUTE SPEED = SPEED * (1 - FUNCTION MIN(0.5, DT * 2))
           COMPUTE SHAKE = FUNCTION MAX(SHAKE, 0.5)
           IF GAME-MODE = 2
               COMPUTE SCRAPE = SCRAPE + DT
               IF SCRAPE > 0.45
                   MOVE 0 TO SCRAPE
                   ADD 1 TO RC
                   MOVE 1 TO SFX-HIT
               END-IF
           END-IF
           MOVE 2 TO SPAWN-N
           MOVE 1 TO SPAWN-KIND
           COMPUTE SPAWN-X = SCREEN-W / 2 + FUNCTION SIGN(PLAYER-X)
                   * SCREEN-H * 0.3
           COMPUTE SPAWN-Y = SCREEN-H * 0.12
           MOVE 1 TO SPAWN-POWER
           PERFORM SPAWN.

      *----------------------------------------------------------------
      * The others: each keeps to a lane, and moves over for ABENDs.
      *----------------------------------------------------------------
       MOVE-JOBS.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > JOB-COUNT
               COMPUTE S = FUNCTION INTEGER(JOB-Z (I) / SEG-LEN)
               IF S > 0 AND S < SEGS - 30
                   PERFORM VARYING K FROM 2 BY 1 UNTIL K > 10
                       COMPUTE J = S + K
                       IF SEG-HAZ (J) > 0 AND FUNCTION ABS(
                          SEG-HAZ-X (J) - JOB-AIM (I)) < 0.5
                           IF JOB-AIM (I) > 0.3
                               MOVE 0 TO JOB-AIM (I)
                           ELSE
                               COMPUTE JOB-AIM (I) = FUNCTION MIN(0.62,
                                       JOB-AIM (I) + 0.62)
                           END-IF
                       END-IF
                   END-PERFORM
                   COMPUTE JOB-X (I) = JOB-X (I) + (JOB-AIM (I)
                           - JOB-X (I)) * FUNCTION MIN(1, DT * 1.6)
                   COMPUTE JOB-Z (I) = JOB-Z (I) + JOB-SPEED (I)
                           * JOB-PACE * DT * (1 - FUNCTION MIN(0.3,
                           FUNCTION ABS(SEG-CURVE (S)) * 0.05))
                           * (1 - JOB-BUMP (I) * 0.5)
                   COMPUTE JOB-BUMP (I) = FUNCTION MAX(0, JOB-BUMP (I)
                           - DT)
               END-IF
           END-PERFORM.

       COUNT-PLACES.
           MOVE 1 TO PLACE-NOW
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > JOB-COUNT
               IF JOB-Z (I) > PLAYER-Z
                   ADD 1 TO PLACE-NOW
               END-IF
           END-PERFORM.

      *----------------------------------------------------------------
      * What you run into: the others, and the ABENDs.
      *----------------------------------------------------------------
       COLLIDE.
           COMPUTE PCT = SPEED / MAX-U
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > JOB-COUNT
               COMPUTE GAP = JOB-Z (I) - PLAYER-Z
               COMPUTE SIDE = FUNCTION ABS(JOB-X (I) - PLAYER-X)
               IF GAP > -60 AND GAP < 420 AND SIDE < 0.56
                  AND SPEED > JOB-SPEED (I) * JOB-PACE
                   COMPUTE SPEED = JOB-SPEED (I) * JOB-PACE * 0.8
                   COMPUTE PLAYER-Z = JOB-Z (I) - 430
                   COMPUTE PLAYER-X = PLAYER-X + FUNCTION SIGN(PLAYER-X
                           - JOB-X (I) + 0.001) * 0.18
                   MOVE 1 TO JOB-BUMP (I)
                   ADD 2 TO RC
                   MOVE 1 TO SFX-CRASH
                   MOVE 1 TO SHAKE
                   MOVE 0.07 TO HIT-STOP
                   MOVE 0.55 TO FLASH-AMT
                   MOVE 1 TO FLASH-R
                   MOVE 0.55 TO FLASH-G
                   MOVE 0.1 TO FLASH-B
                   COMPUTE J = (I - 1) * 8 + 1
                   MOVE "REAR-ENDED" TO MSG-NEW
                   MOVE LABELS (J:8) TO MSG-NEW (12:8)
                   MOVE "RC +2" TO SUB-NEW
                   PERFORM SAY
                   MOVE 10 TO SPAWN-N
                   MOVE 1 TO SPAWN-KIND
                   COMPUTE SPAWN-X = SCREEN-W / 2
                   COMPUTE SPAWN-Y = SCREEN-H * 0.25
                   MOVE 1.4 TO SPAWN-POWER
                   PERFORM SPAWN
               END-IF
      *        Passed: was ahead, now behind.
               IF JOB-AHEAD (I) > 0 AND GAP < -60
                   MOVE 0 TO JOB-AHEAD (I)
                   ADD 1 TO OVERTAKES
                   MOVE 1 TO SFX-PASS
                   COMPUTE BOOST-TANK = FUNCTION MIN(1, BOOST-TANK
                           + 0.06)
                   IF SIDE < 0.95 AND PCT > 0.5
                       ADD 1 TO NEAR-MISSES
                       MOVE 1 TO SFX-NEAR
                       COMPUTE BOOST-TANK = FUNCTION MIN(1, BOOST-TANK
                               + 0.12)
                       MOVE "NEAR MISS  +BOOST" TO SUB-NEW
                   ELSE
                       MOVE "+BOOST" TO SUB-NEW
                   END-IF
                   COMPUTE POS-A = PLACE-NOW - 1
                   COMPUTE POS-B = JOB-COUNT + 1
                   COMPUTE J = (I - 1) * 8 + 1
                   MOVE "PASSED" TO MSG-NEW
                   MOVE LABELS (J:8) TO MSG-NEW (8:8)
                   MOVE POS-TEXT TO MSG-NEW (18:5)
                   PERFORM SAY
               END-IF
               IF GAP > 0
                   MOVE 1 TO JOB-AHEAD (I)
               END-IF
           END-PERFORM
           COMPUTE PLAYER-SEG = FUNCTION INTEGER(PLAYER-Z / SEG-LEN)
           PERFORM VARYING S FROM PLAYER-SEG BY 1
                   UNTIL S > PLAYER-SEG + 2
               IF SEG-HAZ (S) > 0 AND S NOT = HIT-SEG
                  AND FUNCTION ABS(SEG-HAZ-X (S) - PLAYER-X) < 0.5
                  AND S * SEG-LEN - PLAYER-Z < 300
                   MOVE S TO HIT-SEG
                   PERFORM HIT-HAZARD
               END-IF
           END-PERFORM
           IF RC > RC-WORST
               MOVE RC TO RC-WORST
           END-IF
           IF RC >= MAX-RC
               PERFORM ABEND-RESTART
           END-IF.

       HIT-HAZARD.
           COMPUTE SPAWN-X = SCREEN-W / 2
           COMPUTE SPAWN-Y = SCREEN-H * 0.18
           EVALUATE SEG-HAZ (S)
               WHEN 1
                   COMPUTE SPEED = SPEED * 0.6
                   MOVE 1 TO SPIN
                   ADD 4 TO RC
                   MOVE 0.08 TO HIT-STOP
                   MOVE 0.7 TO SHAKE
                   MOVE 0.6 TO FLASH-AMT
                   MOVE 0.2 TO FLASH-R
                   MOVE 1 TO FLASH-G
                   MOVE 0.4 TO FLASH-B
                   MOVE "S0C7 DATA EXCEPTION" TO MSG-NEW
                   MOVE "BAD PACKED DECIMAL  RC +4" TO SUB-NEW
                   MOVE 26 TO SPAWN-N
                   MOVE 2 TO SPAWN-KIND
                   MOVE 1.3 TO SPAWN-POWER
                   MOVE 1 TO SFX-HIT
               WHEN 2
                   COMPUTE SPEED = SPEED * 0.3
                   ADD 8 TO RC
                   MOVE 0.16 TO HIT-STOP
                   MOVE 1.6 TO SHAKE
                   MOVE 0.85 TO FLASH-AMT
                   MOVE 1 TO FLASH-R
                   MOVE 0.15 TO FLASH-G
                   MOVE 0.1 TO FLASH-B
                   MOVE -2 TO SEG-HAZ (S)
                   MOVE "S0C4 PROTECTION EXCEPTION" TO MSG-NEW
                   MOVE "STORAGE KEY MISMATCH  RC +8" TO SUB-NEW
                   MOVE 34 TO SPAWN-N
                   MOVE 1 TO SPAWN-KIND
                   MOVE 2 TO SPAWN-POWER
                   MOVE 1 TO SFX-CRASH
               WHEN OTHER
                   COMPUTE SPEED = SPEED * 0.85
                   ADD 1 TO RC
                   MOVE 0.35 TO SHAKE
                   MOVE -3 TO SEG-HAZ (S)
                   MOVE "B37 OUT OF SPACE" TO MSG-NEW
                   MOVE "LANE CLOSED  RC +1" TO SUB-NEW
                   MOVE 8 TO SPAWN-N
                   MOVE 4 TO SPAWN-KIND
                   MOVE 1 TO SPAWN-POWER
                   MOVE 1 TO SFX-HIT
           END-EVALUATE
           PERFORM SAY
           PERFORM SPAWN.

       ABEND-RESTART.
           MOVE 1 TO SFX-ABEND
           MOVE 0 TO SPEED
           MOVE 0 TO PLAYER-X
           MOVE 0 TO SPIN
           COMPUTE RC = FUNCTION INTEGER(MAX-RC / 2)
           ADD 12 TO PENALTY
           MOVE 0.3 TO HIT-STOP
           MOVE 2 TO SHAKE
           MOVE 1 TO FLASH-AMT
           MOVE 1 TO FLASH-R FLASH-G FLASH-B
           MOVE "ABEND U0016  CHECKPOINT RESTART" TO MSG-NEW
           MOVE "12 MINUTES LOST" TO SUB-NEW
           MOVE 0 TO BIG-AGE
           MOVE 2 TO BIG-WORD
           PERFORM SAY.

      *----------------------------------------------------------------
      * The pits. COND=(n,LT) bypasses the step when n is less than
      * your return code, so a battered job gets no service.
      *----------------------------------------------------------------
       PIT-LANE.
           COMPUTE PLAYER-SEG = FUNCTION INTEGER(PLAYER-Z / SEG-LEN)
           MOVE SEG-STEP (PLAYER-SEG) TO STEP-NO
           MOVE 0 TO PIT-FX
           IF STEP-KIND (STEP-NO) NOT = 2
               MOVE 0 TO BYPASS-SAID
           END-IF
           IF STEP-KIND (STEP-NO) = 2 AND SEG-PIT (PLAYER-SEG) > 0.9
              AND PLAYER-X > 1.08
               MOVE 0 TO BYPASS
               IF STEP-COND (STEP-NO) < RC
                   MOVE 1 TO BYPASS
               END-IF
               MOVE STEP-COND (STEP-NO) TO COND-SHOW
               MOVE RC TO RC-SHOW
               EVALUATE TRUE
                   WHEN BYPASS = 1
                       IF BYPASS-SAID = 0
                           MOVE 1 TO BYPASS-SAID
                           MOVE 1 TO SFX-ABEND
                           MOVE STEP-NAME (STEP-NO) TO MSG-NEW
                           MOVE "BYPASSED" TO MSG-NEW (7:8)
                           MOVE COND-TEXT TO SUB-NEW
                           MOVE RC-TEXT TO SUB-NEW (15:5)
                           PERFORM SAY
                       END-IF
                   WHEN SPEED > PIT-LIMIT * KMH
                       IF MSG-AGE > 1
                           MOVE PIT-LIMIT TO NUM-3
                           MOVE "PIT LIMIT" TO MSG-NEW
                           MOVE NUM-TEXT TO MSG-NEW (11:3)
                           MOVE "KM/H" TO MSG-NEW (15:4)
                           MOVE "BRAKE FOR SERVICE" TO SUB-NEW
                           PERFORM SAY
                       END-IF
                   WHEN OTHER
                       MOVE 1 TO PIT-FX
                       COMPUTE CPU-USED = FUNCTION MAX(0, CPU-USED
                               - DT * CPU-LIMIT * 0.5)
                       COMPUTE BOOST-TANK = FUNCTION MIN(1, BOOST-TANK
                               + DT * 0.25)
                       MOVE 0 TO ENGINE-DEAD
                       COMPUTE PIT-TICK = PIT-TICK + DT
                       IF PIT-TICK > 0.22
                           MOVE 0 TO PIT-TICK
                           MOVE 1 TO SFX-PIT
                           IF RC > 0
                               SUBTRACT 1 FROM RC
                           END-IF
                           MOVE RC TO RC-SHOW
                           MOVE STEP-NAME (STEP-NO) TO MSG-NEW
                           MOVE "RUNNING" TO MSG-NEW (7:7)
                           MOVE "CPU REFILL" TO SUB-NEW
                           MOVE RC-TEXT TO SUB-NEW (13:5)
                           PERFORM SAY
                           MOVE 0.5 TO MSG-AGE
                       END-IF
               END-EVALUATE
           END-IF.

      *----------------------------------------------------------------
      * The window: from 01:00 to the online day at 06:00.
      *----------------------------------------------------------------
       KEEP-TIME.
           COMPUTE RACE-CLOCK = RACE-CLOCK + DT
           IF PLAYER-Z >= FINISH-SEG * SEG-LEN
               MOVE 3 TO GAME-MODE
               MOVE 1 TO RESULT
               MOVE 1 TO SFX-END
               MOVE 0 TO BIG-AGE
               COMPUTE POS-A = PLACE-NOW
               COMPUTE POS-B = JOB-COUNT + 1
               MOVE RC-WORST TO RC-SHOW
               MOVE "ENDED" TO MSG-NEW
               MOVE RC-TEXT TO MSG-NEW (7:5)
               MOVE "PLACE" TO MSG-NEW (14:5)
               MOVE POS-TEXT TO MSG-NEW (20:5)
               COMPUTE MINUTES = (WINDOW-SECONDS - RACE-CLOCK
                       - PENALTY) / WINDOW-SECONDS * 300
               MOVE MINUTES TO NUM-3
               MOVE NUM-TEXT TO SUB-NEW (1:3)
               MOVE "MINUTES TO SPARE" TO SUB-NEW (5:16)
               PERFORM SAY
           END-IF
           IF GAME-MODE = 2 AND (RACE-CLOCK + PENALTY >= WINDOW-SECONDS
              OR (ENGINE-DEAD > 0 AND SPEED < 30))
               MOVE 4 TO GAME-MODE
               MOVE 1 TO SFX-ABEND
               MOVE 0 TO BIG-AGE
               IF ENGINE-DEAD > 0
                   MOVE 2 TO RESULT
                   MOVE "S322 JOB CANCELLED: NO CPU" TO MSG-NEW
               ELSE
                   MOVE 3 TO RESULT
                   MOVE "S222 CANCELLED: ONLINE DAY" TO MSG-NEW
               END-IF
               MOVE "PRESS ENTER TO RESUBMIT" TO SUB-NEW
               PERFORM SAY
           END-IF.

       SAY.
           MOVE MSG-NEW TO HUD-MSG
           MOVE SUB-NEW TO HUD-SUB
           MOVE SPACES TO MSG-NEW SUB-NEW
           MOVE 0 TO MSG-AGE.

      *----------------------------------------------------------------
      * Particles live on the screen, fall and fade.
      *----------------------------------------------------------------
       SPAWN.
           PERFORM VARYING K FROM 1 BY 1 UNTIL K > SPAWN-N
               COMPUTE HASH-IN = PART-NEXT + WALL-CLOCK * 61 + K
               MOVE 7 TO HASH-K
               PERFORM DICE
               MOVE SPAWN-X TO PART-X (PART-NEXT)
               MOVE SPAWN-Y TO PART-Y (PART-NEXT)
               COMPUTE PART-VX (PART-NEXT) = (HASH - 0.5) * SCREEN-H
                       * 1.6 * SPAWN-POWER
               MOVE 8 TO HASH-K
               PERFORM DICE
               COMPUTE PART-VY (PART-NEXT) = (0.2 + HASH) * SCREEN-H
                       * 0.9 * SPAWN-POWER
               MOVE SPAWN-KIND TO PART-KIND (PART-NEXT)
               COMPUTE PART-LIFE (PART-NEXT) = 0.5 + HASH * 0.7
               MOVE 9 TO HASH-K
               PERFORM DICE
               MOVE HASH TO PART-SEED (PART-NEXT)
               ADD 1 TO PART-NEXT
               IF PART-NEXT > MAX-PARTS
                   MOVE 1 TO PART-NEXT
               END-IF
           END-PERFORM.

       MOVE-PARTS.
           PERFORM VARYING K FROM 1 BY 1 UNTIL K > MAX-PARTS
               IF PART-LIFE (K) > 0
                   COMPUTE PART-LIFE (K) = PART-LIFE (K) - DT
                   COMPUTE PART-X (K) = PART-X (K) + PART-VX (K) * DT
                   COMPUTE PART-Y (K) = PART-Y (K) + PART-VY (K) * DT
                   COMPUTE PART-VY (K) = PART-VY (K) - SCREEN-H * 2.2
                           * DT
                   IF PART-KIND (K) = 3
                       COMPUTE PART-VY (K) = PART-VY (K) + SCREEN-H
                               * 1.6 * DT
                   END-IF
                   IF PART-Y (K) < 0
                       COMPUTE PART-VY (K) = 0 - PART-VY (K) * 0.4
                       MOVE 0 TO PART-Y (K)
                   END-IF
               END-IF
           END-PERFORM
           IF BOOSTING > 0
               MOVE 1 TO SPAWN-N
               MOVE 5 TO SPAWN-KIND
               COMPUTE SPAWN-X = SCREEN-W / 2 + STEER-NOW * SCREEN-H
                       * 0.05
               COMPUTE SPAWN-Y = SCREEN-H * 0.09
               MOVE 0.25 TO SPAWN-POWER
               PERFORM SPAWN
           END-IF.

      *----------------------------------------------------------------
      * The camera: shaken, tilted into bends, wider when you boost.
      *----------------------------------------------------------------
       CAMERA.
           COMPUTE PCT = SPEED / MAX-U
           COMPUTE SHAKE = SHAKE * FUNCTION EXP(0 - DT * 5)
           COMPUTE FLASH-AMT = FLASH-AMT * FUNCTION EXP(0 - DT * 4)
           COMPUTE MSG-AGE = MSG-AGE + DT
           COMPUTE BIG-AGE = BIG-AGE + DT
           COMPUTE PLAYER-SEG = FUNCTION INTEGER(PLAYER-Z / SEG-LEN)
           MOVE SEG-CURVE (PLAYER-SEG) TO CURVE-NOW
           COMPUTE SKY-SHIFT = SKY-SHIFT + CURVE-NOW * PCT * DT * 0.05
           MOVE SKY-SHIFT TO SKY-X
           COMPUTE SPEED-FX = FUNCTION MAX(0, PCT - 0.35) / 0.65
           MOVE BOOST-FX TO BOOST-GLOW
           COMPUTE HASH-IN = WALL-CLOCK * 97 + PLAYER-Z * 0.01
           MOVE 10 TO HASH-K
           PERFORM DICE
           COMPUTE SHAKE-X = (HASH - 0.5) * SCREEN-H * (0.03 * SHAKE
                   + 0.004 * PCT * PCT + 0.004 * BOOST-FX)
           MOVE 11 TO HASH-K
           PERFORM DICE
           COMPUTE SHAKE-Y = (HASH - 0.5) * SCREEN-H * (0.03 * SHAKE
                   + 0.004 * PCT * PCT + 0.004 * BOOST-FX)
           COMPUTE ROLL = 0 - STEER-NOW * 0.03 * PCT
                   - CURVE-NOW * PCT * 0.012 + WOBBLE * 0.05
           MOVE FLASH-AMT TO FLASH-NOW
           MOVE FLASH-R TO FLASH-RED
           MOVE FLASH-G TO FLASH-GREEN
           MOVE FLASH-B TO FLASH-BLUE
           COMPUTE DAWN = FUNCTION MIN(1, FUNCTION MAX(0,
                   (RACE-CLOCK + PENALTY) / WINDOW-SECONDS))
           COMPUTE MSG-POP = MSG-AGE
           COMPUTE BIG-POP = BIG-AGE
           MOVE GAME-MODE TO SHOW-MODE
           COMPUTE CPU-LEFT = FUNCTION MAX(0, 1 - CPU-USED / CPU-LIMIT)
           COMPUTE WINDOW-LEFT = 1 - DAWN
           MOVE BOOST-TANK TO BOOST-LEFT
           COMPUTE RC-LEFT = FUNCTION MAX(0, 1 - RC / MAX-RC)
           COMPUTE KMH-NOW = SPEED / KMH
           MOVE WALL-CLOCK TO SCREEN-CLOCK
      *    The faster you go, the wider you see.
           COMPUTE CAM-DEPTH = CAM-D * (1 - 0.10 * PCT
                   - 0.16 * BOOST-FX).

      *----------------------------------------------------------------
      * Every segment in view, near to far, and the rows of screen it
      * covers that nothing nearer covered: a hill hides what's behind.
      *----------------------------------------------------------------
       PROJECT.
           COMPUTE ROW-COUNT = FUNCTION MIN(MAX-ROWS, SCREEN-H)
           COMPUTE HALF-W = SCREEN-W / 2
           COMPUTE HALF-H = SCREEN-H / 2
           MOVE HALF-H TO F
           MOVE HALF-H TO HORIZON-Y
           PERFORM VARYING R FROM 1 BY 1 UNTIL R > ROW-COUNT
               MOVE -1 TO ROW-W (R)
           END-PERFORM
           COMPUTE CAM-Z = PLAYER-Z - CAM-H * CAM-DEPTH
           COMPUTE BASE-SEG = FUNCTION INTEGER(CAM-Z / SEG-LEN)
           COMPUTE BASE-PCT = CAM-Z / SEG-LEN - BASE-SEG
           COMPUTE PLAYER-SEG = FUNCTION INTEGER(PLAYER-Z / SEG-LEN)
           COMPUTE PLAYER-PCT = PLAYER-Z / SEG-LEN - PLAYER-SEG
           COMPUTE PLAYER-Y = SEG-Y (PLAYER-SEG) + (SEG-Y (PLAYER-SEG
                   + 1) - SEG-Y (PLAYER-SEG)) * PLAYER-PCT
           COMPUTE CAM-Y = PLAYER-Y + CAM-H
           COMPUTE CAM-X = PLAYER-X * ROAD-W
           MOVE 0 TO CX
           COMPUTE DX = 0 - SEG-CURVE (BASE-SEG) * BASE-PCT
           MOVE 0 TO CLIP
           MOVE 0 TO SEEN-COUNT
           MOVE -1 TO ENTRY-ROW EXIT-ROW
           MOVE SEG-TUNNEL (PLAYER-SEG) TO IN-TUNNEL
           MOVE HALF-W TO VANISH-X
           PERFORM VARYING N FROM 0 BY 1 UNTIL N > VIEW
               COMPUTE S = FUNCTION MIN(SEGS - 1, BASE-SEG + N)
               COMPUTE Z1 = S * SEG-LEN - CAM-Z
               COMPUTE Z2 = Z1 + SEG-LEN
               IF Z1 > 1
                   COMPUTE SC1 = CAM-DEPTH / Z1
                   COMPUTE SC2 = CAM-DEPTH / Z2
                   COMPUTE SX1 = HALF-W + SC1 * (CX - CAM-X) * F
                   COMPUTE SX2 = HALF-W + SC2 * (CX + DX - CAM-X) * F
                   COMPUTE SY1 = HALF-H + SC1 * (SEG-Y (S) - CAM-Y) * F
                   COMPUTE SY2 = HALF-H + SC2 * (SEG-Y (S + 1) - CAM-Y)
                           * F
                   COMPUTE SW1 = SC1 * ROAD-W * F
                   COMPUTE SW2 = SC2 * ROAD-W * F
                   ADD 1 TO SEEN-COUNT
                   MOVE SC1 TO SEEN-SCALE (SEEN-COUNT)
                   MOVE SX1 TO SEEN-X (SEEN-COUNT)
                   MOVE SY1 TO SEEN-Y (SEEN-COUNT)
                   MOVE CLIP TO SEEN-CLIP (SEEN-COUNT)
                   MOVE S TO SEEN-SEG (SEEN-COUNT)
                   IF SY2 > CLIP
                       PERFORM FILL-ROWS
                       MOVE SY2 TO CLIP
                       MOVE SX2 TO VANISH-X
                   END-IF
               END-IF
               COMPUTE CX = CX + DX
               COMPUTE DX = DX + SEG-CURVE (S)
           END-PERFORM.

       FILL-ROWS.
           COMPUTE R-FROM = FUNCTION INTEGER(CLIP + 0.999)
           COMPUTE R-TO = FUNCTION MIN(ROW-COUNT - 1,
                   FUNCTION INTEGER(SY2))
           IF SEG-TUNNEL (S) > 0.5 AND IN-TUNNEL < 0.5
              AND ENTRY-ROW < 0
               MOVE R-FROM TO ENTRY-ROW
           END-IF
           IF SEG-TUNNEL (S) < 0.5 AND IN-TUNNEL > 0.5
              AND EXIT-ROW < 0
               MOVE R-FROM TO EXIT-ROW
           END-IF
           PERFORM VARYING R FROM R-FROM BY 1 UNTIL R > R-TO
               COMPUTE T = (R - SY1) / (SY2 - SY1)
               COMPUTE INV = (1 / Z1) * (1 - T) + (1 / Z2) * T
               IF INV < 0.00001
                   MOVE 0.00001 TO INV
               END-IF
               COMPUTE ROW-Z (R + 1) = 1 / INV
               COMPUTE ROW-X (R + 1) = SX1 + (SX2 - SX1) * T
               COMPUTE ROW-W (R + 1) = SW1 + (SW2 - SW1) * T
               COMPUTE ROW-S (R + 1) = CAM-Z + ROW-Z (R + 1)
               COMPUTE ROW-PIT (R + 1) = SEG-PIT (S) * 0.85
               MOVE SEG-TUNNEL (S) TO ROW-TUNNEL (R + 1)
               MOVE SEG-STEP (S) TO ROW-STEP (R + 1)
               MOVE SEG-CURVE (S) TO ROW-CURVE (R + 1)
           END-PERFORM.

      *----------------------------------------------------------------
      * Sprites far to near, so that near ones are drawn on top. Each
      * is clipped where nearer road rose above it.
      *----------------------------------------------------------------
       PLACE-SPRITES.
           MOVE 0 TO SPRITE-COUNT
           PERFORM VARYING N FROM SEEN-COUNT BY -1 UNTIL N < 1
               MOVE SEEN-SEG (N) TO S
               MOVE SEEN-SCALE (N) TO OSC
               MOVE SEEN-X (N) TO OSX
               MOVE SEEN-Y (N) TO OSY
               MOVE SEEN-CLIP (N) TO OCLIP
               COMPUTE OFOG = FUNCTION MIN(1, (N / VIEW) ** 1.5)
               PERFORM SEGMENT-SPRITES
           END-PERFORM
           PERFORM PLAYER-SPRITE
           PERFORM PART-SPRITES
           COMPUTE J = SPRITE-COUNT + 1
           PERFORM VARYING K FROM J BY 1 UNTIL K > MAX-SPRITES
               MOVE 0 TO SPR-W (K)
               MOVE 0 TO SPR-KIND (K)
           END-PERFORM.

       SEGMENT-SPRITES.
      *    Racks, tape drives, coolers and consoles on the floor.
           IF SEG-PROP (S) > 0 AND SEG-PROP (S) < 5
               MOVE S TO HASH-IN
               MOVE 12 TO HASH-K
               PERFORM DICE
               COMPUTE SIDE = 1
               IF HASH < 0.5
                   MOVE -1 TO SIDE
               END-IF
               MOVE 13 TO HASH-K
               PERFORM DICE
               COMPUTE OX = SIDE * (1.45 + HASH * 1.3)
               MOVE HASH TO OSEED
               EVALUATE SEG-PROP (S)
                   WHEN 1
                       MOVE 3 TO OKIND
                       MOVE 900 TO OW
                       MOVE 2100 TO OH
                   WHEN 2
                       MOVE 4 TO OKIND
                       MOVE 1100 TO OW
                       MOVE 1800 TO OH
                   WHEN 3
                       MOVE 17 TO OKIND
                       MOVE 1500 TO OW
                       MOVE 1200 TO OH
                   WHEN OTHER
                       MOVE 18 TO OKIND
                       MOVE 800 TO OW
                       MOVE 1100 TO OH
               END-EVALUATE
               PERFORM ADD-SPRITE
      *        A second rack opposite, for a corridor.
               IF SEG-PROP (S) = 1 AND OSEED > 0.35
                   COMPUTE OX = 0 - SIDE * (1.5 + OSEED * 0.9)
                   PERFORM ADD-SPRITE
               END-IF
           END-IF
      *    The pit wall's service lights.
           IF SEG-PROP (S) = 5
               MOVE 19 TO OKIND
               COMPUTE OX = 1 + 0.85 * SEG-PIT (S) + 0.35
               MOVE 600 TO OW
               MOVE 1500 TO OH
               MOVE 0 TO OSEED
               PERFORM ADD-SPRITE
           END-IF
      *    Lamps every eighth segment, both sides.
           IF FUNCTION MOD(S, 8) = 0 AND SEG-TUNNEL (S) < 0.5
               MOVE 5 TO OKIND
               MOVE 320 TO OW
               MOVE 3400 TO OH
               MOVE 0 TO OSEED
               COMPUTE OX = -1.25
               PERFORM ADD-SPRITE
               COMPUTE OX = 1.25 + 0.85 * SEG-PIT (S)
               PERFORM ADD-SPRITE
           END-IF
      *    The gantry over the first segment of every step.
           IF SEG-GANTRY (S) > 0
               MOVE SEG-GANTRY (S) TO STEP-NO
               EVALUATE STEP-KIND (STEP-NO)
                   WHEN 2
                       IF STEP-COND (STEP-NO) < RC
                           MOVE 8 TO OKIND
                       ELSE
                           MOVE 7 TO OKIND
                       END-IF
                   WHEN 3
                       MOVE 9 TO OKIND
                   WHEN OTHER
                       MOVE 6 TO OKIND
               END-EVALUATE
               COMPUTE OX = 0.425 * SEG-PIT (S + 30)
               COMPUTE OW = ROAD-W * (2.6 + 0.85 * SEG-PIT (S + 30))
               MOVE 2300 TO OH
               COMPUTE OSEED = STEP-NO - 1
               PERFORM ADD-SPRITE
           END-IF
      *    ABENDs.
           IF SEG-HAZ (S) NOT = 0
               MOVE SEG-HAZ-X (S) TO OX
               MOVE S TO OSEED
               EVALUATE SEG-HAZ (S)
                   WHEN 1
                       MOVE 10 TO OKIND
                       MOVE 1250 TO OW
                       MOVE 330 TO OH
                   WHEN 2
                       MOVE 11 TO OKIND
                       MOVE 1250 TO OW
                       MOVE 800 TO OH
                   WHEN -2
                       MOVE 15 TO OKIND
                       MOVE 1500 TO OW
                       MOVE 350 TO OH
                   WHEN 3
                       MOVE 12 TO OKIND
                       MOVE 420 TO OW
                       MOVE 560 TO OH
                   WHEN OTHER
                       MOVE 16 TO OKIND
                       MOVE 420 TO OW
                       MOVE 200 TO OH
               END-EVALUATE
               PERFORM ADD-SPRITE
           END-IF
      *    The other jobs in this segment.
           PERFORM VARYING I FROM 1 BY 1 UNTIL I > JOB-COUNT
               IF FUNCTION INTEGER(JOB-Z (I) / SEG-LEN) = S
                  AND N < SEEN-COUNT
                   COMPUTE T = JOB-Z (I) / SEG-LEN - S
                   COMPUTE OSC = SEEN-SCALE (N) + (SEEN-SCALE (N + 1)
                           - SEEN-SCALE (N)) * T
                   COMPUTE OSX = SEEN-X (N) + (SEEN-X (N + 1)
                           - SEEN-X (N)) * T
                   COMPUTE OSY = SEEN-Y (N) + (SEEN-Y (N + 1)
                           - SEEN-Y (N)) * T
                   MOVE JOB-X (I) TO OX
                   MOVE 1 TO OKIND
                   MOVE 1150 TO OW
                   MOVE 720 TO OH
                   COMPUTE OSEED = I - 1 + JOB-BUMP (I) * 0.5
                   PERFORM ADD-SPRITE
                   MOVE SEEN-SCALE (N) TO OSC
                   MOVE SEEN-X (N) TO OSX
                   MOVE SEEN-Y (N) TO OSY
               END-IF
           END-PERFORM.

       ADD-SPRITE.
           IF SPRITE-COUNT < MAX-SPRITES - MAX-PARTS - 2
              AND OSC * OW * F > 0.6
               ADD 1 TO SPRITE-COUNT
               MOVE SPRITE-COUNT TO K
               COMPUTE SPR-X (K) = OSX + OSC * OX * ROAD-W * F
               MOVE OSY TO SPR-Y (K)
               COMPUTE SPR-W (K) = OSC * OW * F
               COMPUTE SPR-H (K) = OSC * OH * F
               MOVE OKIND TO SPR-KIND (K)
               MOVE OCLIP TO SPR-CLIP (K)
               MOVE OSEED TO SPR-SEED (K)
               MOVE OFOG TO SPR-FOG (K)
           END-IF.

       PLAYER-SPRITE.
           ADD 1 TO SPRITE-COUNT
           MOVE SPRITE-COUNT TO K
           COMPUTE PCT = SPEED / MAX-U
           MOVE WALL-CLOCK TO HASH-IN
           MOVE 14 TO HASH-K
           PERFORM DICE
           COMPUTE SPR-X (K) = HALF-W + STEER-NOW * SCREEN-H * 0.012
           COMPUTE SPR-Y (K) = SCREEN-H * 0.015 + (HASH - 0.5)
                   * SCREEN-H * (0.004 * PCT + 0.02 * SHAKE)
           COMPUTE SPR-W (K) = 1150 / CAM-H * F
           COMPUTE SPR-H (K) = 720 / CAM-H * F
           MOVE 2 TO SPR-KIND (K)
           MOVE -1 TO SPR-CLIP (K)
           COMPUTE SPR-SEED (K) = STEER-NOW
           MOVE 0 TO SPR-FOG (K)
           IF BOOSTING > 0
               MOVE 1 TO SPR-FOG (K)
           END-IF
           IF STOPPING > 0
               ADD 2 TO SPR-FOG (K)
           END-IF.

       PART-SPRITES.
           PERFORM VARYING J FROM 1 BY 1 UNTIL J > MAX-PARTS
               IF PART-LIFE (J) > 0
                   ADD 1 TO SPRITE-COUNT
                   MOVE SPRITE-COUNT TO K
                   MOVE PART-X (J) TO SPR-X (K)
                   MOVE PART-Y (J) TO SPR-Y (K)
                   COMPUTE SPR-W (K) = SCREEN-H * (0.012 + 0.02
                           * FUNCTION MIN(1, PART-LIFE (J)))
                   IF PART-KIND (J) = 2 OR PART-KIND (J) = 4
                       COMPUTE SPR-W (K) = SCREEN-H * 0.035
                   END-IF
                   IF PART-KIND (J) = 3 OR PART-KIND (J) = 5
                       COMPUTE SPR-W (K) = SCREEN-H * (0.08 - 0.04
                               * PART-LIFE (J))
                   END-IF
                   MOVE SPR-W (K) TO SPR-H (K)
                   COMPUTE SPR-KIND (K) = 20 + PART-KIND (J)
                   MOVE -1 TO SPR-CLIP (K)
                   MOVE PART-SEED (J) TO SPR-SEED (K)
                   MOVE PART-LIFE (J) TO SPR-FOG (K)
               END-IF
           END-PERFORM.

      *----------------------------------------------------------------
      * The words on the screen.
      *----------------------------------------------------------------
       WRITE-HUD.
           MOVE JOB-NAMES TO LABELS
           COMPUTE PLAYER-SEG = FUNCTION INTEGER(PLAYER-Z / SEG-LEN)
           MOVE SEG-STEP (PLAYER-SEG) TO STEP-NO
           MOVE STEP-NAME (STEP-NO) TO HUD-STEP
           COMPUTE MINUTES = 60 + DAWN * 300
           COMPUTE CLOCK-HH = FUNCTION INTEGER(MINUTES / 60)
           COMPUTE CLOCK-MM = FUNCTION MOD(
                   FUNCTION INTEGER(MINUTES), 60)
           COMPUTE POS-A = PLACE-NOW
           COMPUTE POS-B = JOB-COUNT + 1
           MOVE POS-TEXT TO HUD-POS
           COMPUTE NUM-3 = FUNCTION MIN(999, SPEED / KMH)
           MOVE NUM-3 TO HUD-SPEED
           COMPUTE RC-SHOW = FUNCTION MIN(99, RC)
           MOVE RC-TEXT TO HUD-RC
           MOVE SPACES TO HUD-COND
           MOVE SPACES TO HUD-BIG
           EVALUATE TRUE
               WHEN GAME-MODE = 0
                   MOVE "  PRESS ENTER" TO HUD-BIG
               WHEN GAME-MODE = 1
                   COMPUTE NUM-2 = FUNCTION INTEGER(COUNTDOWN)
                   MOVE NUM-TEXT-2 (2:1) TO HUD-BIG (8:1)
               WHEN GAME-MODE = 2 AND BIG-AGE < 1.6 AND BIG-WORD = 1
                   MOVE "     $S JOB" TO HUD-BIG
               WHEN GAME-MODE = 2 AND BIG-AGE < 1.6 AND BIG-WORD = 2
                   MOVE "     ABEND" TO HUD-BIG
               WHEN GAME-MODE = 3
                   MOVE "     ENDED" TO HUD-BIG
               WHEN GAME-MODE = 4
                   MOVE "   CANCELLED" TO HUD-BIG
           END-EVALUATE.
