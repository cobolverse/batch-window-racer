       IDENTIFICATION DIVISION.
       PROGRAM-ID. CARS.
      *----------------------------------------------------------------
      * Every sprite RACE put in view is two triangles: CALLed six
      * times for each, once per corner. BODY paints what's inside.
      *----------------------------------------------------------------
       DATA DIVISION.
       WORKING-STORAGE SECTION.
      * Change these while you drive.
       01 SPRITE-SCALE         COMP-1 VALUE 1.
          88 SPRITE-SCALE-RANGE VALUE 0.3 THRU 3.
       LOCAL-STORAGE SECTION.
       01 CU                   COMP-1.
       01 CV                   COMP-1.
       01 SNO                  PIC S9(9) COMP-5.
       01 GROW                 COMP-1.
       LINKAGE SECTION.
       01 STAGE-SIZE.
          05 SCREEN-W          COMP-1.
          05 SCREEN-H          COMP-1.
          05 SPRITE-COUNT      COMP-1.
       01 VERTEX.
          05 VERTEX-NO         PIC S9(9) COMP-5.
          05 SPRITE-NO         PIC S9(9) COMP-5.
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
       01 PLACE.
          05 PLACE-X           COMP-1.
          05 PLACE-Y           COMP-1.
          05 PLACE-Z           COMP-1.
          05 PLACE-W           COMP-1.
       01 PAINT.
          05 PAINT-U           COMP-1.
          05 PAINT-V           COMP-1.
          05 PAINT-KIND        COMP-1.
          05 PAINT-SEED        COMP-1.
          05 PAINT-FOG         COMP-1.
          05 PAINT-CLIP        COMP-1.
          05 PAINT-W           COMP-1.
          05 PAINT-H           COMP-1.
       PROCEDURE DIVISION USING STAGE-SIZE VERTEX SPRITES SPRITE-LOOKS
                                PLACE PAINT.
       MAIN-LINE.
           COMPUTE SNO = SPRITE-NO + 1
      *    Corners 0 1 2 and 1 3 2 of a square.
           MOVE 0 TO CU CV
           IF VERTEX-NO = 1 OR VERTEX-NO = 3 OR VERTEX-NO = 4
               MOVE 1 TO CU
           END-IF
           IF VERTEX-NO = 2 OR VERTEX-NO = 4 OR VERTEX-NO = 5
               MOVE 1 TO CV
           END-IF
           MOVE 1 TO GROW
           IF SPR-KIND (SNO) > 2 AND SPR-KIND (SNO) < 20
               MOVE SPRITE-SCALE TO GROW
           END-IF
           COMPUTE PLACE-X = (SPR-X (SNO) + (CU - 0.5) * SPR-W (SNO)
                   * GROW) / SCREEN-W * 2 - 1
           COMPUTE PLACE-Y = (SPR-Y (SNO) + CV * SPR-H (SNO) * GROW)
                   / SCREEN-H * 2 - 1
           MOVE 0 TO PLACE-Z
           MOVE 1 TO PLACE-W
           IF SNO > SPRITE-COUNT OR SPR-W (SNO) <= 0
               MOVE 9 TO PLACE-X
           END-IF
           MOVE CU TO PAINT-U
           MOVE CV TO PAINT-V
           MOVE SPR-KIND (SNO) TO PAINT-KIND
           MOVE SPR-SEED (SNO) TO PAINT-SEED
           MOVE SPR-FOG (SNO) TO PAINT-FOG
           MOVE SPR-CLIP (SNO) TO PAINT-CLIP
           COMPUTE PAINT-W = SPR-W (SNO) * GROW
           COMPUTE PAINT-H = SPR-H (SNO) * GROW
           GOBACK.
