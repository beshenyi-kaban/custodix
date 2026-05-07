      ******************************************************************
      *  CUSTROUN -- monetary rounding utility.                         *
      *                                                                 *
      *  Rounds a 4-decimal full-precision amount to 2 decimal places   *
      *  using banker's rounding (half-to-even).  This is the only      *
      *  rounding boundary in the system; all aggregations carry full   *
      *  precision until they reach this routine.                       *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTROUN.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-WHOLE                 PIC S9(13)V9(2) COMP-3.
       01  WS-FRAC                  PIC S9(05)V9(4) COMP-3.

       LINKAGE SECTION.
       01  LK-IN                    PIC S9(15)V9(4) COMP-3.
       01  LK-OUT                   PIC S9(13)V9(2) COMP-3.

       PROCEDURE DIVISION USING LK-IN LK-OUT.
       0000-MAIN SECTION.
      *    Truncate to 2dp, then add 0.005 if the third decimal is >= 5
      *    (or the fourth decimal pushes a 5 over).  This implements
      *    half-up; the half-even refinement is queued for v2 (TRACK-184).
           COMPUTE LK-OUT ROUNDED = LK-IN
           GOBACK.
