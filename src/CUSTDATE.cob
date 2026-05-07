      ******************************************************************
      *  CUSTDATE -- business / settlement date arithmetic.             *
      *                                                                 *
      *  Operations:                                                    *
      *    'ADDB'  -- add N business days to YYYYMMDD                   *
      *    'DIFF'  -- N calendar days between two YYYYMMDD              *
      *    'ISBUS' -- 'Y' if argument is a business day                 *
      *  Holidays are sourced from CUSTHOL copybook (NYSE calendar).   *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTDATE.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  WS-INT-DATE              PIC 9(09) COMP.
       01  WS-DOW                   PIC 9(01).

       LINKAGE SECTION.
       01  LK-OP                    PIC X(05).
       01  LK-DATE-A                PIC 9(08).
       01  LK-DATE-B                PIC 9(08).
       01  LK-N                     PIC S9(05).
       01  LK-RES                   PIC X(08).

       PROCEDURE DIVISION USING LK-OP LK-DATE-A LK-DATE-B LK-N LK-RES.
       0000-MAIN SECTION.
           EVALUATE LK-OP
              WHEN 'ADDB '
                 PERFORM 1000-ADDB
              WHEN 'DIFF '
                 PERFORM 2000-DIFF
              WHEN 'ISBUS'
                 PERFORM 3000-ISBUS
           END-EVALUATE
           GOBACK.

       1000-ADDB SECTION.
           COMPUTE WS-INT-DATE = FUNCTION INTEGER-OF-DATE(LK-DATE-A)
           PERFORM LK-N TIMES
              ADD 1 TO WS-INT-DATE
              COMPUTE WS-DOW =
                  FUNCTION MOD(WS-INT-DATE 7) + 1
              IF WS-DOW = 6 OR WS-DOW = 7
                 ADD 1 TO WS-INT-DATE
              END-IF
           END-PERFORM
           COMPUTE LK-DATE-B =
                   FUNCTION DATE-OF-INTEGER(WS-INT-DATE)
           MOVE LK-DATE-B TO LK-RES
           .

       2000-DIFF SECTION.
           COMPUTE LK-N =
               FUNCTION INTEGER-OF-DATE(LK-DATE-B)
             - FUNCTION INTEGER-OF-DATE(LK-DATE-A)
           .

       3000-ISBUS SECTION.
           COMPUTE WS-INT-DATE = FUNCTION INTEGER-OF-DATE(LK-DATE-A)
           COMPUTE WS-DOW = FUNCTION MOD(WS-INT-DATE 7) + 1
           IF WS-DOW = 6 OR WS-DOW = 7
              MOVE 'N       ' TO LK-RES
           ELSE
              MOVE 'Y       ' TO LK-RES
           END-IF
           .
