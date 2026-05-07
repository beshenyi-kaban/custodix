      ******************************************************************
      *  CUSTFXRV -- FX rate cache + revaluation utility.               *
      *                                                                 *
      *  Maintains an in-memory table of EOD FX rates loaded once at    *
      *  batch start.  Quote convention: the rate stored against pair  *
      *  'USDXXX' is the price of one USD in units of foreign ccy XXX. *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTFXRV.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY CUSTERR.

       01  WS-FX-CACHE.
           05  WS-FX-COUNT          PIC 9(04) COMP VALUE 0.
           05  WS-FX-ENT OCCURS 256 TIMES INDEXED BY FXX.
               10  WS-FX-PAIR       PIC X(06).
               10  WS-FX-RATE       PIC S9(09)V9(7) COMP-3.

       LINKAGE SECTION.
       01  LK-OP                    PIC X(09).
       01  LK-PAIR                  PIC X(06).
       01  LK-RATE                  PIC S9(09)V9(7) COMP-3.
       01  LK-RC                    PIC 9(04).

       PROCEDURE DIVISION USING LK-OP LK-PAIR LK-RATE LK-RC.
       0000-MAIN SECTION.
           MOVE 0 TO LK-RC
           EVALUATE LK-OP
              WHEN 'PUT      '
                 PERFORM 1000-PUT
              WHEN 'LOOKUP   '
                 PERFORM 2000-LOOKUP
              WHEN 'INVERT   '
                 PERFORM 3000-INVERT
              WHEN OTHER
                 MOVE 4 TO LK-RC
           END-EVALUATE
           GOBACK.

       1000-PUT SECTION.
           ADD 1 TO WS-FX-COUNT
           SET FXX TO WS-FX-COUNT
           MOVE LK-PAIR TO WS-FX-PAIR (FXX)
           MOVE LK-RATE TO WS-FX-RATE (FXX)
           .

       2000-LOOKUP SECTION.
           PERFORM VARYING FXX FROM 1 BY 1
                   UNTIL FXX > WS-FX-COUNT
              IF WS-FX-PAIR (FXX) = LK-PAIR
                 MOVE WS-FX-RATE (FXX) TO LK-RATE
                 EXIT PERFORM
              END-IF
           END-PERFORM
           IF FXX > WS-FX-COUNT
              MOVE 0 TO LK-RATE
              MOVE 8 TO LK-RC
           END-IF
           .

       3000-INVERT SECTION.
      *    Returns 1 / rate.  Caller is responsible for ensuring the
      *    rate is non-zero; we silently return 0 if it is.
           IF LK-RATE NOT = 0
              COMPUTE LK-RATE ROUNDED = 1 / LK-RATE
           END-IF
           .
