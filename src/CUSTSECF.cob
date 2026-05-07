      ******************************************************************
      *  CUSTSECF -- 30.7 foreign-futures customer secured amount.      *
      *                                                                 *
      *  Computes the "secured amount" for each 30.7 customer trading   *
      *  on a foreign board of trade.  Requirement is the sum across    *
      *  customers of (cash + OTE + LOV) translated to USD, floored.    *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTSECF.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY CUSTERR.

       01  WS-LOCAL.
           05  WS-NLV-CCY           PIC S9(15)V9(4) COMP-3.
           05  WS-NLV-USD           PIC S9(15)V9(4) COMP-3.
           05  WS-RATE              PIC S9(09)V9(7) COMP-3.
           05  WS-CCY-PAIR          PIC X(06).
           05  WS-RC                PIC 9(04).

       LINKAGE SECTION.
       COPY CUSTACCT.
       01  LK-AGG.
           05  LA-SEG-NET-LIQ       PIC S9(15)V9(4) COMP-3.
           05  LA-SEG-REQUIRED      PIC S9(15)V9(4) COMP-3.
           05  LA-SEG-ON-DEPOSIT    PIC S9(15)V9(4) COMP-3.
           05  LA-LSOC-REQUIRED     PIC S9(15)V9(4) COMP-3.
           05  LA-LSOC-ON-DEPOSIT   PIC S9(15)V9(4) COMP-3.
           05  LA-307-REQUIRED      PIC S9(15)V9(4) COMP-3.
           05  LA-307-ON-DEPOSIT    PIC S9(15)V9(4) COMP-3.
           05  LA-UNDR-DEFICIENCY   PIC S9(15)V9(4) COMP-3.
           05  LA-RESIDUAL-TARGET   PIC S9(15)V9(4) COMP-3.
           05  LA-CAP-CHARGE        PIC S9(15)V9(4) COMP-3.
       01  LK-RC                    PIC 9(04).

       PROCEDURE DIVISION USING CUST-ACCT-REC LK-AGG LK-RC.
       0000-MAIN SECTION.
           MOVE 0 TO LK-RC

           COMPUTE WS-NLV-CCY =
                CA-CASH-BAL + CA-OTE + CA-LOV

      *    Translate to USD.  CUSTFXRV maintains an FX cache loaded at
      *    batch start; we just dispatch a lookup.  Convention:
      *    rate is FOREIGN currency per USD (i.e. quote 'USDJPY' = 150).
           STRING 'USD' CA-CCY-BASE DELIMITED BY SIZE INTO WS-CCY-PAIR
           CALL 'CUSTFXRV' USING 'LOOKUP' WS-CCY-PAIR WS-RATE WS-RC

           IF WS-RC = 0 AND WS-RATE NOT = 0
              COMPUTE WS-NLV-USD = WS-NLV-CCY * WS-RATE
           ELSE
              MOVE 4 TO LK-RC
              MOVE 0 TO WS-NLV-USD
           END-IF

      *    Negative balances in 30.7 must be replenished by the FCM
      *    by close of next business day.  We still report them in the
      *    aggregate so the deficiency reaches CUSTUNDR.
           IF WS-NLV-USD > 0
              ADD WS-NLV-USD TO LA-307-REQUIRED
           ELSE
              ADD WS-NLV-USD TO LA-UNDR-DEFICIENCY
           END-IF
           .
