      ******************************************************************
      *  CUSTGLPO -- General Ledger journal posting.                    *
      *                                                                 *
      *  Translates the daily seg / LSOC / 30.7 / residual interest     *
      *  results into balanced double-entry journals on the GL feed.    *
      *                                                                 *
      *  Sign convention (CUSTGL.cpy):  positive = debit, negative = cr.*
      *  Each journal must net to zero across all of its lines.         *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTGLPO.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT GLF-FILE  ASSIGN TO 'GLFEED'
                            ORGANIZATION IS LINE SEQUENTIAL
                            FILE STATUS  IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  GLF-FILE  RECORD CONTAINS 200 CHARACTERS.
           COPY CUSTGL.

       WORKING-STORAGE SECTION.
       COPY CUSTERR.
       COPY CUSTCFG.
       01  WS-FS                    PIC XX.
       01  WS-LINE-SEQ              PIC 9(04) VALUE 0.
       01  WS-NET                   PIC S9(15)V9(4) COMP-3.
       01  WS-AMT                   PIC S9(13)V9(2) COMP-3.

       LINKAGE SECTION.
       01  LK-RUN-ID                PIC X(16).
       01  LK-AS-OF                 PIC 9(08).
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

       PROCEDURE DIVISION USING LK-RUN-ID LK-AS-OF LK-AGG LK-RC.
       0000-MAIN SECTION.
           MOVE 0 TO LK-RC
           OPEN EXTEND GLF-FILE
           IF WS-FS NOT = '00'
              OPEN OUTPUT GLF-FILE
           END-IF

           PERFORM 1000-POST-SEG
           PERFORM 1100-POST-LSOC
           PERFORM 1200-POST-307
           PERFORM 1300-POST-RESIDUAL
           PERFORM 1400-POST-CAP-CHARGE

           CLOSE GLF-FILE
           .

       1000-POST-SEG SECTION.
      *    DR Customer Seg Asset      seg requirement
      *    CR Customer Payable        seg requirement
           CALL 'CUSTROUN' USING LA-SEG-REQUIRED WS-AMT

           PERFORM 9000-INIT-LINE
           MOVE CFG-GL-CUST-SEG     TO GL-ACCOUNT
           MOVE WS-AMT              TO GL-AMOUNT
           MOVE 'SEG REQ FUNDED'    TO GL-NARRATIVE
           PERFORM 9100-WRITE-LINE

           PERFORM 9000-INIT-LINE
           MOVE CFG-GL-CUST-PAY     TO GL-ACCOUNT
           COMPUTE GL-AMOUNT = 0 - WS-AMT
           MOVE 'CUSTOMER PAYABLE'  TO GL-NARRATIVE
           PERFORM 9100-WRITE-LINE
           .

       1100-POST-LSOC SECTION.
           CALL 'CUSTROUN' USING LA-LSOC-REQUIRED WS-AMT
           PERFORM 9000-INIT-LINE
           MOVE CFG-GL-LSOC-COL     TO GL-ACCOUNT
           MOVE WS-AMT              TO GL-AMOUNT
           MOVE 'LSOC COLLATERAL'   TO GL-NARRATIVE
           PERFORM 9100-WRITE-LINE

           PERFORM 9000-INIT-LINE
           MOVE CFG-GL-LSOC-PAY     TO GL-ACCOUNT
           COMPUTE GL-AMOUNT = 0 - WS-AMT
           MOVE 'LSOC PAYABLE'      TO GL-NARRATIVE
           PERFORM 9100-WRITE-LINE
           .

       1200-POST-307 SECTION.
           CALL 'CUSTROUN' USING LA-307-REQUIRED WS-AMT
           PERFORM 9000-INIT-LINE
           MOVE CFG-GL-30-7         TO GL-ACCOUNT
           MOVE WS-AMT              TO GL-AMOUNT
           MOVE '30.7 SECURED'      TO GL-NARRATIVE
           PERFORM 9100-WRITE-LINE

           PERFORM 9000-INIT-LINE
           MOVE CFG-GL-30-7-PAY     TO GL-ACCOUNT
           COMPUTE GL-AMOUNT = 0 - WS-AMT
           MOVE '30.7 PAYABLE'      TO GL-NARRATIVE
           PERFORM 9100-WRITE-LINE
           .

       1300-POST-RESIDUAL SECTION.
      *    Residual interest is the firm's own contribution; the
      *    offset is the firm's seg cash account.
           CALL 'CUSTROUN' USING LA-RESIDUAL-TARGET WS-AMT
           PERFORM 9000-INIT-LINE
           MOVE CFG-GL-CUST-SEG     TO GL-ACCOUNT
           MOVE WS-AMT              TO GL-AMOUNT
           MOVE 'RESIDUAL INTEREST' TO GL-NARRATIVE
           PERFORM 9100-WRITE-LINE

           PERFORM 9000-INIT-LINE
           MOVE CFG-GL-RESIDUAL     TO GL-ACCOUNT
           COMPUTE GL-AMOUNT = 0 - WS-AMT
           MOVE 'RESIDUAL FUND'     TO GL-NARRATIVE
           PERFORM 9100-WRITE-LINE
           .

       1400-POST-CAP-CHARGE SECTION.
           CALL 'CUSTROUN' USING LA-CAP-CHARGE WS-AMT
           IF WS-AMT = 0
              EXIT SECTION
           END-IF
           PERFORM 9000-INIT-LINE
           MOVE CFG-GL-CAP-CHARGE   TO GL-ACCOUNT
           MOVE WS-AMT              TO GL-AMOUNT
           MOVE 'CAP CHARGE 1.17'   TO GL-NARRATIVE
           PERFORM 9100-WRITE-LINE
           .

       9000-INIT-LINE SECTION.
           ADD 1 TO WS-LINE-SEQ
           MOVE LK-RUN-ID           TO GL-JOURNAL-ID
           MOVE WS-LINE-SEQ         TO GL-LINE-SEQ
           MOVE LK-AS-OF            TO GL-POST-DATE
           MOVE LK-AS-OF            TO GL-VALUE-DATE
           MOVE CFG-GL-COMPANY      TO GL-COMPANY
           MOVE 'USD'               TO GL-CCY
           MOVE 1.0000000           TO GL-FX-RATE
           MOVE 'CUSTODIX'          TO GL-SOURCE-MODULE
           MOVE LK-RUN-ID           TO GL-SOURCE-REF
           .

       9100-WRITE-LINE SECTION.
           MOVE GL-AMOUNT TO GL-AMOUNT-BASE
           WRITE GL-JOURNAL-REC
           ADD GL-AMOUNT TO WS-NET
           .
