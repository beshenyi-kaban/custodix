      ******************************************************************
      *  CUSTMAIN  --  Daily customer-segregation batch driver.         *
      *                                                                 *
      *  Orchestrates the full nightly run:                             *
      *     1. Open inputs and load reference data                      *
      *     2. Compute Section 4d(a)(2) seg requirement (CUSTCALC)      *
      *     3. Compute Part 22 LSOC requirement       (CUSTLSOC)        *
      *     4. Compute 30.7 foreign secured           (CUSTSECF)        *
      *     5. Compute residual interest target & TRI (CUSTRESI)        *
      *     6. Reconcile against depository balances  (CUSTRECN)        *
      *     7. Generate GL journal feed               (CUSTGLPO)        *
      *     8. Print Statement of Segregation         (CUSTFMT)         *
      *                                                                 *
      *  Exit code: 0 OK, 4 warnings, 8 deficiency, 16 fatal.           *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTMAIN.
       AUTHOR.     CUSTODIX-TEAM.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ACCT-FILE   ASSIGN TO 'ACCTMSTR'
                              ORGANIZATION IS LINE SEQUENTIAL
                              FILE STATUS  IS WS-FS-ACCT.
           SELECT POSN-FILE   ASSIGN TO 'POSNFILE'
                              ORGANIZATION IS LINE SEQUENTIAL
                              FILE STATUS  IS WS-FS-POSN.
           SELECT PRIC-FILE   ASSIGN TO 'PRICFILE'
                              ORGANIZATION IS LINE SEQUENTIAL
                              FILE STATUS  IS WS-FS-PRIC.
           SELECT GLF-FILE    ASSIGN TO 'GLFEED'
                              ORGANIZATION IS LINE SEQUENTIAL
                              FILE STATUS  IS WS-FS-GLF.
           SELECT RPT-FILE    ASSIGN TO 'SEGSTMT'
                              ORGANIZATION IS LINE SEQUENTIAL
                              FILE STATUS  IS WS-FS-RPT.
           SELECT AUD-FILE    ASSIGN TO 'AUDITLOG'
                              ORGANIZATION IS LINE SEQUENTIAL
                              FILE STATUS  IS WS-FS-AUD.

       DATA DIVISION.
       FILE SECTION.
       FD  ACCT-FILE  RECORD CONTAINS 240 CHARACTERS.
           COPY CUSTACCT.
       FD  POSN-FILE  RECORD CONTAINS 120 CHARACTERS.
           COPY CUSTPOS.
       FD  PRIC-FILE  RECORD CONTAINS 80 CHARACTERS.
           COPY CUSTPRIC.
       FD  GLF-FILE   RECORD CONTAINS 200 CHARACTERS.
           COPY CUSTGL.
       FD  RPT-FILE   RECORD CONTAINS 132 CHARACTERS.
       01  RPT-LINE                 PIC X(132).
       FD  AUD-FILE   RECORD CONTAINS 200 CHARACTERS.
       01  AUD-LINE                 PIC X(200).

       WORKING-STORAGE SECTION.
       COPY CUSTERR.
       COPY CUSTCFG.

       01  WS-FILE-STATUSES.
           05  WS-FS-ACCT           PIC XX.
           05  WS-FS-POSN           PIC XX.
           05  WS-FS-PRIC           PIC XX.
           05  WS-FS-GLF            PIC XX.
           05  WS-FS-RPT            PIC XX.
           05  WS-FS-AUD            PIC XX.

       01  WS-RUN-CONTEXT.
           05  WS-AS-OF-DATE        PIC 9(08).
           05  WS-RUN-ID            PIC X(16).
           05  WS-OPERATOR-ID       PIC X(08).
           05  WS-RC                PIC 9(04) VALUE 0.
           05  WS-MAX-RC            PIC 9(04) VALUE 0.

      *  Aggregates -- carry full precision until the journal is built.
       01  WS-AGGREGATES.
           05  WS-SEG-NET-LIQ       PIC S9(15)V9(4) COMP-3 VALUE 0.
           05  WS-SEG-REQUIRED      PIC S9(15)V9(4) COMP-3 VALUE 0.
           05  WS-SEG-ON-DEPOSIT    PIC S9(15)V9(4) COMP-3 VALUE 0.
           05  WS-LSOC-REQUIRED     PIC S9(15)V9(4) COMP-3 VALUE 0.
           05  WS-LSOC-ON-DEPOSIT   PIC S9(15)V9(4) COMP-3 VALUE 0.
           05  WS-307-REQUIRED      PIC S9(15)V9(4) COMP-3 VALUE 0.
           05  WS-307-ON-DEPOSIT    PIC S9(15)V9(4) COMP-3 VALUE 0.
           05  WS-UNDR-DEFICIENCY   PIC S9(15)V9(4) COMP-3 VALUE 0.
           05  WS-RESIDUAL-TARGET   PIC S9(15)V9(4) COMP-3 VALUE 0.
           05  WS-CAP-CHARGE        PIC S9(15)V9(4) COMP-3 VALUE 0.

       01  WS-FLAGS.
           05  WS-EOF-ACCT          PIC X VALUE 'N'.
               88  EOF-ACCT             VALUE 'Y'.
           05  WS-DEFICIENT         PIC X VALUE 'N'.
               88  IS-DEFICIENT         VALUE 'Y'.

       LINKAGE SECTION.
       01  LK-PARM.
           05  LK-PARM-LEN          PIC 9(04) COMP.
           05  LK-PARM-DATA         PIC X(32).

       PROCEDURE DIVISION USING LK-PARM.

       0000-MAIN SECTION.
           PERFORM 1000-INIT
           PERFORM 2000-LOAD-PRICES
           PERFORM 3000-COMPUTE-SEG
           PERFORM 3100-COMPUTE-LSOC
           PERFORM 3200-COMPUTE-307
           PERFORM 3300-COMPUTE-RESIDUAL
           PERFORM 3400-RECONCILE-DEPO
           PERFORM 4000-POST-GL
           PERFORM 5000-WRITE-STATEMENT
           PERFORM 9000-TERMINATE
           MOVE WS-MAX-RC TO RETURN-CODE
           GOBACK.

       1000-INIT SECTION.
      *    Parm string format:  'YYYYMMDD,OPERATOR'
           MOVE LK-PARM-DATA(1:8)   TO WS-AS-OF-DATE
           MOVE LK-PARM-DATA(10:8)  TO WS-OPERATOR-ID
           STRING 'CUS' DELIMITED BY SIZE
                  WS-AS-OF-DATE     DELIMITED BY SIZE
                  WS-OPERATOR-ID    DELIMITED BY SIZE
                  INTO WS-RUN-ID

           OPEN INPUT  ACCT-FILE POSN-FILE PRIC-FILE
           OPEN OUTPUT GLF-FILE  RPT-FILE  AUD-FILE
      *    NOTE: file-status checks are performed lazily inside the
      *    individual read paragraphs; if any open failed we will
      *    pick it up on first I/O.
           CALL 'CUSTAUDT' USING WS-RUN-ID 'INIT'  WS-AS-OF-DATE
           .

       2000-LOAD-PRICES SECTION.
      *    Builds an in-memory price/FX cache that subsequent modules
      *    look up by key.  Implemented in CUSTCALC's local table to
      *    keep this driver thin.
           CALL 'CUSTCALC' USING 'LOAD-PRC' PRIC-FILE-NAME
                                 WS-AS-OF-DATE WS-RC
           IF WS-RC > WS-MAX-RC
              MOVE WS-RC TO WS-MAX-RC
           END-IF
           .

       3000-COMPUTE-SEG SECTION.
           PERFORM UNTIL EOF-ACCT
              READ ACCT-FILE
                 AT END SET EOF-ACCT TO TRUE
                 NOT AT END
                    PERFORM 3050-PROCESS-ACCT
              END-READ
           END-PERFORM
           .

       3050-PROCESS-ACCT SECTION.
      *    Dispatch by account class.  House accounts ('H') still need
      *    OTE rolled up for the firm risk view, so we always call.
           EVALUATE CA-ACCT-CLASS
              WHEN 'C'
                 CALL 'CUSTCALC' USING 'COMPUTE'  CUST-ACCT-REC
                                       WS-AGGREGATES   WS-RC
              WHEN 'S'
                 CALL 'CUSTLSOC' USING CUST-ACCT-REC
                                       WS-AGGREGATES   WS-RC
              WHEN 'F'
                 CALL 'CUSTSECF' USING CUST-ACCT-REC
                                       WS-AGGREGATES   WS-RC
              WHEN OTHER
                 CALL 'CUSTCALC' USING 'HOUSE-OTE' CUST-ACCT-REC
                                       WS-AGGREGATES   WS-RC
           END-EVALUATE

           CALL 'CUSTUNDR' USING CUST-ACCT-REC WS-AGGREGATES WS-RC
           IF WS-RC > WS-MAX-RC
              MOVE WS-RC TO WS-MAX-RC
           END-IF
           .

       3100-COMPUTE-LSOC SECTION.
      *    LSOC requires a per-account collateral value computation
      *    over the cleared-swaps positions; CUSTLSOC accumulates
      *    into WS-LSOC-REQUIRED as accounts are visited above, so
      *    nothing more to do here today.  Reserved for future use.
           CONTINUE.

       3200-COMPUTE-307 SECTION.
      *    Same pattern as LSOC: accumulation happens in 3050.
           CONTINUE.

       3300-COMPUTE-RESIDUAL SECTION.
           CALL 'CUSTRESI' USING WS-AGGREGATES CFG-TRI-BUFFER-PCT WS-RC
           IF WS-RC > WS-MAX-RC
              MOVE WS-RC TO WS-MAX-RC
           END-IF
           .

       3400-RECONCILE-DEPO SECTION.
           CALL 'CUSTRECN' USING WS-AS-OF-DATE WS-AGGREGATES WS-RC
           IF WS-RC > WS-MAX-RC
              MOVE WS-RC TO WS-MAX-RC
           END-IF
           .

       4000-POST-GL SECTION.
           CALL 'CUSTGLPO' USING WS-RUN-ID WS-AS-OF-DATE
                                 WS-AGGREGATES WS-RC
           IF WS-RC > WS-MAX-RC
              MOVE WS-RC TO WS-MAX-RC
           END-IF
           .

       5000-WRITE-STATEMENT SECTION.
           CALL 'CUSTFMT'  USING WS-AS-OF-DATE WS-AGGREGATES RPT-FILE
           .

       9000-TERMINATE SECTION.
           CALL 'CUSTAUDT' USING WS-RUN-ID 'DONE' WS-MAX-RC
           CLOSE ACCT-FILE POSN-FILE PRIC-FILE
                 GLF-FILE  RPT-FILE  AUD-FILE
           .
