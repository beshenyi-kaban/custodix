      ******************************************************************
      *  CUSTRECN -- depository / custodian reconciliation.             *
      *                                                                 *
      *  Reads SEGDPST (depository balance confirmations) and reconciles*
      *  the on-deposit totals against the computed firm aggregates.   *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTRECN.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT DEPO-FILE ASSIGN TO 'SEGDPST'
                            ORGANIZATION IS LINE SEQUENTIAL
                            FILE STATUS  IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  DEPO-FILE  RECORD CONTAINS 160 CHARACTERS.
       01  DEPO-REC.
           05  DP-AS-OF             PIC 9(08).
           05  DP-CUSTODIAN         PIC X(10).
           05  DP-DEPO-ACCT         PIC X(20).
           05  DP-CLASS             PIC X(01).
      *        'C' seg, 'S' LSOC, 'F' 30.7
           05  DP-CCY               PIC X(03).
           05  DP-BALANCE           PIC S9(13)V9(2) COMP-3.
           05  DP-FILLER            PIC X(110).

       WORKING-STORAGE SECTION.
       COPY CUSTERR.
       01  WS-FS                    PIC XX.
       01  WS-EOF                   PIC X VALUE 'N'.
       01  WS-TOL                   PIC S9(09)V9(2) COMP-3 VALUE 100.

       LINKAGE SECTION.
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

       PROCEDURE DIVISION USING LK-AS-OF LK-AGG LK-RC.
       0000-MAIN SECTION.
           MOVE 0 TO LK-RC
           OPEN INPUT DEPO-FILE
           PERFORM UNTIL WS-EOF = 'Y'
              READ DEPO-FILE
                 AT END MOVE 'Y' TO WS-EOF
                 NOT AT END PERFORM 1000-APPLY
              END-READ
           END-PERFORM
           CLOSE DEPO-FILE

           PERFORM 2000-CHECK-COVERAGE
           .

       1000-APPLY SECTION.
      *    Foreign-currency depository balances are translated using
      *    the same FX cache as 30.7.  USD balances pass through.
           IF DP-CCY NOT = 'USD'
              CALL 'CUSTFXRV' USING 'LOOKUP' DP-CCY DP-BALANCE LK-RC
           END-IF
           EVALUATE DP-CLASS
              WHEN 'C'
                 ADD DP-BALANCE TO LA-SEG-ON-DEPOSIT
              WHEN 'S'
                 ADD DP-BALANCE TO LA-LSOC-ON-DEPOSIT
              WHEN 'F'
                 ADD DP-BALANCE TO LA-307-ON-DEPOSIT
              WHEN OTHER
                 MOVE 4 TO LK-RC
           END-EVALUATE
           .

       2000-CHECK-COVERAGE SECTION.
           IF LA-SEG-ON-DEPOSIT < LA-SEG-REQUIRED - WS-TOL
              MOVE 8 TO LK-RC
           END-IF
           IF LA-LSOC-ON-DEPOSIT < LA-LSOC-REQUIRED - WS-TOL
              MOVE 8 TO LK-RC
           END-IF
           IF LA-307-ON-DEPOSIT < LA-307-REQUIRED - WS-TOL
              MOVE 8 TO LK-RC
           END-IF
           .
