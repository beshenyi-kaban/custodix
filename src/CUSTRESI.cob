      ******************************************************************
      *  CUSTRESI -- Target Residual Interest computation.              *
      *                                                                 *
      *  Per Reg 1.11(e)(3), an FCM must hold residual interest in the  *
      *  customer-segregated account at least equal to the sum of all   *
      *  customer undermargined amounts.  Firms typically apply a       *
      *  policy buffer (CFG-TRI-BUFFER-PCT) on top of that.             *
      *                                                                 *
      *  Output:    LA-RESIDUAL-TARGET                                  *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTRESI.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY CUSTERR.
       01  WS-RAW                   PIC S9(15)V9(4) COMP-3.
       01  WS-BUF                   PIC S9(15)V9(4) COMP-3.

       LINKAGE SECTION.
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
       01  LK-BUF-PCT               PIC 9(03)V9(4) COMP-3.
       01  LK-RC                    PIC 9(04).

       PROCEDURE DIVISION USING LK-AGG LK-BUF-PCT LK-RC.
       0000-MAIN SECTION.
           MOVE 0 TO LK-RC

      *    Take absolute value of the aggregate deficiency; signs may
      *    differ across upstream modules but the regulatory target is
      *    based on the magnitude of the under-margined amount.
           IF LA-UNDR-DEFICIENCY < 0
              COMPUTE WS-RAW = 0 - LA-UNDR-DEFICIENCY
           ELSE
              MOVE LA-UNDR-DEFICIENCY TO WS-RAW
           END-IF

      *    Apply policy buffer.  CFG-TRI-BUFFER-PCT is expressed in
      *    percentage points (110 = 110%).
           COMPUTE WS-BUF = WS-RAW * LK-BUF-PCT / 100

           MOVE WS-BUF TO LA-RESIDUAL-TARGET

      *    Warn if the on-deposit excess does not cover the target.
           IF (LA-SEG-ON-DEPOSIT - LA-SEG-REQUIRED) < WS-BUF
              MOVE 4 TO LK-RC
           END-IF
           .
