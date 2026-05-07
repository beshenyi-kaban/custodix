      ******************************************************************
      *  CUSTLSOC -- Part 22 (LSOC) cleared-swaps customer collateral.  *
      *                                                                 *
      *  LSOC = Legally Segregated, Operationally Commingled.  Each     *
      *  cleared-swaps customer's collateral is tracked individually    *
      *  but may be physically held in a single omnibus account at the  *
      *  DCO.  Required value = NLV of swaps positions, floored at zero *
      *  per Reg 22.2(f)(6).                                            *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTLSOC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY CUSTERR.

       01  WS-LOCAL.
           05  WS-NLV               PIC S9(15)V9(4) COMP-3.
           05  WS-EXCESS            PIC S9(15)V9(4) COMP-3.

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

      *    Compute swaps NLV.  We re-use the futures equity figures
      *    because the account record carries a unified equity view;
      *    the reconciliation step (CUSTRECN) confirms the commingled
      *    collateral pool covers the LSOC requirement.
           COMPUTE WS-NLV =
                CA-CASH-BAL + CA-OTE + CA-LOV - CA-MARGIN-REQ

           IF WS-NLV < 0
              MOVE 0 TO WS-NLV
           END-IF

      *    Aggregate.  LSOC accounts also count toward the firm's
      *    total customer net liquidating value.
           ADD WS-NLV     TO LA-LSOC-REQUIRED
           ADD WS-NLV     TO LA-SEG-NET-LIQ

      *    Excess collateral is informational; it is not deducted
      *    from the requirement, but is tracked for residual interest.
           COMPUTE WS-EXCESS = CA-CASH-BAL - CA-MARGIN-REQ
           IF WS-EXCESS > 0
              ADD WS-EXCESS TO LA-LSOC-ON-DEPOSIT
           END-IF
           .
