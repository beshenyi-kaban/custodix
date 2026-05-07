      ******************************************************************
      *  CUSTUNDR -- Per-account under-margined deficiency calculation. *
      *                                                                 *
      *  An account is undermargined when the customer's net liquidat-  *
      *  ing equity is below the maintenance margin requirement.  The   *
      *  deficiency is the dollar amount by which equity falls short.   *
      *                                                                 *
      *  Aggregated across all customer accounts the result drives the  *
      *  Target Residual Interest (CUSTRESI) and the 1.17(c)(5)(viii)   *
      *  capital charge.                                                *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTUNDR.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY CUSTERR.
       COPY CUSTCFG.

       01  WS-LOCAL.
           05  WS-EQUITY            PIC S9(15)V9(4) COMP-3.
           05  WS-DEF               PIC S9(15)V9(4) COMP-3.
           05  WS-CAP               PIC S9(15)V9(4) COMP-3.
           05  WS-AGE-DAYS          PIC 9(04).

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

      *    Equity = cash + OTE.  LOV (long option value) is excluded:
      *    options cannot be applied against margin per Reg 1.17.
           COMPUTE WS-EQUITY = CA-CASH-BAL + CA-OTE

      *    Deficiency = margin - equity, but only when positive.
           IF CA-MARGIN-REQ > WS-EQUITY
              COMPUTE WS-DEF = CA-MARGIN-REQ - WS-EQUITY
           ELSE
              MOVE 0 TO WS-DEF
           END-IF

      *    Capital charge under 1.17(c)(5)(viii): the FCM must take a
      *    capital charge equal to the residual interest deficiency
      *    that has been outstanding for more than one business day.
      *    Aging is computed from CA-OPEN-DATE for simplicity; a more
      *    accurate calc would track per-deficiency aging in a table.
           COMPUTE WS-AGE-DAYS = FUNCTION INTEGER-OF-DATE(CA-OPEN-DATE)
                              -  FUNCTION INTEGER-OF-DATE(CA-CLOSE-DATE)
           IF WS-AGE-DAYS > 1
              COMPUTE WS-CAP = WS-DEF * CFG-UNDR-CAP-PCT / 100
           ELSE
              MOVE 0 TO WS-CAP
           END-IF

           ADD WS-DEF TO LA-UNDR-DEFICIENCY
           ADD WS-CAP TO LA-CAP-CHARGE
           .
