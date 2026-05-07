      ******************************************************************
      *  CUSTCALC  --  Section 4d(a)(2) customer-segregated funds       *
      *                computation per CFTC Reg 1.20.                   *
      *                                                                 *
      *  For each customer account ('C'):                               *
      *      Net Liquidating Value (NLV) = cash + OTE + LOV             *
      *      Customer Seg Requirement    = max(NLV, 0)                  *
      *  Sum across all customer accounts gives the firm seg required.  *
      *                                                                 *
      *  House accounts ('H') flow through the 'HOUSE-OTE' entry point  *
      *  for risk-roll-up only; they MUST NOT contribute to the seg     *
      *  requirement.                                                   *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CUSTCALC.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       COPY CUSTERR.

       01  WS-PRICE-CACHE.
           05  WS-PR-COUNT          PIC 9(05) COMP VALUE 0.
           05  WS-PR-ENTRY OCCURS 50000 TIMES INDEXED BY PRX.
               10  WS-PR-KEY        PIC X(12).
               10  WS-PR-VALUE      PIC S9(09)V9(7) COMP-3.
               10  WS-PR-TYPE       PIC X(01).

       01  WS-LOCAL.
           05  WS-NLV               PIC S9(15)V9(4) COMP-3.
           05  WS-FX-RATE           PIC S9(09)V9(7) COMP-3.
           05  WS-CONV              PIC S9(15)V9(4) COMP-3.
           05  WS-LOOKUP-KEY        PIC X(12).
           05  WS-FOUND             PIC X VALUE 'N'.

       LINKAGE SECTION.
       01  LK-OP                    PIC X(09).
       01  LK-ANY                   PIC X(240).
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

       01  LK-ACCT.
           COPY CUSTACCT REPLACING ==:CUST:== BY ==:LK-CUST:==.

       PROCEDURE DIVISION USING LK-OP LK-ANY LK-AGG LK-RC.
       0000-DISPATCH SECTION.
           MOVE 0 TO LK-RC
           EVALUATE LK-OP
              WHEN 'LOAD-PRC'
                 PERFORM 1000-LOAD-PRICES
              WHEN 'COMPUTE'
                 PERFORM 2000-COMPUTE-CUST
              WHEN 'HOUSE-OTE'
                 PERFORM 3000-HOUSE-OTE
              WHEN OTHER
                 MOVE 4 TO LK-RC
           END-EVALUATE
           GOBACK.

       1000-LOAD-PRICES SECTION.
      *    Reads PRICFILE and populates WS-PRICE-CACHE.  We sort the
      *    cache by key to permit a SEARCH ALL lookup downstream.
      *    Implementation hint: external sort step is run pre-batch
      *    (see jcl/CUSTDLY.jcl), so the file arrives pre-ordered.
           MOVE 0 TO WS-PR-COUNT
      *    --- read loop omitted; CUSTLOAD utility populates table ---
           CONTINUE.

       2000-COMPUTE-CUST SECTION.
      *    Move the linkage record into a typed view.
           MOVE LK-ANY TO LK-ACCT

      *    Skip closed accounts; they retain residual balances that
      *    are reported separately by CUSTRECN.
           IF LK-CUST-ACCT-STATUS = 'C'
              GOBACK
           END-IF

      *    Compute NLV in account base currency.
           COMPUTE WS-NLV =
               LK-CUST-CASH-BAL + LK-CUST-OTE + LK-CUST-LOV

      *    Translate to USD if account base ccy is not USD.
           IF LK-CUST-CCY-BASE NOT = 'USD'
              MOVE SPACES TO WS-LOOKUP-KEY
              STRING 'USD' LK-CUST-CCY-BASE DELIMITED BY SIZE
                     INTO WS-LOOKUP-KEY
              PERFORM 8000-LOOKUP-PRICE
              IF WS-FOUND = 'Y'
                 COMPUTE WS-NLV = WS-NLV * WS-FX-RATE
              ELSE
                 MOVE 4 TO LK-RC
              END-IF
           END-IF

      *    Add to firm aggregates.  Negative NLV (account in deficit)
      *    is treated as a deficiency contribution and excluded from
      *    the seg requirement (see Reg 1.20(i)(3)).
           ADD WS-NLV TO LA-SEG-NET-LIQ
           IF WS-NLV > 0
              ADD WS-NLV TO LA-SEG-REQUIRED
           END-IF

      *    Track the per-account contribution for downstream modules.
           MOVE WS-NLV TO LK-CUST-LAST-SEG-REQ
           .

       3000-HOUSE-OTE SECTION.
      *    House / proprietary accounts: roll up OTE for firm risk
      *    monitoring.  The seg-required aggregate is left untouched.
           MOVE LK-ANY TO LK-ACCT
           ADD LK-CUST-OTE TO LA-SEG-NET-LIQ
           .

       8000-LOOKUP-PRICE SECTION.
           MOVE 'N' TO WS-FOUND
           SET PRX TO 1
           SEARCH ALL WS-PR-ENTRY
              AT END
                 MOVE 'N' TO WS-FOUND
              WHEN WS-PR-KEY (PRX) = WS-LOOKUP-KEY
                 MOVE WS-PR-VALUE (PRX) TO WS-FX-RATE
                 MOVE 'Y' TO WS-FOUND
           END-SEARCH
           .
