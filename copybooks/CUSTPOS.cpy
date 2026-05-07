      ******************************************************************
      *  CUSTPOS  -- end-of-day open position record.                   *
      *                                                                 *
      *  One record per <account, contract> pair.  Long positions are   *
      *  stored as positive net qty, shorts as negative net qty.        *
      ******************************************************************
       01  CUST-POS-REC.
           05  CP-ACCT-NUMBER       PIC X(12).
           05  CP-CONTRACT-CODE     PIC X(12).
           05  CP-EXCHANGE          PIC X(04).
           05  CP-PRODUCT-TYPE      PIC X(01).
      *        'F' = future       'O' = option-on-future
      *        'S' = cleared swap 'P' = physical/EFP
           05  CP-NET-QTY           PIC S9(09)      COMP-3.
           05  CP-AVG-PRICE         PIC S9(09)V9(6) COMP-3.
           05  CP-SETT-PRICE        PIC S9(09)V9(6) COMP-3.
           05  CP-CONTRACT-MULT     PIC 9(07)V9(4)  COMP-3.
           05  CP-INIT-MARGIN       PIC S9(11)V9(2) COMP-3.
           05  CP-MAINT-MARGIN      PIC S9(11)V9(2) COMP-3.
           05  CP-CCY               PIC X(03).
      *  CP-SEG-CLASS mirrors the account class at trade origination.
      *  In LSOC, customer-segregated and cleared-swap collateral may
      *  not be commingled across classes.
           05  CP-SEG-CLASS         PIC X(01).
           05  CP-EXPIRY            PIC 9(08).
           05  CP-OPEN-DATE         PIC 9(08).
           05  CP-FILLER            PIC X(20).
