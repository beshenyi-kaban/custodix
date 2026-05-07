      ******************************************************************
      *  CUSTPRIC -- price / FX rate snapshot record.                   *
      ******************************************************************
       01  CUST-PRICE-REC.
           05  PR-REC-TYPE          PIC X(01).
      *        'P' = settlement price   'F' = FX rate
           05  PR-AS-OF-DATE        PIC 9(08).
           05  PR-KEY               PIC X(12).
      *        for 'P': contract code; for 'F': ccy pair as 'USDXXX'
           05  PR-VALUE             PIC S9(09)V9(7) COMP-3.
           05  PR-SOURCE            PIC X(08).
           05  PR-FILLER            PIC X(40).
