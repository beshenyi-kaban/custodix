      ******************************************************************
      *  CUSTGL  -- General Ledger journal feed record.                 *
      *                                                                 *
      *  Each business event posts one or more debit/credit pairs.      *
      *  Sum of debits MUST equal sum of credits within a journal.      *
      ******************************************************************
       01  GL-JOURNAL-REC.
           05  GL-JOURNAL-ID        PIC X(16).
           05  GL-LINE-SEQ          PIC 9(04).
           05  GL-POST-DATE         PIC 9(08).
           05  GL-VALUE-DATE        PIC 9(08).
           05  GL-COMPANY           PIC X(04).
           05  GL-ACCOUNT           PIC X(12).
           05  GL-COST-CENTER       PIC X(06).
      *  Sign convention: positive amount = debit, negative = credit.
           05  GL-AMOUNT            PIC S9(13)V9(2) COMP-3.
           05  GL-CCY               PIC X(03).
      *  When ccy <> base ledger ccy, GL-FX-RATE is the rate used to
      *  translate to base.  Translated amount is GL-AMOUNT-BASE.
           05  GL-FX-RATE           PIC S9(05)V9(7) COMP-3.
           05  GL-AMOUNT-BASE       PIC S9(13)V9(2) COMP-3.
           05  GL-SOURCE-MODULE     PIC X(08).
           05  GL-SOURCE-REF        PIC X(20).
           05  GL-NARRATIVE         PIC X(40).
           05  GL-FILLER            PIC X(20).
