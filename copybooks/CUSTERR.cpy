      ******************************************************************
      *  CUSTERR  -- shared error / return-code constants.              *
      ******************************************************************
       01  CUST-RC.
           05  RC-OK                PIC 9(04) VALUE 0000.
           05  RC-WARN              PIC 9(04) VALUE 0004.
           05  RC-ERROR             PIC 9(04) VALUE 0008.
           05  RC-FATAL             PIC 9(04) VALUE 0016.

       01  CUST-ERRCODE.
           05  ERR-NONE             PIC X(06) VALUE 'CUS000'.
           05  ERR-FILE-OPEN        PIC X(06) VALUE 'CUS101'.
           05  ERR-FILE-READ        PIC X(06) VALUE 'CUS102'.
           05  ERR-FILE-WRITE       PIC X(06) VALUE 'CUS103'.
           05  ERR-BAD-RECORD       PIC X(06) VALUE 'CUS104'.
           05  ERR-MISSING-PRICE    PIC X(06) VALUE 'CUS201'.
           05  ERR-MISSING-FX       PIC X(06) VALUE 'CUS202'.
           05  ERR-MISSING-COA      PIC X(06) VALUE 'CUS203'.
           05  ERR-NEG-EQUITY       PIC X(06) VALUE 'CUS301'.
           05  ERR-OVER-DEFICIT     PIC X(06) VALUE 'CUS302'.
           05  ERR-GL-OUT-OF-BAL    PIC X(06) VALUE 'CUS401'.
           05  ERR-DEPO-MISMATCH    PIC X(06) VALUE 'CUS402'.
           05  ERR-INTERNAL         PIC X(06) VALUE 'CUS999'.
