      ******************************************************************
      *  CUSTACCT  -- customer account master record (240 bytes)        *
      *                                                                 *
      *  One record per customer trading account.  House / proprietary  *
      *  accounts share the same layout but ACCT-CLASS = 'H'.           *
      ******************************************************************
       01  CUST-ACCT-REC.
           05  CA-ACCT-NUMBER       PIC X(12).
           05  CA-ACCT-CLASS        PIC X(01).
      *        'C' = customer segregated (1.20 / Section 4d(a)(2))
      *        'S' = cleared swaps customer (Part 22 / LSOC)
      *        'F' = 30.7 foreign secured
      *        'H' = house / proprietary -- excluded from seg
           05  CA-ACCT-STATUS       PIC X(01).
      *        'A' active   'C' closed   'L' liquidating-only
           05  CA-CUST-NAME         PIC X(40).
           05  CA-OPEN-DATE         PIC 9(08).
           05  CA-CLOSE-DATE        PIC 9(08).
           05  CA-FCM-OFFICE        PIC X(04).
           05  CA-INTRO-BROKER      PIC X(08).
           05  CA-CCY-BASE          PIC X(03).
      *  Equity / cash balances.  All carried in account base ccy.
           05  CA-CASH-BAL          PIC S9(13)V9(2) COMP-3.
           05  CA-OTE               PIC S9(13)V9(2) COMP-3.
           05  CA-LOV               PIC S9(13)V9(2) COMP-3.
           05  CA-NLV               PIC S9(13)V9(2) COMP-3.
           05  CA-MARGIN-REQ        PIC S9(13)V9(2) COMP-3.
      *  Last computed seg requirement contribution (informational).
           05  CA-LAST-SEG-REQ      PIC S9(13)V9(2) COMP-3.
      *  Risk overrides; non-zero means manual override active.
           05  CA-RISK-OVERRIDE     PIC S9(09)V9(2) COMP-3.
           05  CA-OVERRIDE-EXP      PIC 9(08).
           05  CA-FILLER            PIC X(50).
