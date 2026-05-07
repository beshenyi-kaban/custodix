      ******************************************************************
      *  CUSTCFG  -- compile-time configuration & regulatory constants. *
      *                                                                 *
      *  These values are jurisdictional / policy in nature.  Treat the *
      *  copybook as the single source of truth and rebuild every       *
      *  module that includes it whenever a value here changes.         *
      ******************************************************************
       01  CUST-CONFIG.
      *  Target Residual Interest (TRI) policy buffer, expressed as a
      *  percent of the aggregate undermargined deficiency.  Firm
      *  policy 1.11(e)(3); commonly 110% during ramp-up.
           05  CFG-TRI-BUFFER-PCT   PIC 9(03)V9(4) COMP-3 VALUE 110.0000.
      *  Day-count convention used for residual interest accrual on
      *  segregated investment income.  ACT/360 per CFTC guidance.
           05  CFG-DCC-DAYS         PIC 9(04)      VALUE 365.
      *  Maximum permissible time-to-maturity for 1.25 investments
      *  (in days, weighted-average basis).
           05  CFG-MAX-WAM-DAYS     PIC 9(04)      VALUE 60.
      *  Capital charge percentage applied to undermargined customer
      *  amounts under Reg 1.17(c)(5)(viii).
           05  CFG-UNDR-CAP-PCT     PIC 9(03)V9(4) COMP-3 VALUE 100.0000.
      *  FX rounding scale used when revaluing 30.7 secured amounts.
           05  CFG-FX-SCALE         PIC 9(02)      VALUE 02.
      *  GL company code for the FCM legal entity.
           05  CFG-GL-COMPANY       PIC X(04)      VALUE 'FCM1'.
      *  GL accounts (mapped to Chart of Accounts elsewhere).
           05  CFG-GL-CUST-SEG      PIC X(12)      VALUE '110100000000'.
           05  CFG-GL-CUST-PAY      PIC X(12)      VALUE '210100000000'.
           05  CFG-GL-LSOC-COL      PIC X(12)      VALUE '110200000000'.
           05  CFG-GL-LSOC-PAY      PIC X(12)      VALUE '210200000000'.
           05  CFG-GL-30-7          PIC X(12)      VALUE '110300000000'.
           05  CFG-GL-30-7-PAY      PIC X(12)      VALUE '210300000000'.
           05  CFG-GL-RESIDUAL      PIC X(12)      VALUE '310500000000'.
           05  CFG-GL-CAP-CHARGE    PIC X(12)      VALUE '320600000000'.
           05  CFG-GL-FX-PNL        PIC X(12)      VALUE '410100000000'.
