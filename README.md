CUSTODIX
========

Daily customer-segregated funds computation engine for U.S. Futures
Commission Merchants (FCMs).  Implements the daily Statement of
Segregation Requirements per CFTC Regulations:

   * 17 CFR 1.20 / 1.32  -- Section 4d(a)(2) customer segregated
                             (domestic futures & options on futures).
   * 17 CFR 22.2  / 22.3 -- Cleared swaps customer collateral (LSOC).
   * 17 CFR 30.7         -- Foreign futures and options secured amount.
   * 17 CFR 1.11(e)(3)   -- Residual interest target methodology.

The library is a batch sub-system designed to run nightly on z/OS or
GnuCOBOL on Linux.  Output is the regulatory Statement of Segregation
plus a balanced double-entry journal feed for the General Ledger.

-------------------------------------------------------------------
MODULE LAYOUT
-------------------------------------------------------------------

   src/CUSTMAIN.cob   driver / orchestration
   src/CUSTCALC.cob   1.20 daily seg computation
   src/CUSTLSOC.cob   Part 22 LSOC cleared-swaps computation
   src/CUSTSECF.cob   30.7 foreign-secured computation
   src/CUSTRESI.cob   residual-interest target & TRI alert
   src/CUSTUNDR.cob   under-margined account deficiency
   src/CUSTFXRV.cob   foreign currency revaluation
   src/CUSTGLPO.cob   GL journal posting (double-entry)
   src/CUSTRECN.cob   depository / custodian reconciliation
   src/CUSTAUDT.cob   immutable audit log writer
   src/CUSTROUN.cob   monetary rounding utilities (half-even)
   src/CUSTDATE.cob   business-date / settlement-date math
   src/CUSTFMT.cob    report formatter (Statement of Segregation)

   copybooks/         shared record layouts
   jcl/               z/OS JCL for nightly + month-end
   data/              sample input flat files
   tests/             expected-result fixtures

-------------------------------------------------------------------
BUILD
-------------------------------------------------------------------

GnuCOBOL 3.x:

   make all          -- compiles every program
   make sample       -- runs the daily batch against data/
   make tests        -- runs the regression fixtures

z/OS Enterprise COBOL 6.x: see jcl/CUSTBLD.jcl.

-------------------------------------------------------------------
INPUT FILES
-------------------------------------------------------------------

   ACCTMSTR  customer account master (LSEQ, F 240)
   POSNFILE  end-of-day open positions, by account (VSAM KSDS)
   PRICFILE  EOD settlement prices and FX rates (LSEQ, F 80)
   GLCOA     GL chart of accounts (LSEQ, F 120)
   SEGDPST   depository balance confirmations (LSEQ, F 160)

Outputs ACCTRPT, GLFEED, AUDITLOG, SEGSTMT.

-------------------------------------------------------------------
NUMERIC CONVENTIONS
-------------------------------------------------------------------

All monetary fields are PIC S9(13)V9(2) COMP-3 unless otherwise
noted.  Rates are S9(3)V9(7) COMP-3.  FX is quoted USD per 1 unit
of foreign currency (i.e. the foreign currency is the base).

Rounding follows banker's rounding (half-even) at every aggregation
boundary, with intermediate calculations carried at full precision.
