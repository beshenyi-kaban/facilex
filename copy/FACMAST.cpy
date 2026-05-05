      ******************************************************************
      *  FACMAST  -  Facility master record (VSAM KSDS, key = FAC-ID)  *
      *                                                                *
      *  Length : 512 bytes fixed.  EBCDIC.  CCSID 1047.               *
      *  Versioned via FAC-REC-VER; readers must reject newer versions.*
      *  COMP-3 used for monetary fields; COMP for counters.           *
      ******************************************************************
       01  FAC-MASTER-REC.
           05  FAC-ID                   PIC X(12).
           05  FAC-REC-VER              PIC 9(02)        VALUE 03.
           05  FAC-BORROWER-ID          PIC X(10).
           05  FAC-AGENT-ID             PIC X(10).
           05  FAC-PRODUCT-CD           PIC X(04).
      *        RC = Revolver, TA = Term Loan A, TB = Term Loan B,
      *        DD = Delayed-Draw TL, SW = Swing Line, LC = LC subfacility
           05  FAC-CURRENCY             PIC X(03).
           05  FAC-COMMIT-AMT           PIC S9(13)V99 COMP-3.
           05  FAC-OUTSTANDING-AMT      PIC S9(13)V99 COMP-3.
           05  FAC-LC-OUTSTANDING       PIC S9(13)V99 COMP-3.

      *    --------- Pricing -------------------------------------------
           05  FAC-RATE-OPT             PIC X(04).
      *        SOFR / TSOF / EURI / SONI / TONA / FIXD / PRIM / BASE
           05  FAC-SPREAD-BPS           PIC S9(05)V99 COMP-3.
           05  FAC-FIXED-RATE           PIC S9(03)V9(6) COMP-3.
           05  FAC-FLOOR-BPS            PIC S9(05)V99 COMP-3.
           05  FAC-PRICING-GRID-ID      PIC X(08).

      *    --------- Day count / roll convention -----------------------
           05  FAC-DAY-COUNT            PIC X(06).
      *        AC360, AC365, 30360, 30E36, ACACT
           05  FAC-ROLL-CONV            PIC X(04).
      *        F   = Following
      *        MF  = Modified Following  (roll back if next month)
      *        P   = Preceding
      *        EOM = End of Month
           05  FAC-PMT-FREQ             PIC X(02).
      *        1M / 3M / 6M / 1Y / IM (interest at maturity)
           05  FAC-COMPOUND-METHOD      PIC X(04).
      *        DAIL = compounded daily SOFR
      *        SAVE = simple average of observation period
      *        TERM = term-rate (no compounding)
           05  FAC-LOOKBACK-DAYS        PIC S9(03)     COMP.
           05  FAC-OBS-SHIFT-DAYS       PIC S9(03)     COMP.

      *    --------- Fees ----------------------------------------------
           05  FAC-COMMIT-FEE-BPS       PIC S9(05)V99 COMP-3.
           05  FAC-UTIL-FEE-BPS         PIC S9(05)V99 COMP-3.
           05  FAC-FACILITY-FEE-BPS     PIC S9(05)V99 COMP-3.
           05  FAC-AGENCY-FEE-AMT       PIC S9(09)V99 COMP-3.
           05  FAC-DEFAULT-MARGIN-BPS   PIC S9(05)V99 COMP-3.

      *    --------- Dates ---------------------------------------------
           05  FAC-EFF-DATE             PIC 9(08).
           05  FAC-MATURITY-DATE        PIC 9(08).
           05  FAC-LAST-ACCRUAL-DATE    PIC 9(08).
           05  FAC-NEXT-PMT-DATE        PIC 9(08).
           05  FAC-NEXT-FIXING-DATE     PIC 9(08).

      *    --------- PIK / Capitalisation ------------------------------
           05  FAC-PIK-FLAG             PIC X(01).
           05  FAC-PIK-FREQ             PIC X(02).
           05  FAC-PIK-ACCUM            PIC S9(13)V99 COMP-3.

      *    --------- Status / Audit ------------------------------------
           05  FAC-STATUS               PIC X(02).
      *        AC=Active, MA=Matured, DF=Default, ST=Stopped accrual,
      *        CL=Closed
           05  FAC-PAST-DUE-FLAG        PIC X(01).
           05  FAC-PAST-DUE-PRINCIPAL   PIC S9(13)V99 COMP-3.
           05  FAC-LAST-MAINT-USER      PIC X(08).
           05  FAC-LAST-MAINT-TS        PIC X(26).
           05  FAC-FILLER               PIC X(64).
