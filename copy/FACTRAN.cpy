      ******************************************************************
      *  FACTRAN  -  Transaction journal record (sequential, GDG)      *
      ******************************************************************
       01  FAC-TRAN-REC.
           05  TRN-SEQ-NO               PIC 9(12).
           05  TRN-FAC-ID               PIC X(12).
           05  TRN-EFF-DATE             PIC 9(08).
           05  TRN-VAL-DATE             PIC 9(08).
           05  TRN-TYPE                 PIC X(04).
      *        DRAW = drawdown / borrowing
      *        ROLL = rate rollover / continuation
      *        CONV = conversion between rate options
      *        REPP = principal repayment
      *        REPI = interest payment
      *        REPF = fee payment
      *        ACCR = daily accrual posting
      *        FEEB = fee billing event
      *        PIK  = PIK capitalisation
      *        FXRV = FX revaluation
      *        WAIV = waiver / forgiveness
      *        DFLT = default / past-due flagging
           05  TRN-CURRENCY             PIC X(03).
           05  TRN-AMOUNT               PIC S9(13)V99 COMP-3.
           05  TRN-RATE                 PIC S9(03)V9(8) COMP-3.
           05  TRN-DAYS                 PIC S9(05)     COMP.
           05  TRN-LENDER-ID            PIC X(10).
           05  TRN-RELATED-SEQ          PIC 9(12).
           05  TRN-USER                 PIC X(08).
           05  TRN-SOURCE               PIC X(04).
      *        ONLN, BTCH, FEED, CORR
           05  TRN-NARRATIVE            PIC X(60).
           05  TRN-FILLER               PIC X(20).
