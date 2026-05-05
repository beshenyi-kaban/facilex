      ******************************************************************
      *  FACGLREC - General-ledger journal output record               *
      *  Double-entry: every batch must net to zero by currency.       *
      ******************************************************************
       01  FAC-GL-REC.
           05  GL-JRNL-ID               PIC X(16).
           05  GL-EFF-DATE              PIC 9(08).
           05  GL-POST-DATE             PIC 9(08).
           05  GL-COMPANY               PIC X(04).
           05  GL-ACCOUNT               PIC X(12).
           05  GL-COST-CENTRE           PIC X(06).
           05  GL-PRODUCT               PIC X(04).
           05  GL-CURRENCY              PIC X(03).
           05  GL-DR-CR                 PIC X(01).
      *        D = debit, C = credit
           05  GL-AMOUNT-LCY            PIC S9(13)V99 COMP-3.
           05  GL-AMOUNT-CCY            PIC S9(13)V99 COMP-3.
           05  GL-FX-RATE               PIC S9(05)V9(6) COMP-3.
           05  GL-FAC-ID                PIC X(12).
           05  GL-LENDER-ID             PIC X(10).
           05  GL-SRC-TRN-SEQ           PIC 9(12).
           05  GL-NARRATIVE             PIC X(50).
           05  GL-FILLER                PIC X(16).
