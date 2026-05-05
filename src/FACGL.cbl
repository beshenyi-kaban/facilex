       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACGL.
      ******************************************************************
      *  FACGL  -  Build double-entry GL journal from FACTRAN journal. *
      *                                                                *
      *  Account map (LCY company 'B001'):                             *
      *      DRAW   Dr  140-LOAN-PRINCIPAL    Cr 100-CASH              *
      *      REPP   Dr  100-CASH              Cr 140-LOAN-PRINCIPAL    *
      *      ACCR   Dr  150-INT-RECEIVABLE    Cr 410-INT-INCOME        *
      *      REPI   Dr  100-CASH              Cr 150-INT-RECEIVABLE    *
      *      FEEB   Dr  155-FEE-RECEIVABLE    Cr 420-FEE-INCOME        *
      *      REPF   Dr  100-CASH              Cr 155-FEE-RECEIVABLE    *
      *      PIK    Dr  140-LOAN-PRINCIPAL    Cr 410-INT-INCOME        *
      *      WAIV   Dr  430-WRITE-OFF         Cr 150-INT-RECEIVABLE    *
      *      FXRV   per FX-revaluation rules (see §FX-REVAL.MD)        *
      *                                                                *
      *  All postings written in the original currency; FX revaluation *
      *  to LCY ('USD') uses the daily mid-rate from FXTBL.            *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT TRAN-IN ASSIGN TO TRANIN
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-TI-STATUS.
           SELECT GL-OUT  ASSIGN TO GLOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-GL-STATUS.
           SELECT FX-TBL  ASSIGN TO FXTBL
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS RANDOM
                  RECORD KEY   IS FX-KEY
                  FILE STATUS  IS WS-FX-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  TRAN-IN.
           COPY FACTRAN.
       FD  GL-OUT.
           COPY FACGLREC.
       FD  FX-TBL.
       01  FX-REC.
           05  FX-KEY.
              10  FX-DATE      PIC 9(08).
              10  FX-FROM      PIC X(03).
              10  FX-TO        PIC X(03).
           05  FX-MID-RATE     PIC S9(05)V9(6) COMP-3.
           05  FX-FILLER       PIC X(20).

       WORKING-STORAGE SECTION.
       01  WS-TI-STATUS         PIC X(02).
       01  WS-GL-STATUS         PIC X(02).
       01  WS-FX-STATUS         PIC X(02).

       01  WS-MAP.
           05  WS-DR-ACCT       PIC X(12).
           05  WS-CR-ACCT       PIC X(12).
           05  WS-NARR          PIC X(50).
           05  WS-AMT-LCY       PIC S9(13)V99 COMP-3.
           05  WS-FX-RATE       PIC S9(05)V9(6) COMP-3.

       01  WS-EOF               PIC X VALUE 'N'.
           88  END-OF-TRAN      VALUE 'Y'.
       01  WS-JRNL              PIC 9(16) VALUE 0.

       01  WS-COMPANY           PIC X(04) VALUE 'B001'.
       01  WS-LCY               PIC X(03) VALUE 'USD'.

       PROCEDURE DIVISION.
       MAIN-CTRL.
           OPEN INPUT  TRAN-IN FX-TBL
                OUTPUT GL-OUT
           PERFORM 0200-READ
           PERFORM 1000-PROC UNTIL END-OF-TRAN
           CLOSE TRAN-IN FX-TBL GL-OUT
           GOBACK.

       0200-READ.
           READ TRAN-IN
              AT END SET END-OF-TRAN TO TRUE
           END-READ.

       1000-PROC.
           PERFORM 1100-MAP
           IF WS-DR-ACCT NOT = SPACES
              PERFORM 1200-FX
              PERFORM 1300-WRITE-DR
              PERFORM 1310-WRITE-CR
           END-IF
           PERFORM 0200-READ.

       1100-MAP.
           MOVE SPACES TO WS-DR-ACCT WS-CR-ACCT WS-NARR
           EVALUATE TRN-TYPE
               WHEN 'DRAW'
                    MOVE '140-LOAN-PR ' TO WS-DR-ACCT
                    MOVE '100-CASH    ' TO WS-CR-ACCT
                    MOVE 'Drawdown'     TO WS-NARR
               WHEN 'REPP'
                    MOVE '100-CASH    ' TO WS-DR-ACCT
                    MOVE '140-LOAN-PR ' TO WS-CR-ACCT
                    MOVE 'Principal repayment' TO WS-NARR
               WHEN 'ACCR'
                    MOVE '150-INT-RCV ' TO WS-DR-ACCT
                    MOVE '410-INT-INC ' TO WS-CR-ACCT
                    MOVE 'Interest accrual' TO WS-NARR
               WHEN 'REPI'
                    MOVE '100-CASH    ' TO WS-DR-ACCT
                    MOVE '150-INT-RCV ' TO WS-CR-ACCT
                    MOVE 'Interest paid'  TO WS-NARR
               WHEN 'FEEB'
                    MOVE '155-FEE-RCV ' TO WS-DR-ACCT
                    MOVE '420-FEE-INC ' TO WS-CR-ACCT
                    MOVE 'Fee billed'    TO WS-NARR
               WHEN 'REPF'
                    MOVE '420-FEE-INC ' TO WS-DR-ACCT
                    MOVE '100-CASH    ' TO WS-CR-ACCT
                    MOVE 'Fee paid'      TO WS-NARR
               WHEN 'PIK '
                    MOVE '140-LOAN-PR ' TO WS-DR-ACCT
                    MOVE '410-INT-INC ' TO WS-CR-ACCT
                    MOVE 'PIK capitalisation' TO WS-NARR
               WHEN OTHER CONTINUE
           END-EVALUATE.

      *=================================================================
      *  1200-FX  -- look up FX rate and convert to LCY                *
      *=================================================================
       1200-FX.
           IF TRN-CURRENCY = WS-LCY
              MOVE 1 TO WS-FX-RATE
              MOVE TRN-AMOUNT TO WS-AMT-LCY
              EXIT PARAGRAPH
           END-IF
           MOVE TRN-EFF-DATE TO FX-DATE
           MOVE TRN-CURRENCY TO FX-FROM
           MOVE WS-LCY       TO FX-TO
           READ FX-TBL
              INVALID KEY
                 MOVE 1 TO WS-FX-RATE
           END-READ
           COMPUTE WS-AMT-LCY ROUNDED = TRN-AMOUNT / WS-FX-RATE.

       1300-WRITE-DR.
           ADD 1 TO WS-JRNL
           MOVE WS-JRNL          TO GL-JRNL-ID
           MOVE TRN-EFF-DATE     TO GL-EFF-DATE
           MOVE TRN-EFF-DATE     TO GL-POST-DATE
           MOVE WS-COMPANY       TO GL-COMPANY
           MOVE WS-DR-ACCT       TO GL-ACCOUNT
           MOVE TRN-CURRENCY     TO GL-CURRENCY
           MOVE 'D'              TO GL-DR-CR
           MOVE WS-AMT-LCY       TO GL-AMOUNT-LCY
           MOVE TRN-AMOUNT       TO GL-AMOUNT-CCY
           MOVE WS-FX-RATE       TO GL-FX-RATE
           MOVE TRN-FAC-ID       TO GL-FAC-ID
           MOVE TRN-LENDER-ID    TO GL-LENDER-ID
           MOVE TRN-SEQ-NO       TO GL-SRC-TRN-SEQ
           MOVE WS-NARR          TO GL-NARRATIVE
           WRITE FAC-GL-REC.

       1310-WRITE-CR.
           MOVE WS-CR-ACCT       TO GL-ACCOUNT
           MOVE 'C'              TO GL-DR-CR
           WRITE FAC-GL-REC.

       END PROGRAM FACGL.
