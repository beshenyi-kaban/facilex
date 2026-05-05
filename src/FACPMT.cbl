       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACPMT.
      ******************************************************************
      *  FACPMT  -  Payment application via the facility waterfall.   *
      *                                                                *
      *  Standard credit-agreement order of application is:            *
      *      1. Costs / expenses / indemnities                         *
      *      2. Fees (commitment, utilisation, agency, LC, other)      *
      *      3. Default interest                                       *
      *      4. Accrued interest                                       *
      *      5. Principal                                              *
      *      6. Other obligations                                      *
      *                                                                *
      *  When applying to principal, scheduled amortisation is paid    *
      *  before any voluntary prepayment; prepayments reduce the       *
      *  next-scheduled instalment first ("in inverse order of         *
      *  maturity") -- see §2.05(c) of the LSTA standard term sheet.   *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FAC-MASTER ASSIGN TO FACMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS FAC-ID OF FAC-MASTER-REC
                  FILE STATUS  IS WS-FM-STATUS.
           SELECT PMT-IN ASSIGN TO PMTIN
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-PI-STATUS.
           SELECT TRAN-OUT ASSIGN TO TRANOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-TO-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  FAC-MASTER.
           COPY FACMAST.

       FD  PMT-IN.
       01  PMT-REC.
           05  PMT-FAC-ID       PIC X(12).
           05  PMT-VAL-DATE     PIC 9(08).
           05  PMT-CURRENCY     PIC X(03).
           05  PMT-AMOUNT       PIC S9(13)V99 COMP-3.
           05  PMT-INSTRUCTION  PIC X(04).
      *        AUTO = waterfall, MAND = mandatory prepayment,
      *        VOL  = voluntary prepayment, FEE  = direct fee pay
           05  PMT-REF          PIC X(20).

       FD  TRAN-OUT.
           COPY FACTRAN.

       WORKING-STORAGE SECTION.
       01  WS-FM-STATUS         PIC X(02).
       01  WS-PI-STATUS         PIC X(02).
       01  WS-TO-STATUS         PIC X(02).

       01  WS-BUCKETS.
           05  WS-DUE-EXP       PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-DUE-FEE       PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-DUE-DFI       PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-DUE-INT       PIC S9(13)V99 COMP-3 VALUE 0.
           05  WS-DUE-PRN       PIC S9(13)V99 COMP-3 VALUE 0.

       01  WS-WORK.
           05  WS-REMAIN        PIC S9(13)V99 COMP-3.
           05  WS-APPLY         PIC S9(13)V99 COMP-3.
           05  WS-EOF           PIC X VALUE 'N'.
              88  END-OF-PMT    VALUE 'Y'.

       COPY FACERR.

       PROCEDURE DIVISION.
       MAIN-CTRL.
           OPEN INPUT  PMT-IN
                I-O    FAC-MASTER
                OUTPUT TRAN-OUT
           PERFORM 0200-READ-PMT
           PERFORM 1000-PROCESS UNTIL END-OF-PMT
           CLOSE PMT-IN FAC-MASTER TRAN-OUT
           GOBACK.

       0200-READ-PMT.
           READ PMT-IN
              AT END SET END-OF-PMT TO TRUE
           END-READ.

       1000-PROCESS.
           MOVE PMT-FAC-ID TO FAC-ID OF FAC-MASTER-REC
           READ FAC-MASTER
              KEY IS FAC-ID OF FAC-MASTER-REC
              INVALID KEY
                  DISPLAY 'FACPMT: facility not found ' PMT-FAC-ID
                  GO TO 1900-NEXT
           END-READ
           IF FAC-CURRENCY NOT = PMT-CURRENCY
              DISPLAY 'FACPMT: ccy mismatch '
                      FAC-CURRENCY ' vs ' PMT-CURRENCY
              GO TO 1900-NEXT
           END-IF
           MOVE PMT-AMOUNT TO WS-REMAIN
           PERFORM 1100-LOAD-DUE-BUCKETS

           EVALUATE PMT-INSTRUCTION
               WHEN 'AUTO' PERFORM 1200-WATERFALL
               WHEN 'MAND' PERFORM 1300-MAND-PREPAY
               WHEN 'VOL ' PERFORM 1400-VOL-PREPAY
               WHEN 'FEE ' PERFORM 1500-DIRECT-FEE
           END-EVALUATE

           REWRITE FAC-MASTER-REC
       1900-NEXT.
           PERFORM 0200-READ-PMT.

      *=================================================================
      *  1100-LOAD-DUE-BUCKETS                                         *
      *  Reads the open accruals subledger to populate the due buckets.*
      *  For brevity in this extract, only interest is computed live;  *
      *  fees & default-interest are read from the accrual journal.    *
      *=================================================================
       1100-LOAD-DUE-BUCKETS.
           CALL 'FACAGE ' USING FAC-ID OF FAC-MASTER-REC
                                WS-DUE-EXP WS-DUE-FEE
                                WS-DUE-DFI WS-DUE-INT
                                WS-DUE-PRN.

      *=================================================================
      *  1200-WATERFALL                                                *
      *=================================================================
       1200-WATERFALL.
           PERFORM 1210-APPLY USING WS-DUE-EXP 'EXP '
           PERFORM 1210-APPLY USING WS-DUE-FEE 'REPF'
           PERFORM 1210-APPLY USING WS-DUE-DFI 'REPF'
           PERFORM 1210-APPLY USING WS-DUE-INT 'REPI'
           PERFORM 1210-APPLY USING WS-DUE-PRN 'REPP'
           IF WS-REMAIN > 0
      *       residual treated as principal prepayment
              PERFORM 1400-VOL-PREPAY
           END-IF.

       1210-APPLY USING P-DUE P-TYPE.
           IF WS-REMAIN <= 0 OR P-DUE <= 0
               EXIT PARAGRAPH
           END-IF
           IF WS-REMAIN >= P-DUE
              MOVE P-DUE TO WS-APPLY
           ELSE
              MOVE WS-REMAIN TO WS-APPLY
           END-IF
           SUBTRACT WS-APPLY FROM WS-REMAIN
           SUBTRACT WS-APPLY FROM P-DUE
           MOVE FAC-ID OF FAC-MASTER-REC TO TRN-FAC-ID
           MOVE PMT-VAL-DATE             TO TRN-EFF-DATE
           MOVE PMT-VAL-DATE             TO TRN-VAL-DATE
           MOVE P-TYPE                   TO TRN-TYPE
           MOVE FAC-CURRENCY             TO TRN-CURRENCY
           MOVE WS-APPLY                 TO TRN-AMOUNT
           MOVE 'ONLN'                   TO TRN-SOURCE
           WRITE FAC-TRAN-REC
           IF P-TYPE = 'REPP'
              SUBTRACT WS-APPLY FROM FAC-OUTSTANDING-AMT
              IF FAC-PAST-DUE-PRINCIPAL > 0
                  IF WS-APPLY > FAC-PAST-DUE-PRINCIPAL
                      MOVE 0 TO FAC-PAST-DUE-PRINCIPAL
                      MOVE 'N' TO FAC-PAST-DUE-FLAG
                  ELSE
                      SUBTRACT WS-APPLY FROM FAC-PAST-DUE-PRINCIPAL
                  END-IF
              END-IF
           END-IF.

       1300-MAND-PREPAY.
      *    Mandatory prepayment - principal-only, no fee/int crowding *
           PERFORM 1210-APPLY USING WS-REMAIN 'REPP'.

       1400-VOL-PREPAY.
      *    Voluntary prepayment.  Reduces the latest scheduled        *
      *    instalment first (LSTA: "applied to scheduled instalments  *
      *    in inverse order of maturity"), so we just decrement the   *
      *    facility outstanding here; FACSCHED rebuilds the schedule. *
           IF WS-REMAIN > 0
              SUBTRACT WS-REMAIN FROM FAC-OUTSTANDING-AMT
              MOVE FAC-ID OF FAC-MASTER-REC TO TRN-FAC-ID
              MOVE PMT-VAL-DATE             TO TRN-EFF-DATE
              MOVE PMT-VAL-DATE             TO TRN-VAL-DATE
              MOVE 'REPP'                   TO TRN-TYPE
              MOVE FAC-CURRENCY             TO TRN-CURRENCY
              MOVE WS-REMAIN                TO TRN-AMOUNT
              MOVE 'ONLN'                   TO TRN-SOURCE
              WRITE FAC-TRAN-REC
              MOVE 0 TO WS-REMAIN
           END-IF.

       1500-DIRECT-FEE.
           MOVE FAC-ID OF FAC-MASTER-REC TO TRN-FAC-ID
           MOVE PMT-VAL-DATE             TO TRN-EFF-DATE
           MOVE 'REPF'                   TO TRN-TYPE
           MOVE FAC-CURRENCY             TO TRN-CURRENCY
           MOVE WS-REMAIN                TO TRN-AMOUNT
           WRITE FAC-TRAN-REC
           MOVE 0 TO WS-REMAIN.

       END PROGRAM FACPMT.
