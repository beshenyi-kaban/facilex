       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACFEES.
      ******************************************************************
      *  FACFEES - Periodic fee billing.                                *
      *                                                                 *
      *  At the end of each fee period (typically quarterly) emit a     *
      *  FEEB transaction for the accumulated fee accruals booked       *
      *  by FACACCR during that period.  This crystallises receivables. *
      *                                                                 *
      *  An agency / administration fee is also billed flat per period  *
      *  on facilities where FAC-AGENCY-FEE-AMT > 0.                    *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FAC-MASTER ASSIGN TO FACMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS FAC-ID OF FAC-MASTER-REC
                  FILE STATUS  IS WS-FM-STATUS.
           SELECT TRAN-OUT ASSIGN TO TRANOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-TO-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  FAC-MASTER.
           COPY FACMAST.
       FD  TRAN-OUT.
           COPY FACTRAN.

       WORKING-STORAGE SECTION.
       01  WS-FM-STATUS         PIC X(02).
       01  WS-TO-STATUS         PIC X(02).
       01  WS-EOF               PIC X VALUE 'N'.
           88  END-OF-MASTER    VALUE 'Y'.
       01  WS-BIZDATE           PIC 9(08).
       01  WS-AGENCY            PIC S9(13)V99 COMP-3.
       01  WS-ACCRUED-FEES      PIC S9(13)V99 COMP-3.

       LINKAGE SECTION.
       01  LK-BIZDATE           PIC 9(08).

       PROCEDURE DIVISION USING LK-BIZDATE.
       MAIN-CTRL.
           MOVE LK-BIZDATE TO WS-BIZDATE
           OPEN I-O    FAC-MASTER
                OUTPUT TRAN-OUT
           PERFORM 0100-INIT
           PERFORM 0200-PROC UNTIL END-OF-MASTER
           CLOSE FAC-MASTER TRAN-OUT
           GOBACK.

       0100-INIT.
           MOVE LOW-VALUES TO FAC-ID OF FAC-MASTER-REC
           START FAC-MASTER KEY >= FAC-ID OF FAC-MASTER-REC.

       0200-PROC.
           READ FAC-MASTER NEXT
              AT END SET END-OF-MASTER TO TRUE
           END-READ
           IF NOT END-OF-MASTER
              IF FAC-NEXT-PMT-DATE = WS-BIZDATE
                 PERFORM 1000-BILL-FEES
              END-IF
           END-IF.

       1000-BILL-FEES.
      *    Sum of accrued fees is fetched from the FACAGE service.    *
           CALL 'FACAGE ' USING FAC-ID OF FAC-MASTER-REC
                                WS-ACCRUED-FEES
           IF WS-ACCRUED-FEES > 0
              PERFORM 1100-WRITE-FEEB USING WS-ACCRUED-FEES 'CMT '
           END-IF
           IF FAC-AGENCY-FEE-AMT > 0
              MOVE FAC-AGENCY-FEE-AMT TO WS-AGENCY
              PERFORM 1100-WRITE-FEEB USING WS-AGENCY 'AGN '
           END-IF
           PERFORM 1500-ROLL-NEXT.

       1100-WRITE-FEEB.
           MOVE FAC-ID OF FAC-MASTER-REC TO TRN-FAC-ID
           MOVE WS-BIZDATE      TO TRN-EFF-DATE
           MOVE WS-BIZDATE      TO TRN-VAL-DATE
           MOVE 'FEEB'          TO TRN-TYPE
           MOVE FAC-CURRENCY    TO TRN-CURRENCY
           MOVE WS-ACCRUED-FEES TO TRN-AMOUNT
           MOVE 'BTCH'          TO TRN-SOURCE
           WRITE FAC-TRAN-REC.

      *=================================================================
      *  1500-ROLL-NEXT  Advance NEXT-PMT-DATE per FAC-PMT-FREQ        *
      *=================================================================
       1500-ROLL-NEXT.
           EVALUATE FAC-PMT-FREQ
               WHEN '1M'
                    COMPUTE FAC-NEXT-PMT-DATE = FAC-NEXT-PMT-DATE + 30
               WHEN '3M'
                    COMPUTE FAC-NEXT-PMT-DATE = FAC-NEXT-PMT-DATE + 90
               WHEN '6M'
                    COMPUTE FAC-NEXT-PMT-DATE = FAC-NEXT-PMT-DATE + 180
               WHEN '1Y'
                    COMPUTE FAC-NEXT-PMT-DATE = FAC-NEXT-PMT-DATE + 365
           END-EVALUATE
           REWRITE FAC-MASTER-REC.

       END PROGRAM FACFEES.
