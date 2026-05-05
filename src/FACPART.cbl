       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACPART.
      ******************************************************************
      *  FACPART  -  Allocate facility-level cash and accruals to     *
      *              syndicate lenders pro-rata to LEN-LENDER-PCT.    *
      *                                                                *
      *  Pro-rata rule:                                                *
      *      lender_amt = ROUND( total * pct, 2 )                      *
      *  Rounding residual (sum of allocations vs. total) is assigned *
      *  to the lender with the LARGEST commitment so that no lender  *
      *  ever receives less than their pro-rata share.                *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FAC-LENDER ASSIGN TO FACLEND
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS LEN-FAC-LEN-KEY
                  FILE STATUS  IS WS-LEN-STATUS.
           SELECT TRAN-IN ASSIGN TO TRANIN
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-TI-STATUS.
           SELECT ALLOC-OUT ASSIGN TO ALLOCOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-AO-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  FAC-LENDER.
       01  FAC-LENDER-AREA.
           05  LEN-FAC-LEN-KEY.
              10  LEN-FAC-ID            PIC X(12).
              10  LEN-LENDER-ID         PIC X(10).
           05  FILLER PIC X(490).

       FD  TRAN-IN.
           COPY FACTRAN.

       FD  ALLOC-OUT.
       01  ALLOC-REC.
           05  AL-FAC-ID                PIC X(12).
           05  AL-LENDER-ID             PIC X(10).
           05  AL-TRN-SEQ               PIC 9(12).
           05  AL-TYPE                  PIC X(04).
           05  AL-CURRENCY              PIC X(03).
           05  AL-AMOUNT                PIC S9(13)V99 COMP-3.
           05  AL-PCT                   PIC S9(03)V9(6) COMP-3.
           05  AL-VAL-DATE              PIC 9(08).
           05  AL-FILLER                PIC X(20).

       WORKING-STORAGE SECTION.
       01  WS-LEN-STATUS        PIC X(02).
       01  WS-TI-STATUS         PIC X(02).
       01  WS-AO-STATUS         PIC X(02).

       01  WS-LENDER-TBL.
           05  WS-LEND-CNT          PIC S9(04) COMP VALUE 0.
           05  WS-LEND-ENTRY OCCURS 64 TIMES.
              10  WS-L-ID           PIC X(10).
              10  WS-L-PCT          PIC S9(03)V9(6) COMP-3.
              10  WS-L-COMMIT       PIC S9(13)V99   COMP-3.
              10  WS-L-ALLOC        PIC S9(13)V99   COMP-3.

       01  WS-WORK.
           05  WS-TOTAL             PIC S9(13)V99 COMP-3.
           05  WS-RUNNING           PIC S9(13)V99 COMP-3.
           05  WS-RESID             PIC S9(13)V99 COMP-3.
           05  WS-LARGEST           PIC S9(13)V99 COMP-3.
           05  WS-LARGE-IX          PIC S9(04)    COMP.
           05  WS-IX                PIC S9(04)    COMP.
           05  WS-EOF               PIC X VALUE 'N'.
              88  END-OF-TRAN       VALUE 'Y'.
           05  WS-CURRENT-FAC       PIC X(12) VALUE SPACES.

       PROCEDURE DIVISION.
       MAIN-CTRL.
           OPEN INPUT  TRAN-IN FAC-LENDER
                OUTPUT ALLOC-OUT
           PERFORM 0200-READ-TRAN
           PERFORM 1000-PROCESS UNTIL END-OF-TRAN
           CLOSE TRAN-IN FAC-LENDER ALLOC-OUT
           GOBACK.

       0200-READ-TRAN.
           READ TRAN-IN
              AT END SET END-OF-TRAN TO TRUE
           END-READ.

       1000-PROCESS.
           IF TRN-FAC-ID NOT = WS-CURRENT-FAC
              MOVE TRN-FAC-ID TO WS-CURRENT-FAC
              PERFORM 2000-LOAD-LENDERS
           END-IF
           EVALUATE TRN-TYPE
               WHEN 'ACCR' PERFORM 3000-ALLOC-PRORATA
               WHEN 'REPI' PERFORM 3000-ALLOC-PRORATA
               WHEN 'REPP' PERFORM 3000-ALLOC-PRORATA
               WHEN 'REPF' PERFORM 3000-ALLOC-PRORATA
               WHEN 'DRAW' PERFORM 3000-ALLOC-PRORATA
               WHEN OTHER  CONTINUE
           END-EVALUATE
           PERFORM 0200-READ-TRAN.

      *=================================================================
      *  2000-LOAD-LENDERS  Load syndicate table for current facility. *
      *=================================================================
       2000-LOAD-LENDERS.
           MOVE 0 TO WS-LEND-CNT
           MOVE WS-CURRENT-FAC TO LEN-FAC-ID
           MOVE LOW-VALUES     TO LEN-LENDER-ID
           START FAC-LENDER KEY >= LEN-FAC-LEN-KEY
              INVALID KEY MOVE 0 TO WS-LEND-CNT
           END-START
           PERFORM UNTIL WS-LEN-STATUS NOT = '00'
                     OR  LEN-FAC-ID NOT = WS-CURRENT-FAC
              READ FAC-LENDER NEXT
                 AT END EXIT PERFORM
              END-READ
              IF LEN-FAC-ID = WS-CURRENT-FAC
                 ADD 1 TO WS-LEND-CNT
                 MOVE LEN-LENDER-ID TO WS-L-ID(WS-LEND-CNT)
              END-IF
           END-PERFORM.

      *=================================================================
      *  3000-ALLOC-PRORATA                                            *
      *  Allocate TRN-AMOUNT pro-rata to lenders, write per-lender    *
      *  ALLOC records, attribute residual to the largest commitment. *
      *=================================================================
       3000-ALLOC-PRORATA.
           MOVE TRN-AMOUNT TO WS-TOTAL
           MOVE 0          TO WS-RUNNING
           MOVE 0          TO WS-LARGEST
           MOVE 0          TO WS-LARGE-IX

           PERFORM VARYING WS-IX FROM 1 BY 1
                     UNTIL WS-IX > WS-LEND-CNT
              COMPUTE WS-L-ALLOC(WS-IX) ROUNDED =
                  WS-TOTAL * WS-L-PCT(WS-IX)
              ADD WS-L-ALLOC(WS-IX) TO WS-RUNNING
              IF WS-L-COMMIT(WS-IX) > WS-LARGEST
                 MOVE WS-L-COMMIT(WS-IX) TO WS-LARGEST
                 MOVE WS-IX              TO WS-LARGE-IX
              END-IF
           END-PERFORM

           COMPUTE WS-RESID = WS-TOTAL - WS-RUNNING
           IF WS-RESID NOT = 0 AND WS-LEND-CNT > 0
              ADD WS-RESID TO WS-L-ALLOC(WS-LARGE-IX)
           END-IF

           PERFORM VARYING WS-IX FROM 1 BY 1
                     UNTIL WS-IX >= WS-LEND-CNT
              MOVE TRN-FAC-ID         TO AL-FAC-ID
              MOVE WS-L-ID(WS-IX)     TO AL-LENDER-ID
              MOVE TRN-SEQ-NO         TO AL-TRN-SEQ
              MOVE TRN-TYPE           TO AL-TYPE
              MOVE TRN-CURRENCY       TO AL-CURRENCY
              MOVE WS-L-ALLOC(WS-IX)  TO AL-AMOUNT
              MOVE WS-L-PCT(WS-IX)    TO AL-PCT
              MOVE TRN-VAL-DATE       TO AL-VAL-DATE
              WRITE ALLOC-REC
           END-PERFORM.

       END PROGRAM FACPART.
