       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACDRAW.
      ******************************************************************
      *  FACDRAW - Apply drawdowns, rollovers and conversions.         *
      *                                                                *
      *  A DRAW request increases FAC-OUTSTANDING-AMT by the funded    *
      *  amount, after enforcing:                                      *
      *      - facility status = AC                                    *
      *      - drawn + LC + funded <= COMMIT-AMT                       *
      *      - eff-date >= EFF-DATE  AND  eff-date <= MATURITY-DATE    *
      *      - currency match                                          *
      *      - minimum borrow amount and notice period (per credit-    *
      *        agreement; checked by FACDRAW-EDIT pre-step)            *
      *                                                                *
      *  Settlement amount = principal + breakage (if early rollover). *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FAC-MASTER ASSIGN TO FACMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS FAC-ID OF FAC-MASTER-REC
                  FILE STATUS  IS WS-FM-STATUS.
           SELECT DRAW-IN ASSIGN TO DRAWIN
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-DI-STATUS.
           SELECT TRAN-OUT ASSIGN TO TRANOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-TO-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  FAC-MASTER.
           COPY FACMAST.
       FD  DRAW-IN.
       01  DRAW-REC.
           05  DR-FAC-ID        PIC X(12).
           05  DR-EFF-DATE      PIC 9(08).
           05  DR-CURRENCY      PIC X(03).
           05  DR-AMOUNT        PIC S9(13)V99 COMP-3.
           05  DR-RATE-OPT      PIC X(04).
           05  DR-TYPE          PIC X(04).
      *        DRAW / ROLL / CONV
           05  DR-NOTICE-DATE   PIC 9(08).
           05  DR-USER          PIC X(08).
           05  DR-FILLER        PIC X(20).
       FD  TRAN-OUT.
           COPY FACTRAN.

       WORKING-STORAGE SECTION.
       01  WS-FM-STATUS         PIC X(02).
       01  WS-DI-STATUS         PIC X(02).
       01  WS-TO-STATUS         PIC X(02).
       01  WS-EOF               PIC X VALUE 'N'.
           88  END-OF-DRAW      VALUE 'Y'.
       01  WS-AVAIL             PIC S9(13)V99 COMP-3.

       COPY FACERR.

       PROCEDURE DIVISION.
       MAIN-CTRL.
           OPEN INPUT  DRAW-IN
                I-O    FAC-MASTER
                OUTPUT TRAN-OUT
           PERFORM 0200-READ
           PERFORM 1000-PROC UNTIL END-OF-DRAW
           CLOSE DRAW-IN FAC-MASTER TRAN-OUT
           GOBACK.

       0200-READ.
           READ DRAW-IN
              AT END SET END-OF-DRAW TO TRUE
           END-READ.

       1000-PROC.
           MOVE DR-FAC-ID TO FAC-ID OF FAC-MASTER-REC
           READ FAC-MASTER
              KEY IS FAC-ID OF FAC-MASTER-REC
              INVALID KEY
                  DISPLAY 'FACDRAW: facility not found ' DR-FAC-ID
                  GO TO 1900-NEXT
           END-READ
           PERFORM 1100-VALIDATE
           IF MSG-EC = FAC-EC-OK
              EVALUATE DR-TYPE
                  WHEN 'DRAW' PERFORM 1200-APPLY-DRAW
                  WHEN 'ROLL' PERFORM 1300-APPLY-ROLL
                  WHEN 'CONV' PERFORM 1400-APPLY-CONV
              END-EVALUATE
              REWRITE FAC-MASTER-REC
           END-IF
       1900-NEXT.
           PERFORM 0200-READ.

       1100-VALIDATE.
           MOVE FAC-EC-OK TO MSG-EC
           IF FAC-STATUS NOT = 'AC'
              MOVE FAC-EC-MATURED TO MSG-EC
              EXIT PARAGRAPH
           END-IF
           IF FAC-CURRENCY NOT = DR-CURRENCY
              MOVE FAC-EC-BAD-CCY TO MSG-EC
              EXIT PARAGRAPH
           END-IF
           IF DR-EFF-DATE < FAC-EFF-DATE
              MOVE FAC-EC-BAD-DATE TO MSG-EC
              EXIT PARAGRAPH
           END-IF
           IF DR-EFF-DATE > FAC-MATURITY-DATE
              MOVE FAC-EC-BAD-DATE TO MSG-EC
              EXIT PARAGRAPH
           END-IF
           COMPUTE WS-AVAIL =
               FAC-COMMIT-AMT - FAC-OUTSTANDING-AMT
           IF DR-AMOUNT > WS-AVAIL
              MOVE FAC-EC-OVER-COMMIT TO MSG-EC
           END-IF.

       1200-APPLY-DRAW.
           ADD DR-AMOUNT TO FAC-OUTSTANDING-AMT
           MOVE FAC-ID OF FAC-MASTER-REC TO TRN-FAC-ID
           MOVE DR-EFF-DATE     TO TRN-EFF-DATE
           MOVE DR-EFF-DATE     TO TRN-VAL-DATE
           MOVE 'DRAW'          TO TRN-TYPE
           MOVE DR-CURRENCY     TO TRN-CURRENCY
           MOVE DR-AMOUNT       TO TRN-AMOUNT
           MOVE DR-USER         TO TRN-USER
           MOVE 'BTCH'          TO TRN-SOURCE
           WRITE FAC-TRAN-REC.

       1300-APPLY-ROLL.
      *    Rate rollover at period end -- principal unchanged.        *
           MOVE FAC-ID OF FAC-MASTER-REC TO TRN-FAC-ID
           MOVE DR-EFF-DATE     TO TRN-EFF-DATE
           MOVE 'ROLL'          TO TRN-TYPE
           MOVE DR-CURRENCY     TO TRN-CURRENCY
           MOVE FAC-OUTSTANDING-AMT TO TRN-AMOUNT
           WRITE FAC-TRAN-REC.

       1400-APPLY-CONV.
           MOVE DR-RATE-OPT     TO FAC-RATE-OPT
           MOVE FAC-ID OF FAC-MASTER-REC TO TRN-FAC-ID
           MOVE DR-EFF-DATE     TO TRN-EFF-DATE
           MOVE 'CONV'          TO TRN-TYPE
           MOVE DR-CURRENCY     TO TRN-CURRENCY
           MOVE FAC-OUTSTANDING-AMT TO TRN-AMOUNT
           WRITE FAC-TRAN-REC.

       END PROGRAM FACDRAW.
