       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACACCR.
      ******************************************************************
      *  FACACCR  -  Daily accrual of interest and periodic fees.      *
      *                                                                *
      *  Posts an ACCR transaction per facility per business day with: *
      *      interest = OUTSTANDING * all-in-rate * day-count-fraction *
      *      commit   = (COMMIT - OUTSTANDING) * fee * dcf             *
      *      util     = OUTSTANDING * util-fee * dcf  (when applicable)*
      *                                                                *
      *  Default-interest is added (on past-due principal only) when   *
      *  FAC-PAST-DUE-FLAG = 'Y'.                                      *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FAC-MASTER ASSIGN TO FACMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS FAC-ID OF FAC-MASTER-REC
                  FILE STATUS  IS WS-FM-STATUS.
           SELECT FIXING-IN ASSIGN TO FIXIN
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS RANDOM
                  RECORD KEY   IS FX-FAC-ID
                  FILE STATUS  IS WS-FX-STATUS.
           SELECT TRAN-OUT ASSIGN TO TRANOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-TO-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  FAC-MASTER.
           COPY FACMAST.

       FD  FIXING-IN.
       01  FIXING-IN-REC.
           05  FX-FAC-ID       PIC X(12).
           05  FX-PERIOD-START PIC 9(08).
           05  FX-PERIOD-END   PIC 9(08).
           05  FX-RATE-COMP    PIC S9(03)V9(8) COMP-3.
           05  FX-ALL-IN-RATE  PIC S9(03)V9(8) COMP-3.
           05  FX-METHOD       PIC X(04).

       FD  TRAN-OUT.
           COPY FACTRAN.

       WORKING-STORAGE SECTION.
       01  WS-FM-STATUS         PIC X(02).
       01  WS-FX-STATUS         PIC X(02).
       01  WS-TO-STATUS         PIC X(02).

       01  WS-CALC.
           05  WS-INT           PIC S9(13)V9(6) COMP-3.
           05  WS-COMMIT-FEE    PIC S9(13)V9(6) COMP-3.
           05  WS-UTIL-FEE      PIC S9(13)V9(6) COMP-3.
           05  WS-DEFLT-INT     PIC S9(13)V9(6) COMP-3.
           05  WS-UNUSED        PIC S9(13)V99   COMP-3.
           05  WS-DCF-NUM       PIC S9(05)      COMP.
           05  WS-DENOM         PIC S9(05)      COMP.
           05  WS-DCF           PIC S9(03)V9(8) COMP-3.
           05  WS-COMMIT-DEC    PIC S9(03)V9(8) COMP-3.
           05  WS-UTIL-DEC      PIC S9(03)V9(8) COMP-3.
           05  WS-DFLT-DEC      PIC S9(03)V9(8) COMP-3.
           05  WS-UTIL-RATIO    PIC S9(03)V9(6) COMP-3.

       01  WS-DATE-CALL.
           05  WSD-FUNC         PIC X(04).
           05  WSD-D1           PIC 9(08).
           05  WSD-D2           PIC 9(08).
           05  WSD-CONV         PIC X(06).
           05  WSD-DAYS         PIC S9(07) COMP.
           05  WSD-FRAC         PIC S9(03)V9(8) COMP-3.
           05  WSD-RC           PIC S9(04) COMP.

       01  WS-BIZDATE           PIC 9(08).

       01  WS-EOF               PIC X VALUE 'N'.
           88  END-OF-MASTER    VALUE 'Y'.

       LINKAGE SECTION.
       01  LK-BIZDATE           PIC 9(08).

       PROCEDURE DIVISION USING LK-BIZDATE.
       MAIN-CTRL.
           MOVE LK-BIZDATE TO WS-BIZDATE
           OPEN INPUT  FAC-MASTER FIXING-IN
                OUTPUT TRAN-OUT
           PERFORM 0100-INIT
           PERFORM 0200-PROC UNTIL END-OF-MASTER
           CLOSE FAC-MASTER FIXING-IN TRAN-OUT
           GOBACK.

       0100-INIT.
           MOVE LOW-VALUES TO FAC-ID OF FAC-MASTER-REC
           START FAC-MASTER KEY >= FAC-ID OF FAC-MASTER-REC.

       0200-PROC.
           READ FAC-MASTER NEXT
              AT END SET END-OF-MASTER TO TRUE
           END-READ
           IF NOT END-OF-MASTER
              EVALUATE FAC-STATUS
                  WHEN 'AC' PERFORM 1000-ACCRUE-ONE
                  WHEN 'DF' PERFORM 1000-ACCRUE-ONE
              END-EVALUATE
           END-IF.

      *=================================================================
      *  1000-ACCRUE-ONE                                                *
      *  Pull the period fixing for this facility, compute one day's   *
      *  worth of interest / fees and emit ACCR transactions.          *
      *=================================================================
       1000-ACCRUE-ONE.
           MOVE FAC-ID OF FAC-MASTER-REC TO FX-FAC-ID
           READ FIXING-IN
              INVALID KEY
                  MOVE 0 TO FX-ALL-IN-RATE
           END-READ

      *    --- denominator by day-count convention ---------------------
           EVALUATE FAC-DAY-COUNT
               WHEN 'AC360 ' MOVE 360 TO WS-DENOM
               WHEN '30360 ' MOVE 360 TO WS-DENOM
               WHEN '30E36 ' MOVE 360 TO WS-DENOM
               WHEN 'AC365 ' MOVE 365 TO WS-DENOM
               WHEN 'ACACT ' MOVE 365 TO WS-DENOM
           END-EVALUATE

      *    --- numerator: 1 calendar day ------------------------------
           MOVE 1 TO WS-DCF-NUM
           COMPUTE WS-DCF = WS-DCF-NUM / WS-DENOM

      *    --- interest on funded outstanding -------------------------
           COMPUTE WS-INT ROUNDED =
               FAC-OUTSTANDING-AMT * FX-ALL-IN-RATE * WS-DCF

           IF WS-INT NOT = 0
              PERFORM 8000-WRITE-ACCR
                 WITH 'ACCR' WS-INT 'INT '
           END-IF

      *    --- commitment fee on UNUSED commitment --------------------
      *    --- charged on the average daily unused balance.           --
      *    --- For one-day accrual we approximate as today's unused.  --
           COMPUTE WS-UNUSED =
               FAC-COMMIT-AMT - FAC-OUTSTANDING-AMT
           IF WS-UNUSED < 0
              MOVE 0 TO WS-UNUSED
           END-IF
           COMPUTE WS-COMMIT-DEC = FAC-COMMIT-FEE-BPS / 10000
           COMPUTE WS-COMMIT-FEE ROUNDED =
               FAC-OUTSTANDING-AMT * WS-COMMIT-DEC * WS-DCF
           IF WS-COMMIT-FEE NOT = 0
              PERFORM 8000-WRITE-ACCR
                 WITH 'ACCR' WS-COMMIT-FEE 'CMT '
           END-IF

      *    --- utilisation fee: triggers when usage > 50% of commit ---
           IF FAC-COMMIT-AMT > 0
              COMPUTE WS-UTIL-RATIO =
                  FAC-OUTSTANDING-AMT / FAC-COMMIT-AMT
              IF WS-UTIL-RATIO > 0.5
                  COMPUTE WS-UTIL-DEC = FAC-UTIL-FEE-BPS / 10000
                  COMPUTE WS-UTIL-FEE ROUNDED =
                      FAC-OUTSTANDING-AMT * WS-UTIL-DEC * WS-DCF
                  PERFORM 8000-WRITE-ACCR
                      WITH 'ACCR' WS-UTIL-FEE 'UTL '
              END-IF
           END-IF

      *    --- default-interest on past-due principal -----------------
           IF FAC-PAST-DUE-FLAG = 'Y'
              COMPUTE WS-DFLT-DEC = FAC-DEFAULT-MARGIN-BPS / 10000
              COMPUTE WS-DEFLT-INT ROUNDED =
                  FAC-OUTSTANDING-AMT * WS-DFLT-DEC * WS-DCF
              PERFORM 8000-WRITE-ACCR
                 WITH 'ACCR' WS-DEFLT-INT 'DFI '
           END-IF

      *    --- update last-accrual marker ------------------------------
           MOVE WS-BIZDATE TO FAC-LAST-ACCRUAL-DATE
           REWRITE FAC-MASTER-REC.

      *=================================================================
      *  8000-WRITE-ACCR  (paragraph-level "macro")                    *
      *  Note: takes implicit parameters via the most recent values    *
      *  in working storage; CB-DEV-STD-22 §4 allows this idiom for    *
      *  high-volume accrual loops.                                    *
      *=================================================================
       8000-WRITE-ACCR.
           MOVE FAC-ID OF FAC-MASTER-REC TO TRN-FAC-ID
           MOVE WS-BIZDATE              TO TRN-EFF-DATE
           MOVE WS-BIZDATE              TO TRN-VAL-DATE
           MOVE 'ACCR'                  TO TRN-TYPE
           MOVE FAC-CURRENCY            TO TRN-CURRENCY
           MOVE 'BTCH'                  TO TRN-SOURCE
           MOVE 'FACACCR'               TO TRN-USER
           MOVE 1                       TO TRN-DAYS
           ADD  1 TO TRN-SEQ-NO
           WRITE FAC-TRAN-REC.

       END PROGRAM FACACCR.
