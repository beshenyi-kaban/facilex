       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACRATE.
      ******************************************************************
      *  FACRATE - Daily rate-fixing engine.                            *
      *                                                                 *
      *  For SOFR-in-arrears facilities, computes the compounded SOFR   *
      *  over the observation period using the New York Fed convention: *
      *                                                                 *
      *      compounded = ( PROD( 1 + r_i * d_i / 360 ) - 1 ) * 360 / D *
      *                                                                 *
      *  with lookback of N business days (observation period shifted   *
      *  N days BEFORE the interest period; payment based on the rate   *
      *  fixed on the lookback date).                                   *
      *                                                                 *
      *  For Term SOFR / EURIBOR / SONIA-screen, picks the published    *
      *  screen rate as of the fixing date (T-2 by default).            *
      *                                                                 *
      *  Inputs:  FAC-MASTER record, RATE-HIST file (DATE, INDEX, RATE).*
      *  Outputs: FAC-FIXING record per facility per period.            *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT FAC-MASTER ASSIGN TO FACMAST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS FAC-ID OF FAC-MASTER-REC
                  FILE STATUS  IS WS-FM-STATUS.
           SELECT RATE-HIST ASSIGN TO RATEHIST
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS DYNAMIC
                  RECORD KEY   IS RH-KEY
                  FILE STATUS  IS WS-RH-STATUS.
           SELECT FIXING-OUT ASSIGN TO FIXOUT
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-FO-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  FAC-MASTER.
           COPY FACMAST.

       FD  RATE-HIST.
       01  RATE-HIST-REC.
           05  RH-KEY.
              10  RH-INDEX     PIC X(06).
              10  RH-DATE      PIC 9(08).
           05  RH-RATE         PIC S9(03)V9(8) COMP-3.
           05  RH-FILLER       PIC X(20).

       FD  FIXING-OUT.
       01  FIXING-OUT-REC.
           05  FO-FAC-ID       PIC X(12).
           05  FO-PERIOD-START PIC 9(08).
           05  FO-PERIOD-END   PIC 9(08).
           05  FO-RATE-COMP    PIC S9(03)V9(8) COMP-3.
           05  FO-ALL-IN-RATE  PIC S9(03)V9(8) COMP-3.
           05  FO-METHOD       PIC X(04).

       WORKING-STORAGE SECTION.
       01  WS-FM-STATUS         PIC X(02).
       01  WS-RH-STATUS         PIC X(02).
       01  WS-FO-STATUS         PIC X(02).

       01  WS-CALC.
           05  WS-PROD          PIC S9(05)V9(12) COMP-3 VALUE 1.
           05  WS-SUM           PIC S9(09)V9(12) COMP-3 VALUE 0.
           05  WS-N             PIC S9(05) COMP VALUE 0.
           05  WS-D             PIC S9(05) COMP VALUE 0.
           05  WS-OBS-DATE      PIC 9(08).
           05  WS-OBS-START     PIC 9(08).
           05  WS-OBS-END       PIC 9(08).
           05  WS-FACTOR        PIC S9(05)V9(12) COMP-3.
           05  WS-COMP-RATE     PIC S9(03)V9(8)  COMP-3.
           05  WS-ALL-IN        PIC S9(03)V9(8)  COMP-3.
           05  WS-SPREAD-DEC    PIC S9(03)V9(8)  COMP-3.
           05  WS-FLOOR-DEC     PIC S9(03)V9(8)  COMP-3.

       01  WS-DATE-CALL.
           05  WSD-FUNC         PIC X(04).
           05  WSD-D1           PIC 9(08).
           05  WSD-D2           PIC 9(08).
           05  WSD-CONV         PIC X(06).
           05  WSD-DAYS         PIC S9(07) COMP.
           05  WSD-FRAC         PIC S9(03)V9(8) COMP-3.
           05  WSD-RC           PIC S9(04) COMP.

       01  WS-EOF               PIC X VALUE 'N'.
           88  END-OF-MASTER    VALUE 'Y'.

       COPY FACERR.

       PROCEDURE DIVISION.
       MAIN-CTRL.
           OPEN INPUT  FAC-MASTER RATE-HIST
                OUTPUT FIXING-OUT
           PERFORM 0100-INIT
           PERFORM 0200-PROCESS UNTIL END-OF-MASTER
           CLOSE FAC-MASTER RATE-HIST FIXING-OUT
           GOBACK.

       0100-INIT.
           MOVE LOW-VALUES TO FAC-ID OF FAC-MASTER-REC
           START FAC-MASTER KEY >= FAC-ID OF FAC-MASTER-REC
           IF WS-FM-STATUS NOT = '00'
               SET END-OF-MASTER TO TRUE
           END-IF.

       0200-PROCESS.
           READ FAC-MASTER NEXT
              AT END SET END-OF-MASTER TO TRUE
           END-READ
           IF NOT END-OF-MASTER
              IF FAC-STATUS = 'AC' OR FAC-STATUS = 'DF'
                 EVALUATE FAC-RATE-OPT
                     WHEN 'SOFR'  PERFORM 1000-COMPOUND-SOFR
                     WHEN 'TSOF'  PERFORM 1100-SCREEN-RATE
                     WHEN 'EURI'  PERFORM 1100-SCREEN-RATE
                     WHEN 'SONI'  PERFORM 1000-COMPOUND-SOFR
                     WHEN 'TONA'  PERFORM 1000-COMPOUND-SOFR
                     WHEN 'FIXD'  PERFORM 1200-FIXED
                     WHEN 'PRIM'  PERFORM 1100-SCREEN-RATE
                     WHEN 'BASE'  PERFORM 1100-SCREEN-RATE
                 END-EVALUATE
                 PERFORM 1900-WRITE-FIXING
              END-IF
           END-IF.

      *=================================================================
      *  1000-COMPOUND-SOFR                                            *
      *  Compound the daily SOFR observations over the period          *
      *      [LAST-ACCRUAL-DATE, NEXT-PMT-DATE)                        *
      *  shifted by FAC-LOOKBACK-DAYS business days backwards.         *
      *                                                                *
      *  We use the lookback-with-observation-shift convention:        *
      *  the rate for date t is the rate published on (t - lookback). *
      *=================================================================
       1000-COMPOUND-SOFR.
           MOVE 0 TO WS-N WS-D
           COMPUTE WS-PROD = 1
           MOVE FAC-LAST-ACCRUAL-DATE TO WS-OBS-START
           MOVE FAC-NEXT-PMT-DATE     TO WS-OBS-END

           MOVE 'DIFF'              TO WSD-FUNC
           MOVE WS-OBS-START        TO WSD-D1
           MOVE WS-OBS-END          TO WSD-D2
           CALL 'FACDATE' USING WS-DATE-CALL
           MOVE WSD-DAYS            TO WS-D

           MOVE WS-OBS-START        TO WS-OBS-DATE
           PERFORM UNTIL WS-OBS-DATE > WS-OBS-END
              MOVE 'ADD '             TO WSD-FUNC
              MOVE WS-OBS-DATE        TO WSD-D1
              COMPUTE WSD-DAYS = -1 * FAC-LOOKBACK-DAYS
              CALL 'FACDATE' USING WS-DATE-CALL
              MOVE WSD-D2 TO RH-DATE
              MOVE FAC-RATE-OPT(1:4) TO RH-INDEX
              READ RATE-HIST KEY IS RH-KEY
                 INVALID KEY
                    MOVE FAC-EC-RATE-MISSING TO MSG-EC
                    MOVE 'W' TO MSG-SEV
              END-READ
              IF WS-RH-STATUS = '00'
                 COMPUTE WS-FACTOR = 1 + (RH-RATE * 1 / 360)
                 COMPUTE WS-PROD   = WS-PROD * WS-FACTOR
                 ADD 1 TO WS-N
              END-IF
              ADD 1 TO WS-OBS-DATE
           END-PERFORM

      *    --- compounded rate annualised on ACT/360 -------------------
           IF WS-D > 0
              COMPUTE WS-COMP-RATE =
                  (WS-PROD - 1) * 360 / WS-D
           ELSE
              MOVE 0 TO WS-COMP-RATE
           END-IF

      *    --- apply spread (in bps) and floor -------------------------
           COMPUTE WS-SPREAD-DEC = FAC-SPREAD-BPS / 10000
           COMPUTE WS-FLOOR-DEC  = FAC-FLOOR-BPS  / 10000
           IF WS-COMP-RATE < WS-FLOOR-DEC
              MOVE WS-FLOOR-DEC TO WS-COMP-RATE
           END-IF
           COMPUTE WS-ALL-IN = WS-COMP-RATE + WS-SPREAD-DEC.

       1100-SCREEN-RATE.
           MOVE 'ADD '              TO WSD-FUNC
           MOVE FAC-NEXT-FIXING-DATE TO WSD-D1
           COMPUTE WSD-DAYS = -2
           CALL 'FACDATE' USING WS-DATE-CALL
           MOVE WSD-D2 TO RH-DATE
           MOVE FAC-RATE-OPT TO RH-INDEX
           READ RATE-HIST KEY IS RH-KEY
              INVALID KEY MOVE 0 TO RH-RATE
           END-READ
           MOVE RH-RATE TO WS-COMP-RATE
           COMPUTE WS-SPREAD-DEC = FAC-SPREAD-BPS / 10000
           COMPUTE WS-ALL-IN = WS-COMP-RATE + WS-SPREAD-DEC.

       1200-FIXED.
           MOVE FAC-FIXED-RATE TO WS-COMP-RATE
           MOVE FAC-FIXED-RATE TO WS-ALL-IN.

       1900-WRITE-FIXING.
           MOVE FAC-ID                TO FO-FAC-ID
           MOVE FAC-LAST-ACCRUAL-DATE TO FO-PERIOD-START
           MOVE FAC-NEXT-PMT-DATE     TO FO-PERIOD-END
           MOVE WS-COMP-RATE          TO FO-RATE-COMP
           MOVE WS-ALL-IN             TO FO-ALL-IN-RATE
           MOVE FAC-COMPOUND-METHOD   TO FO-METHOD
           WRITE FIXING-OUT-REC.

       END PROGRAM FACRATE.
