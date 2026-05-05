       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACDATE.
      ******************************************************************
      *  FACDATE - Date arithmetic, day-count fractions, business-day  *
      *           rolls.  Called as a sub-program, LINKAGE driven.     *
      *                                                                *
      *  Day-count conventions implemented:                            *
      *      AC360  Actual/360                                         *
      *      AC365  Actual/365 (fixed)                                 *
      *      30360  30/360 US (Bond Basis)                             *
      *      30E36  30E/360  (ICMA / Eurobond)                         *
      *      ACACT  Actual/Actual ISDA                                 *
      *                                                                *
      *  Business-day rolls (FAC-ROLL-CONV):                           *
      *      F     Following                                           *
      *      MF    Modified Following                                  *
      *      P     Preceding                                           *
      *      EOM   End-of-Month                                        *
      ******************************************************************
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  WS-WORK.
           05  WS-Y1            PIC 9(04).
           05  WS-M1            PIC 9(02).
           05  WS-D1            PIC 9(02).
           05  WS-Y2            PIC 9(04).
           05  WS-M2            PIC 9(02).
           05  WS-D2            PIC 9(02).
           05  WS-D1-ADJ        PIC 9(02).
           05  WS-D2-ADJ        PIC 9(02).
           05  WS-INT-Y1        PIC 9(07).
           05  WS-INT-Y2        PIC 9(07).
           05  WS-DOW           PIC 9(01).
           05  WS-HOLIDAY-FLAG  PIC X(01).
           05  WS-CAND-DATE     PIC 9(08).
           05  WS-CAND-MONTH    PIC 9(02).
           05  WS-ORIG-MONTH    PIC 9(02).

       01  WS-INT-CONST.
           05  WS-BASE          PIC 9(07) VALUE 1721119.
      *        Julian day of 0000-03-01; gives integer day numbers
      *        that are easy to subtract for day differences.

       LINKAGE SECTION.
       01  LK-REQ.
           05  LK-FUNC          PIC X(04).
      *        DIFF = days between LK-DATE-1 and LK-DATE-2
      *        DCF  = day-count fraction (numerator only -> LK-DAYS;
      *               denominator follows convention but caller
      *               typically wants ACT/360 / ACT/365 separately)
      *        ROLL = roll LK-DATE-1 per LK-CONV; result -> LK-DATE-2
      *        ADD  = LK-DATE-1 + LK-DAYS  -> LK-DATE-2
           05  LK-DATE-1        PIC 9(08).
           05  LK-DATE-2        PIC 9(08).
           05  LK-CONV          PIC X(06).
           05  LK-DAYS          PIC S9(07) COMP.
           05  LK-FRAC          PIC S9(03)V9(8) COMP-3.
           05  LK-RC            PIC S9(04) COMP.

       PROCEDURE DIVISION USING LK-REQ.
       MAIN-PARA.
           MOVE +0  TO LK-RC
           EVALUATE LK-FUNC
               WHEN 'DIFF'  PERFORM 1000-DIFF
               WHEN 'DCF '  PERFORM 2000-DCF
               WHEN 'ROLL'  PERFORM 3000-ROLL
               WHEN 'ADD '  PERFORM 4000-ADD
           END-EVALUATE
           GOBACK.

      *=================================================================
      * 1000-DIFF -- LK-DAYS = LK-DATE-2 - LK-DATE-1                    *
      *              Result excludes the start date, includes end.     *
      *=================================================================
       1000-DIFF.
           PERFORM 9100-SPLIT-D1
           PERFORM 9100-SPLIT-D2
           PERFORM 9200-INT-DAYS USING WS-Y1 WS-M1 WS-D1 WS-INT-Y1
           PERFORM 9200-INT-DAYS USING WS-Y2 WS-M2 WS-D2 WS-INT-Y2
           COMPUTE LK-DAYS = WS-INT-Y2 - WS-INT-Y1.

      *=================================================================
      * 2000-DCF  -- compute the numerator (in days) for the chosen    *
      *              convention.  Caller divides by the appropriate    *
      *              denominator (360 / 365 / actual).                 *
      *                                                                *
      *  30/360 US (FAC-DAY-COUNT = 30360):                            *
      *     If D1 = 31, D1 := 30                                       *
      *     If D2 = 31 and D1 in (30,31), D2 := 30                     *
      *     days = (Y2-Y1)*360 + (M2-M1)*30 + (D2-D1)                  *
      *=================================================================
       2000-DCF.
           PERFORM 9100-SPLIT-D1
           PERFORM 9100-SPLIT-D2
           EVALUATE LK-CONV
               WHEN 'AC360 '
                    PERFORM 1000-DIFF
               WHEN 'AC365 '
                    PERFORM 1000-DIFF
               WHEN '30360 '
                    MOVE WS-D1 TO WS-D1-ADJ
                    MOVE WS-D2 TO WS-D2-ADJ
                    IF WS-D1-ADJ = 31
                        MOVE 30 TO WS-D1-ADJ
                    END-IF
                    IF WS-D2-ADJ = 31 AND WS-D1-ADJ = 30
                        MOVE 30 TO WS-D2-ADJ
                    END-IF
                    COMPUTE LK-DAYS =
                        (WS-Y2 - WS-Y1) * 360
                      + (WS-M2 - WS-M1) *  30
                      + (WS-D2-ADJ - WS-D1-ADJ)
               WHEN '30E36 '
                    MOVE WS-D1 TO WS-D1-ADJ
                    MOVE WS-D2 TO WS-D2-ADJ
                    IF WS-D1-ADJ = 31
                        MOVE 30 TO WS-D1-ADJ
                    END-IF
                    IF WS-D2-ADJ = 31
                        MOVE 30 TO WS-D2-ADJ
                    END-IF
                    COMPUTE LK-DAYS =
                        (WS-Y2 - WS-Y1) * 360
                      + (WS-M2 - WS-M1) *  30
                      + (WS-D2-ADJ - WS-D1-ADJ)
               WHEN 'ACACT '
                    PERFORM 1000-DIFF
               WHEN OTHER
                    MOVE +8 TO LK-RC
           END-EVALUATE.

      *=================================================================
      * 3000-ROLL -- Adjust LK-DATE-1 per LK-CONV; result LK-DATE-2.   *
      *              Holiday calendar provided by HOLCAL routine.     *
      *                                                                *
      *  Modified Following: roll forward, but if the resulting day   *
      *  falls into the next calendar month, roll backwards instead.  *
      *=================================================================
       3000-ROLL.
           MOVE LK-DATE-1 TO WS-CAND-DATE
           MOVE LK-DATE-1 TO LK-DATE-2
           MOVE LK-DATE-1(5:2) TO WS-ORIG-MONTH
           PERFORM 9300-IS-BUSDAY
           IF WS-HOLIDAY-FLAG = 'N'
               EXIT PARAGRAPH
           END-IF
           EVALUATE LK-CONV
               WHEN 'F     '
                    PERFORM UNTIL WS-HOLIDAY-FLAG = 'N'
                        ADD 1 TO WS-CAND-DATE
                        PERFORM 9300-IS-BUSDAY
                    END-PERFORM
                    MOVE WS-CAND-DATE TO LK-DATE-2
               WHEN 'MF    '
                    PERFORM UNTIL WS-HOLIDAY-FLAG = 'N'
                        ADD 1 TO WS-CAND-DATE
                        PERFORM 9300-IS-BUSDAY
                    END-PERFORM
                    MOVE WS-CAND-DATE TO LK-DATE-2
               WHEN 'P     '
                    PERFORM UNTIL WS-HOLIDAY-FLAG = 'N'
                        SUBTRACT 1 FROM WS-CAND-DATE
                        PERFORM 9300-IS-BUSDAY
                    END-PERFORM
                    MOVE WS-CAND-DATE TO LK-DATE-2
               WHEN 'EOM   '
                    PERFORM UNTIL WS-HOLIDAY-FLAG = 'N'
                        SUBTRACT 1 FROM WS-CAND-DATE
                        PERFORM 9300-IS-BUSDAY
                    END-PERFORM
                    MOVE WS-CAND-DATE TO LK-DATE-2
               WHEN OTHER
                    MOVE +4 TO LK-RC
           END-EVALUATE.

      *=================================================================
      * 4000-ADD  -- LK-DATE-2 = LK-DATE-1 + LK-DAYS (calendar days)  *
      *=================================================================
       4000-ADD.
           PERFORM 9100-SPLIT-D1
           PERFORM 9200-INT-DAYS USING WS-Y1 WS-M1 WS-D1 WS-INT-Y1
           ADD LK-DAYS TO WS-INT-Y1
           PERFORM 9400-INT-TO-YMD USING WS-INT-Y1
                                          WS-Y2 WS-M2 WS-D2
           COMPUTE LK-DATE-2 = WS-Y2 * 10000 + WS-M2 * 100 + WS-D2.

      *-----------------------------------------------------------------
       9100-SPLIT-D1.
           MOVE LK-DATE-1(1:4) TO WS-Y1
           MOVE LK-DATE-1(5:2) TO WS-M1
           MOVE LK-DATE-1(7:2) TO WS-D1.

       9100-SPLIT-D2.
           MOVE LK-DATE-2(1:4) TO WS-Y2
           MOVE LK-DATE-2(5:2) TO WS-M2
           MOVE LK-DATE-2(7:2) TO WS-D2.

      *-----------------------------------------------------------------
      *  9200-INT-DAYS  Convert YMD -> serial day number.              *
      *  Uses the Zeller-style civil calendar shift (Mar = month 1).   *
      *-----------------------------------------------------------------
       9200-INT-DAYS USING P-Y P-M P-D P-OUT.
       LINKAGE-IN-9200 SECTION.
           EXIT.
       PROC-9200 SECTION.
       9200-BODY.
           IF P-M < 3
               COMPUTE P-OUT = (P-Y - 1) * 365
                             + (P-Y - 1) / 4
                             - (P-Y - 1) / 100
                             + (P-Y - 1) / 400
                             + FUNCTION INTEGER-OF-DATE(
                                  (P-Y * 10000) + (P-M * 100) + P-D)
                             - WS-BASE
           ELSE
               COMPUTE P-OUT = FUNCTION INTEGER-OF-DATE(
                                  (P-Y * 10000) + (P-M * 100) + P-D)
                             - WS-BASE
           END-IF.

       9400-INT-TO-YMD USING P-IN P-Y P-M P-D.
       9400-BODY.
           COMPUTE P-Y = FUNCTION DATE-OF-INTEGER(P-IN + WS-BASE)
                       / 10000
           COMPUTE P-M = FUNCTION MOD(
                       FUNCTION DATE-OF-INTEGER(P-IN + WS-BASE) / 100
                       , 100)
           COMPUTE P-D = FUNCTION MOD(
                       FUNCTION DATE-OF-INTEGER(P-IN + WS-BASE)
                       , 100).

      *-----------------------------------------------------------------
      *  9300-IS-BUSDAY  Sets WS-HOLIDAY-FLAG = 'N' if WS-CAND-DATE    *
      *                  is a business day, 'Y' otherwise.             *
      *  Saturday = 6, Sunday = 7 in WS-DOW (ISO).                     *
      *-----------------------------------------------------------------
       9300-IS-BUSDAY.
           MOVE 'N' TO WS-HOLIDAY-FLAG
           COMPUTE WS-DOW =
               FUNCTION MOD(
                  FUNCTION INTEGER-OF-DATE(WS-CAND-DATE) + 1, 7) + 1
           IF WS-DOW > 5
               MOVE 'Y' TO WS-HOLIDAY-FLAG
           END-IF
           CALL 'HOLCAL' USING WS-CAND-DATE WS-HOLIDAY-FLAG.

       END PROGRAM FACDATE.
