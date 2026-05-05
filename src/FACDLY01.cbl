       IDENTIFICATION DIVISION.
       PROGRAM-ID. FACDLY01.
      ******************************************************************
      *  FACDLY01  -  Open business day driver.                       *
      *                                                                *
      *  Steps:                                                        *
      *      1. Read business-date control record (BDC)                *
      *      2. Verify the date is a business day (calls FACDATE/HOLCAL)*
      *      3. Apply the daily roll: bump BDC date forward            *
      *      4. Stamp the audit log                                    *
      ******************************************************************
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT BDC      ASSIGN TO BDCFILE
                  ORGANIZATION IS INDEXED
                  ACCESS MODE  IS RANDOM
                  RECORD KEY   IS BDC-KEY
                  FILE STATUS  IS WS-BDC-STATUS.
           SELECT AUDIT-LOG ASSIGN TO AUDLOG
                  ORGANIZATION IS SEQUENTIAL
                  FILE STATUS  IS WS-AL-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  BDC.
       01  BDC-REC.
           05  BDC-KEY          PIC X(04).
           05  BDC-DATE         PIC 9(08).
           05  BDC-PREV-DATE    PIC 9(08).
           05  BDC-STATUS       PIC X(01).
      *        O = open, P = posting, C = closed
           05  BDC-FILLER       PIC X(40).
       FD  AUDIT-LOG.
       01  AUDIT-REC.
           05  AU-PROG          PIC X(08).
           05  AU-TS            PIC X(26).
           05  AU-EVENT         PIC X(16).
           05  AU-DATE          PIC 9(08).
           05  AU-USER          PIC X(08).
           05  AU-NARR          PIC X(80).

       WORKING-STORAGE SECTION.
       01  WS-BDC-STATUS        PIC X(02).
       01  WS-AL-STATUS         PIC X(02).
       01  WS-CURRENT-DATE.
           05  WS-CD-DATE       PIC 9(08).
           05  WS-CD-TIME       PIC 9(08).
           05  WS-CD-FILLER     PIC X(05).
       01  WS-DATE-CALL.
           05  WSD-FUNC         PIC X(04).
           05  WSD-D1           PIC 9(08).
           05  WSD-D2           PIC 9(08).
           05  WSD-CONV         PIC X(06).
           05  WSD-DAYS         PIC S9(07) COMP.
           05  WSD-FRAC         PIC S9(03)V9(8) COMP-3.
           05  WSD-RC           PIC S9(04) COMP.

       PROCEDURE DIVISION.
       MAIN.
           OPEN I-O BDC OUTPUT AUDIT-LOG
           MOVE 'GLBL' TO BDC-KEY
           READ BDC
              INVALID KEY
                  DISPLAY 'FACDLY01: BDC missing - aborting'
                  MOVE 16 TO RETURN-CODE
                  GOBACK
           END-READ
           IF BDC-STATUS NOT = 'C'
              DISPLAY 'FACDLY01: previous business day not closed'
              MOVE 12 TO RETURN-CODE
              GOBACK
           END-IF

      *    --- compute next business day -------------------------------
           MOVE BDC-DATE TO BDC-PREV-DATE
           MOVE 'ADD '   TO WSD-FUNC
           MOVE BDC-DATE TO WSD-D1
           MOVE 1        TO WSD-DAYS
           CALL 'FACDATE' USING WS-DATE-CALL

           MOVE 'ROLL'   TO WSD-FUNC
           MOVE WSD-D2   TO WSD-D1
           MOVE 'F     ' TO WSD-CONV
           CALL 'FACDATE' USING WS-DATE-CALL
           MOVE WSD-D2   TO BDC-DATE
           MOVE 'O'      TO BDC-STATUS
           REWRITE BDC-REC

           MOVE FUNCTION CURRENT-DATE TO WS-CURRENT-DATE
           MOVE 'FACDLY01' TO AU-PROG
           MOVE WS-CURRENT-DATE(1:8) TO AU-TS
           MOVE 'BDAY-OPEN'          TO AU-EVENT
           MOVE BDC-DATE             TO AU-DATE
           MOVE SPACES               TO AU-USER
           STRING 'Day opened, prev=' BDC-PREV-DATE
                  DELIMITED BY SIZE  INTO AU-NARR
           WRITE AUDIT-REC
           CLOSE BDC AUDIT-LOG
           MOVE 0 TO RETURN-CODE
           GOBACK.

       END PROGRAM FACDLY01.
