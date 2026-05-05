      ******************************************************************
      *  FACLEND  -  Lender / syndicate participation record           *
      *  VSAM KSDS, key = FAC-ID + LENDER-ID                           *
      *  Sum of LENDER-PCT for a facility MUST equal 100.000000.       *
      ******************************************************************
       01  FAC-LENDER-REC.
           05  LEN-FAC-ID               PIC X(12).
           05  LEN-LENDER-ID            PIC X(10).
           05  LEN-LENDER-NAME          PIC X(40).
           05  LEN-LENDER-PCT           PIC S9(03)V9(6) COMP-3.
           05  LEN-COMMIT-SHARE         PIC S9(13)V99   COMP-3.
           05  LEN-FUNDED-SHARE         PIC S9(13)V99   COMP-3.
           05  LEN-LC-SHARE             PIC S9(13)V99   COMP-3.
           05  LEN-ACCRUED-INT          PIC S9(13)V99   COMP-3.
           05  LEN-ACCRUED-FEES         PIC S9(13)V99   COMP-3.
           05  LEN-ROLE                 PIC X(02).
      *        AG=Agent, AR=Arranger, LP=Lead Participant, PT=Participant
           05  LEN-ASSIGN-DATE          PIC 9(08).
           05  LEN-ASSIGN-FROM          PIC X(10).
           05  LEN-STATUS               PIC X(02).
           05  LEN-SETTLE-INSTR-ID      PIC X(12).
           05  LEN-FILLER               PIC X(40).
