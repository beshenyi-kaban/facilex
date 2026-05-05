      ******************************************************************
      *  FACERR - Standard error / return-code constants               *
      ******************************************************************
       01  FAC-RC-CONSTANTS.
           05  FAC-RC-OK                PIC S9(04) COMP VALUE +0000.
           05  FAC-RC-WARN              PIC S9(04) COMP VALUE +0004.
           05  FAC-RC-ERR               PIC S9(04) COMP VALUE +0008.
           05  FAC-RC-FATAL             PIC S9(04) COMP VALUE +0016.

           05  FAC-EC-OK                PIC X(04) VALUE 'E000'.
           05  FAC-EC-NOT-FOUND         PIC X(04) VALUE 'E101'.
           05  FAC-EC-DUP-KEY           PIC X(04) VALUE 'E102'.
           05  FAC-EC-OVER-COMMIT       PIC X(04) VALUE 'E201'.
           05  FAC-EC-MATURED           PIC X(04) VALUE 'E202'.
           05  FAC-EC-BAD-CCY           PIC X(04) VALUE 'E203'.
           05  FAC-EC-BAD-DATE          PIC X(04) VALUE 'E204'.
           05  FAC-EC-RATE-MISSING      PIC X(04) VALUE 'E301'.
           05  FAC-EC-FX-MISSING        PIC X(04) VALUE 'E302'.
           05  FAC-EC-LEN-PCT-OFF       PIC X(04) VALUE 'E401'.
           05  FAC-EC-WATERFALL-NEG     PIC X(04) VALUE 'E501'.
           05  FAC-EC-GL-UNBALANCED     PIC X(04) VALUE 'E601'.
           05  FAC-EC-VSAM              PIC X(04) VALUE 'E901'.
           05  FAC-EC-DB2               PIC X(04) VALUE 'E902'.

       01  FAC-MSG-AREA.
           05  MSG-EC                   PIC X(04).
           05  MSG-SEV                  PIC X(01).
      *        I=Info, W=Warn, E=Error, F=Fatal
           05  MSG-PROG                 PIC X(08).
           05  MSG-TS                   PIC X(26).
           05  MSG-TEXT                 PIC X(120).
