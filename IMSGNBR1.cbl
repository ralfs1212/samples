       IDENTIFICATION DIVISION.
       PROGRAM-ID. IMSGNBR1.
      *-----------------------------------------------------------------
      * IMSGNBR1
      *
      * Example for an IMS GN read loop with control break processing.
      * The program reads one IMS data base sequentially by GN until
      * end of data base or until a maximum counter is reached.
      *
      * Program control is modeled after CNTRLBR1:
      *    - Housekeeping
      *    - Process data until EOF / maximum / database error
      *    - Wrap-up
      *
      * IMS notes:
      *    - Adjust DB-PCB-MASK to the PCB mask generated for your PSB.
      *    - Adjust DB-SEGMENT-IO-AREA to the real segment layout.
      *    - For a restricted path, add one or more SSA parameters to
      *      the CBLTDLI call in 700-GN-DATABASE.
      *-----------------------------------------------------------------
       AUTHOR. RALLO.

       ENVIRONMENT DIVISION.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT REPORT-FILE ASSIGN TO PRTLINE
           ORGANIZATION IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.

       FD  REPORT-FILE
           RECORD CONTAINS 132 CHARACTERS
           DATA RECORD IS REPORT-RECORD.
       01  REPORT-RECORD                 PIC X(132).

       WORKING-STORAGE SECTION.

       01  DLI-FUNCTIONS.
           05 DLI-GN                     PIC X(4) VALUE 'GN  '.

       01  PROGRAM-SWITCHES.
           05 LEVEL-CONTROL              PIC 9(3) VALUE 99.
              88 DETAIL-PROCESS                   VALUE 0.
              88 GROUP-CONTROL-BREAK              VALUE 10.
              88 INITIAL-SEGMENT                  VALUE 99.
              88 END-OF-DATABASE                 VALUE 100.
              88 MAXIMUM-REACHED                 VALUE 110.
              88 DATABASE-ERROR                  VALUE 900.
              88 END-OF-PROCESS                  VALUE 100 110 900.

       01  WORKING-NUMERICS.
           05 WS-MAX-READ-COUNT          PIC 9(7) VALUE 0001000.
           05 WS-READ-COUNT              PIC 9(7) VALUE ZERO.
           05 WS-GROUP-COUNT             PIC 9(7) VALUE ZERO.
           05 WS-TOTAL-COUNT             PIC 9(7) VALUE ZERO.
           05 WS-GROUP-NO                PIC 9(5) VALUE ZERO.

      *-----------------------------------------------------------------
      * Example IMS segment layout. Replace these fields with the
      * segment layout of the segment returned by the GN call.
      *-----------------------------------------------------------------
       01  DB-SEGMENT-IO-AREA.
           05 DB-GROUP-KEY               PIC X(10).
           05 DB-ELEMENT-NO              PIC X(10).
           05 DB-ELEMENT-TEXT            PIC X(50).
           05 FILLER                     PIC X(430).

       01  HOLD-SEGMENT.
           05 HOLD-GROUP-KEY             PIC X(10).
           05 HOLD-ELEMENT-NO            PIC X(10).
           05 HOLD-ELEMENT-TEXT          PIC X(50).
           05 FILLER                     PIC X(430).

       01  GROUP-HEADER.
           05 FILLER                     PIC X(13) VALUE 'GROUP KEY : '.
           05 RPT-GROUP-KEY              PIC X(10).
           05 FILLER                     PIC X(109) VALUE SPACES.

       01  DETAIL-LINE.
           05 FILLER                     PIC X(3) VALUE SPACES.
           05 FILLER                     PIC X(10) VALUE 'ELEMENT: '.
           05 RPT-ELEMENT-NO             PIC X(10).
           05 FILLER                     PIC X(3) VALUE SPACES.
           05 RPT-ELEMENT-TEXT           PIC X(50).
           05 FILLER                     PIC X(56) VALUE SPACES.

       01  GROUP-TRAILER.
           05 FILLER                   PIC X(15) VALUE 'GROUP COUNT : '.
           05 RPT-GROUP-COUNT            PIC Z,ZZZ,ZZ9.
           05 FILLER                     PIC X(108) VALUE SPACES.

       01  TOTAL-TRAILER.
           05 FILLER                   PIC X(15) VALUE 'TOTAL COUNT : '.
           05 RPT-TOTAL-COUNT            PIC Z,ZZZ,ZZ9.
           05 FILLER                     PIC X(8) VALUE ' GROUPS '.
           05 RPT-GROUP-NO               PIC ZZZZ9.
           05 FILLER                     PIC X(96) VALUE SPACES.

       01  STATUS-LINE.
           05 FILLER                     PIC X(13) VALUE 'IMS STATUS: '.
           05 RPT-STATUS-CODE            PIC X(2).
           05 FILLER                     PIC X(117) VALUE SPACES.

       01  BLANK-LINE                    PIC X(132) VALUE SPACES.

       LINKAGE SECTION.

      *-----------------------------------------------------------------
      * Example PCB mask. The exact layout depends on IMS generation and
      * local standards. The status code is the important field for this
      * example.
      *-----------------------------------------------------------------
       01  DB-PCB-MASK.
           05 PCB-DBD-NAME               PIC X(8).
           05 PCB-SEGMENT-LEVEL          PIC XX.
           05 PCB-STATUS-CODE            PIC XX.
           05 PCB-PROC-OPTIONS           PIC X(4).
           05 PCB-RESERVED               PIC X(4).
           05 PCB-SEGMENT-NAME           PIC X(8).
           05 PCB-KEY-LENGTH             PIC S9(5) COMP.
           05 PCB-NUMBER-SENS-SEGS       PIC S9(5) COMP.
           05 PCB-KEY-FEEDBACK           PIC X(50).

       PROCEDURE DIVISION USING DB-PCB-MASK.

       PROCEDURE-MAIN.

           PERFORM 000-HOUSEKEEPING.
           PERFORM 300-PROCESS-DATA UNTIL END-OF-PROCESS.
           PERFORM 900-WRAP-UP.
           GOBACK.

       000-HOUSEKEEPING.

           OPEN OUTPUT REPORT-FILE.
           INITIALIZE WORKING-NUMERICS.
           PERFORM 700-GN-DATABASE.
           IF NOT END-OF-PROCESS
              MOVE 99 TO LEVEL-CONTROL
           END-IF.

      *****************************************************************
      * Control Break Driver Logic
      *
      * After each GN call, LEVEL-CONTROL contains one of these states:
      *    99 - First segment read
      *    10 - New group key
      *     0 - Same group key
      *   100 - End of IMS data base
      *   110 - Maximum counter reached
      *   900 - IMS database error
      *****************************************************************
       300-PROCESS-DATA.

           MOVE DB-SEGMENT-IO-AREA TO HOLD-SEGMENT.

           IF INITIAL-SEGMENT OR GROUP-CONTROL-BREAK
              PERFORM 400-GROUP-INITIAL
           END-IF.

           PERFORM 500-ELEMENT-NORMAL-PROCESS.
           PERFORM 700-GN-DATABASE.

           IF GROUP-CONTROL-BREAK
              OR END-OF-DATABASE
              OR MAXIMUM-REACHED
              OR DATABASE-ERROR
              PERFORM 600-GROUP-SUMMARY
           END-IF.

       400-GROUP-INITIAL.

           MOVE ZERO                     TO WS-GROUP-COUNT.
           ADD 1                         TO WS-GROUP-NO.
           MOVE HOLD-GROUP-KEY           TO RPT-GROUP-KEY.
           WRITE REPORT-RECORD           FROM BLANK-LINE.
           WRITE REPORT-RECORD           FROM GROUP-HEADER.

       500-ELEMENT-NORMAL-PROCESS.

           MOVE HOLD-ELEMENT-NO          TO RPT-ELEMENT-NO.
           MOVE HOLD-ELEMENT-TEXT        TO RPT-ELEMENT-TEXT.
           WRITE REPORT-RECORD           FROM DETAIL-LINE.

           ADD 1                         TO WS-GROUP-COUNT.
           ADD 1                         TO WS-TOTAL-COUNT.

       600-GROUP-SUMMARY.

           MOVE WS-GROUP-COUNT           TO RPT-GROUP-COUNT.
           WRITE REPORT-RECORD           FROM GROUP-TRAILER.

      *****************************************************************
      * IMS GN Read
      *
      * Status code handling:
      *    blanks - successful call
      *    GB     - end of data base reached by GN
      *    other  - database error, stop normal processing
      *****************************************************************
       700-GN-DATABASE.

           IF WS-READ-COUNT >= WS-MAX-READ-COUNT
              MOVE 110                   TO LEVEL-CONTROL
           ELSE
              CALL 'CBLTDLI' USING DLI-GN
                                    DB-PCB-MASK
                                    DB-SEGMENT-IO-AREA
              ADD 1                      TO WS-READ-COUNT
              PERFORM 710-CHECK-STATUS-CODE
           END-IF.

       710-CHECK-STATUS-CODE.

           EVALUATE PCB-STATUS-CODE
              WHEN SPACES
                 PERFORM 720-SET-LEVEL-CONTROL
              WHEN 'GB'
                 MOVE 100                TO LEVEL-CONTROL
              WHEN OTHER
                 MOVE 900                TO LEVEL-CONTROL
                 PERFORM 730-DATABASE-ERROR
           END-EVALUATE.

       720-SET-LEVEL-CONTROL.

           IF INITIAL-SEGMENT
              CONTINUE
           ELSE
              IF DB-GROUP-KEY NOT = HOLD-GROUP-KEY
                 MOVE 10                 TO LEVEL-CONTROL
              ELSE
                 MOVE 0                  TO LEVEL-CONTROL
              END-IF
           END-IF.

       730-DATABASE-ERROR.

           MOVE PCB-STATUS-CODE          TO RPT-STATUS-CODE.
           WRITE REPORT-RECORD           FROM BLANK-LINE.
           WRITE REPORT-RECORD           FROM STATUS-LINE.
           DISPLAY 'IMS DATABASE ERROR. STATUS CODE: ' PCB-STATUS-CODE.

       900-WRAP-UP.

           MOVE WS-TOTAL-COUNT           TO RPT-TOTAL-COUNT.
           MOVE WS-GROUP-NO              TO RPT-GROUP-NO.
           WRITE REPORT-RECORD           FROM BLANK-LINE.
           WRITE REPORT-RECORD           FROM TOTAL-TRAILER.

           IF MAXIMUM-REACHED
              DISPLAY 'MAXIMUM READ COUNT REACHED: ' WS-MAX-READ-COUNT
           END-IF.

           CLOSE REPORT-FILE.
