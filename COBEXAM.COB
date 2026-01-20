       IDENTIFICATION DIVISION.
       PROGRAM-ID. PRACTICAL-EXAM.
       AUTHOR. AMATAYAKUL.
       DATE-WRITTEN. JAN 19, 2026.
       DATE-COMPILED. JAN 19, 2026.
       SECURITY. PRESENTED TO MY PROFESSOR
       REMARKS. DEPTAL FINALS BATCH 1.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. WINDOWS-11-PC.
       OBJECT-COMPUTER. WINDOWS-11-PC.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INFILE ASSIGN TO 'C:\COBOL\SACLES.TXT'.

       DATA DIVISION.
       FILE SECTION.

       FD  INFILE.
       01  INREC.
           05 IN-MCODE PIC 9(2).
           05 IN-SCODE PIC 9(1).
           05 IN-TCODE PIC 9(1).
           05 IN-VIEW  PIC 9(6).

       WORKING-STORAGE SECTION.
       01  EOF-FLAG PIC X VALUE 'N'.
       01  ANS PIC X VALUE 'Y'.
       01  SCODE PIC 9(1) VALUE ZERO.
       01  NAMES PIC X(25) VALUE SPACES.
       01  MCODE PIC 9(2) VALUE ZERO.
       01  MNAME PIC X(12) VALUE SPACES.
       01  TCODE PIC 9(1) VALUE ZERO.
       01  AIR PIC X(12) VALUE SPACES.
       01  VIEW PIC 9(6) VALUE ZERO.
       01  TOTAL-VIEW PIC 9(8) VALUE ZERO.
       01  RECORD-COUNT PIC 999 VALUE ZERO.

       01  HDG.
           05 FILLER PIC X(22) VALUE SPACES.
           05 FILLER PIC X(36) 
           VALUE "Television's Leading Primetime Shows".
           05 FILLER PIC X(22) VALUE SPACES.

       01  HDG1.
           05 FILLER PIC X(27) VALUE SPACES.
           05 FILLER PIC X(23) 
           VALUE "ABS-CBN and GMA Network".
           05 FILLER PIC X(28) VALUE SPACES.
       
       01  HDG2.
           05 FILLER PIC X(24) VALUE SPACES.
           05 FILLER PIC X(31)
           VALUE "January - December, 2025 Survey".
           05 FILLER PIC X(25) VALUE SPACES.
       
       01  COLHDG.
           05 FILLER PIC X(11) VALUE SPACES.
           05 FILLER PIC X(10) VALUE "Month Name".
           05 FILLER PIC X(17) VALUE SPACES.
           05 FILLER PIC X(7) VALUE "TV Show".
           05 FILLER PIC X(11) VALUE SPACES.
           05 FILLER PIC X(18) VALUE "No. of Televiewers".
           05 FILLER PIC X(6) VALUE SPACES.

       01  TVDATA.
           05 FILLER PIC X(9) VALUE SPACES.
           05 OUT-MNAME PIC X(12).
           05 FILLER PIC X(13) VALUE SPACES.
           05 OUT-NAMES PIC X(25).
           05 FILLER PIC X(5) VALUE SPACES.
           05 OUT-VIEW PIC Z,ZZZ,ZZ9.
           05 FILLER PIC X(5) VALUE SPACES.

       01  TOTAL-LINE.
           05 FILLER PIC X(40) VALUE SPACES.
           05 FILLER PIC X(15) VALUE "TOTAL VIEWERS: ".
           05 OUT-TOTAL PIC ZZ,ZZZ,ZZ9.

       SCREEN SECTION.
       01  CLRSCR.
           05 BLANK SCREEN.

       PROCEDURE DIVISION.

       MAIN-RTN.
           DISPLAY CLRSCR.
           OPEN OUTPUT INFILE.
           PERFORM PROCESS-RTN THRU PROCESS-END
           UNTIL ANS = 'N' OR ANS = 'n'.
           CLOSE INFILE.
           
           PERFORM DISPLAY-REPORT.
           STOP RUN.

       PROCESS-RTN.
           DISPLAY CLRSCR.
           DISPLAY HDG LINE 1.
           DISPLAY HDG1 LINE 2.
           DISPLAY HDG2 LINE 3.
           
           MOVE ZERO TO SCODE.
           DISPLAY (5, 2) "Show Code: ".
           PERFORM UNTIL SCODE < 5 AND SCODE > 0 THEN
              ACCEPT (5, 40) SCODE
           END-PERFORM.
           DISPLAY (6, 2) "Name of the Show: ".
           PERFORM GET-SHOW-NAME.
           DISPLAY (6, 40) NAMES.

           MOVE ZERO TO MCODE.
           DISPLAY (7, 2) "Month Code (1-12): ".
           PERFORM UNTIL MCODE < 13 AND MCODE > 0
              ACCEPT (7, 40) MCODE
           END-PERFORM.
           DISPLAY (8, 2) "Month: ".
           PERFORM GET-MONTH-NAME.
           DISPLAY (8, 40) MNAME.
           
           MOVE ZERO TO TCODE.
           DISPLAY (9, 2) "Time Code: ".
           PERFORM UNTIL TCODE > 0 AND TCODE < 3
              ACCEPT (9, 40) TCODE
           END-PERFORM.
           DISPLAY (10, 2) "Air Time: ".
           IF TCODE = 1 THEN
              MOVE "1200-230PM" TO AIR
           ELSE
              MOVE "800-1000PM" TO AIR
           END-IF.
           DISPLAY (10, 40) AIR.
           
           DISPLAY (11, 2) "Number of Televiewers: ".
           ACCEPT (11, 40) VIEW.
           
           MOVE MCODE TO IN-MCODE.
           MOVE SCODE TO IN-SCODE.
           MOVE TCODE TO IN-TCODE.
           MOVE VIEW TO IN-VIEW.
           WRITE INREC.
           
           DISPLAY (12, 2) "Another entry?: ".
           ACCEPT (12, 40) ANS.

       PROCESS-END.
           EXIT.

       GET-MONTH-NAME.
           EVALUATE MCODE
              WHEN 1 MOVE "January" TO MNAME
              WHEN 2 MOVE "February" TO MNAME
              WHEN 3 MOVE "March" TO MNAME
              WHEN 4 MOVE "April" TO MNAME
              WHEN 5 MOVE "May" TO MNAME
              WHEN 6 MOVE "June" TO MNAME
              WHEN 7 MOVE "July" TO MNAME
              WHEN 8 MOVE "August" TO MNAME
              WHEN 9 MOVE "September" TO MNAME
              WHEN 10 MOVE "October" TO MNAME
              WHEN 11 MOVE "November" TO MNAME
              WHEN 12 MOVE "December" TO MNAME
           END-EVALUATE.

       GET-SHOW-NAME.
           EVALUATE SCODE
              WHEN 1 MOVE "Eat Bulaga" TO NAMES
              WHEN 2 MOVE "Its Showtime" TO NAMES
              WHEN 3 MOVE "PBB" TO NAMES
              WHEN 4 MOVE "Probinsyano" TO NAMES
           END-EVALUATE.

       DISPLAY-REPORT.
           DISPLAY CLRSCR.
           DISPLAY HDG LINE 1.
           DISPLAY HDG1 LINE 2.
           DISPLAY HDG2 LINE 3.
           DISPLAY " ".
           DISPLAY COLHDG.
           DISPLAY " ".
           
           OPEN INPUT INFILE.
           MOVE 'N' TO EOF-FLAG.
           PERFORM READ-AND-DISPLAY UNTIL EOF-FLAG = 'Y'.
           
           DISPLAY " ".
           MOVE TOTAL-VIEW TO OUT-TOTAL.
           DISPLAY TOTAL-LINE.
           CLOSE INFILE.

       READ-AND-DISPLAY.
           READ INFILE
              AT END MOVE 'Y' TO EOF-FLAG
              NOT AT END PERFORM DISPLAY-RECORD
           END-READ.

       DISPLAY-RECORD.
           MOVE IN-MCODE TO MCODE.
           PERFORM GET-MONTH-NAME.
           MOVE MNAME TO OUT-MNAME.
           
           MOVE IN-SCODE TO SCODE.
           PERFORM GET-SHOW-NAME.
           MOVE NAMES TO OUT-NAMES.
           
           MOVE IN-VIEW TO VIEW.
           MOVE VIEW TO OUT-VIEW.
           
           ADD VIEW TO TOTAL-VIEW.
           ADD 1 TO RECORD-COUNT.
           
           DISPLAY TVDATA.