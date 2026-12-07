       ID DIVISION.
       PROGRAM-ID. TRISTAR.
       AUTHOR. VILLANUEVA GRAFILO VIRAY.
       INSTALLATION. SCHOOL.
       DATE-WRITTEN. 12-06-2026.
       DATE-COMPILED. TODAY.
       SECURITY. FOR SIR ELY ONLY.
       REMARKS. THIS PROGRAM LISTS STUDENT ENROLMENT AND GRADES.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. MSI.
       OBJECT-COMPUTER. MSI.
       SPECIAL-NAMES.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT SUBJECT-IN ASSIGN TO "SUBJECT.TXT".
           SELECT FACULTY-IN ASSIGN TO "FACULTY.TXT".
           SELECT STUDENT-IN ASSIGN TO "STUDENT.TXT".
           SELECT GRADE-IN ASSIGN TO "GRADE.TXT".
           SELECT ENROLL-OUT ASSIGN TO "ENROLL.TXT".
           SELECT GRADES-OUT ASSIGN TO "GRADES.TXT".
       DATA DIVISION.
       FILE SECTION.
       FD  SUBJECT-IN
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 40 CHARACTERS
           DATA RECORD IS SUBJECT-REC.
       01  SUBJECT-REC.
           05 SUBJ-CODE PIC X(10).
           05 SJ-DESC PIC X(30).
       FD  FACULTY-IN
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 47 CHARACTERS
           DATA RECORD IS FACULTY-REC.
       01  FACULTY-REC.
           05 FI-SUBJ PIC X(10).
           05 FI-ID PIC X(12).
           05 FI-NAME PIC X(25).
       FD  STUDENT-IN
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 59 CHARACTERS
           DATA RECORD IS STUDENT-REC.
       01  STUDENT-REC.
           05 SI-SUBJ PIC X(10).
           05 SI-FAC PIC X(12).
           05 SI-NUM PIC X(12).
           05 SI-NAME PIC X(25).
       FD  GRADE-IN
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 40 CHARACTERS
           DATA RECORD IS GRADE-REC.
       01  GRADE-REC.
           05 GI-SUBJ PIC X(10).
           05 GI-FAC PIC X(12).
           05 GI-NUM PIC X(12).
           05 GI-MID PIC 9V99.
           05 GI-FIN PIC 9V99.
       FD  ENROLL-OUT
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 80 CHARACTERS
           DATA RECORD IS EOUT-LINE.
       01  EOUT-LINE PIC X(80).
       FD  GRADES-OUT
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 80 CHARACTERS
           DATA RECORD IS GOUT-LINE.
       01  GOUT-LINE PIC X(80).
       WORKING-STORAGE SECTION.
       01  EOF-SW PIC X(3) VALUE 'NO'.
       01  SUBJ-EOF PIC X(3) VALUE 'NO'.
       01  FAC-EOF PIC X(3) VALUE 'NO'.
       01  STUD-EOF PIC X(3) VALUE 'NO'.
       01  GRADE-EOF PIC X(3) VALUE 'NO'.
       01  PREV-SUBJ PIC X(10).
       01  PREV-FAC PIC X(12).
       01  SUBJ-CNT PIC 9(3) VALUE ZERO.
       01  TOT-CNT PIC 9(4) VALUE ZERO.
       01  PASS-CNT PIC 9(2) VALUE ZERO.
       01  FAIL-CNT PIC 9(2) VALUE ZERO.
       01  AVE-GRADE PIC 9V99 VALUE ZERO.
       01  TITLE-1.
           05 FILLER PIC X(32).
           05 FILLER PIC X(16) VALUE 'TRI-STAR ACADEMY'.
           05 FILLER PIC X(32).
       01  TITLE-2.
           05 FILLER PIC X(27).
           05 FILLER PIC X(25) VALUE 'GREENHILLS, SAN JUAN CITY'.
           05 FILLER PIC X(28).
       01  TITLE-3E.
           05 FILLER PIC X(28).
           05 FILLER PIC X(24) VALUE 'STUDENT ENROLMENT REPORT'.
           05 FILLER PIC X(28).
       01  TITLE-3G.
           05 FILLER PIC X(30).
           05 FILLER PIC X(20) VALUE 'STUDENT GRADE REPORT'.
           05 FILLER PIC X(30).
       01  SUBJ-LINE.
           05 FILLER PIC X(15) VALUE 'SUBJECT CODE : '.
           05 SL-CODE PIC X(10).
           05 FILLER PIC X(55).
       01  DESC-LINE.
           05 FILLER PIC X(22) VALUE 'SUBJECT DESCRIPTION : '.
           05 DS-DESC PIC X(30).
           05 FILLER PIC X(28).
       01  EHEADER-LINE.
           05 FILLER PIC X(5).
           05 FILLER PIC X(19) VALUE 'STUDENT NUMBER'.
           05 FILLER PIC X(25) VALUE 'STUDENT NAME'.
           05 FILLER PIC X(31).
       01  EDETAIL-LINE.
           05 FILLER PIC X(5).
           05 EL-NUM PIC X(12).
           05 FILLER PIC X(7).
           05 EL-NAME PIC X(25).
           05 FILLER PIC X(31).
       01  ETOTAL-LINE.
           05 FILLER PIC X(35)
              VALUE 'TOTAL NUMBER OF STUDENTS ENROLLED: '.
           05 ET-COUNT PIC Z99.
           05 FILLER PIC X(42).
       01  GRAND-LINE.
           05 FILLER PIC X(41)
              VALUE 'GRAND TOTAL NUMBER OF STUDENTS ENROLLED: '.
           05 GT-COUNT PIC Z,Z99.
           05 FILLER PIC X(34).
       01  FACID-LINE.
           05 FILLER PIC X(13) VALUE 'FACULTY ID : '.
           05 FL-ID PIC X(12).
           05 FILLER PIC X(55).
       01  FACNAME-LINE.
           05 FILLER PIC X(15) VALUE 'FACULTY NAME : '.
           05 FL-NAME PIC X(25).
           05 FILLER PIC X(40).
       01  GHEADER-LINE.
           05 FILLER PIC X(5).
           05 FILLER PIC X(19) VALUE 'STUDENT NUMBER'.
           05 FILLER PIC X(28) VALUE 'STUDENT NAME'.
           05 FILLER PIC X(15) VALUE 'AVERAGE GRADE'.
           05 FILLER PIC X(7) VALUE 'REMARKS'.
           05 FILLER PIC X(6).
       01  GDETAIL-LINE.
           05 FILLER PIC X(5).
           05 GL-NUM PIC X(12).
           05 FILLER PIC X(7).
           05 GL-NAME PIC X(25).
           05 FILLER PIC X(3).
           05 GL-AVE PIC 9.99.
           05 FILLER PIC X(11).
           05 GL-REM PIC X(6).
           05 FILLER PIC X(7).
       01  PASS-LINE.
           05 FILLER PIC X(37)
              VALUE 'TOTAL NUMBER OF STUDENTS WHO PASSED: '.
           05 PL-COUNT PIC Z9.
           05 FILLER PIC X(41).
       01  FAIL-LINE.
           05 FILLER PIC X(37)
              VALUE 'TOTAL NUMBER OF STUDENTS WHO FAILED: '.
           05 FL-COUNT PIC Z9.
           05 FILLER PIC X(41).
       SCREEN SECTION.
       01  OBLITERATE.
           05 BLANK SCREEN.
       PROCEDURE DIVISION.
       MAIN-RTN.
           PERFORM ENROLL-RTN.
           PERFORM GRADES-RTN.
           PERFORM FINISH-RTN.

      *     first routine (1)
       ENROLL-RTN.
               OPEN INPUT SUBJECT-IN
                    OUTPUT ENROLL-OUT.
               MOVE TITLE-1 TO EOUT-LINE.
               WRITE EOUT-LINE.
               MOVE TITLE-2 TO EOUT-LINE.
               WRITE EOUT-LINE.
               PERFORM EBLANK-RTN 2 TIMES.
               MOVE TITLE-3E TO EOUT-LINE.
               WRITE EOUT-LINE.
               PERFORM EBLANK-RTN 2 TIMES.
               MOVE 'NO' TO EOF-SW.
               MOVE ZERO TO TOT-CNT.
               MOVE 'NO' TO SUBJ-EOF.
               READ SUBJECT-IN AT END MOVE 'YES' TO SUBJ-EOF.
               PERFORM SUBJECT-RTN UNTIL SUBJ-EOF = 'YES'.
               MOVE TOT-CNT TO GT-COUNT.
               MOVE GRAND-LINE TO EOUT-LINE.
               WRITE EOUT-LINE.
               CLOSE SUBJECT-IN, ENROLL-OUT.
      
      *    main->enroll->subject (1.1)
       SUBJECT-RTN.
                   MOVE SUBJ-CODE TO PREV-SUBJ.
                   MOVE ZERO TO SUBJ-CNT.
                   PERFORM EHEADING-RTN.
                   PERFORM STUDENT-BREAK-RTN.
                   READ SUBJECT-IN AT END MOVE 'YES' TO SUBJ-EOF.
      
      *    m->enroll->subject->enroll heading (1.1.1)
      *    move subject code, description, and line to output line and 
      *    write it to the output file
       EHEADING-RTN.
                       MOVE SUBJ-CODE TO SL-CODE.
                       MOVE SJ-DESC TO DS-DESC.
                       MOVE SUBJ-LINE TO EOUT-LINE.
                       WRITE EOUT-LINE.
                       MOVE DESC-LINE TO EOUT-LINE.
                       WRITE EOUT-LINE.
                       MOVE EHEADER-LINE TO EOUT-LINE.
                       WRITE EOUT-LINE.

      *    SUBJECT-RTN subroutine 2 (1.1.2)
       STUDENT-BREAK-RTN.
                       MOVE 'NO' TO EOF-SW.
                       OPEN INPUT STUDENT-IN.
                       READ STUDENT-IN AT END MOVE 'YES' TO EOF-SW.
                       PERFORM STUDENT-RTN UNTIL EOF-SW = 'YES'.
                       CLOSE STUDENT-IN.
                       MOVE SUBJ-CNT TO ET-COUNT.
                       MOVE ETOTAL-LINE TO EOUT-LINE.
                       WRITE EOUT-LINE.
                       PERFORM EBLANK-RTN.

      *    STUDENT-BREAK-RTN subroutine (1.1.2.1)                 
       STUDENT-RTN.
                           IF SI-SUBJ = SUBJ-CODE
                               MOVE SI-NUM TO EL-NUM
                               MOVE SI-NAME TO EL-NAME
                               MOVE EDETAIL-LINE TO EOUT-LINE
                               WRITE EOUT-LINE
                               ADD 1 TO SUBJ-CNT
                               ADD 1 TO TOT-CNT.
                           READ STUDENT-IN AT END MOVE 'YES' TO EOF-SW.

      *    second routine na to!!! (2)
       GRADES-RTN.
           OPEN INPUT FACULTY-IN
                INPUT GRADE-IN
                OUTPUT GRADES-OUT.
           MOVE TITLE-1 TO GOUT-LINE.
           WRITE GOUT-LINE.
           MOVE TITLE-2 TO GOUT-LINE.
           WRITE GOUT-LINE.
           PERFORM GBLANK-RTN 2 TIMES.
           MOVE TITLE-3G TO GOUT-LINE.
           WRITE GOUT-LINE.
           PERFORM GBLANK-RTN 2 TIMES.
           MOVE 'NO' TO FAC-EOF.
           READ FACULTY-IN AT END MOVE 'YES' TO FAC-EOF.
           PERFORM FACULTY-RTN UNTIL FAC-EOF = 'YES'.
           CLOSE FACULTY-IN, GRADE-IN, GRADES-OUT.

      *    GRADES-RTN subroutine (2.1)
       FACULTY-RTN.
               MOVE FI-SUBJ TO PREV-SUBJ.
               MOVE FI-ID TO PREV-FAC.
               MOVE ZERO TO PASS-CNT.
               MOVE ZERO TO FAIL-CNT.
               PERFORM GHEADING-RTN.
               PERFORM GRADE-BREAK-RTN.
               READ FACULTY-IN AT END MOVE 'YES' TO FAC-EOF.
       
      *    FACULTY-RTN subroutine (2.1.1)
       GHEADING-RTN.
           MOVE FI-SUBJ TO SL-CODE.
           MOVE FI-ID TO FL-ID.
           MOVE FI-NAME TO FL-NAME.
           MOVE SUBJ-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.
           MOVE FACID-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.
           MOVE FACNAME-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.
           MOVE GHEADER-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.

       GRADE-RTN.
           IF GI-SUBJ = FI-SUBJ AND GI-FAC = FI-ID
               MOVE GI-NUM TO GL-NUM
               MOVE SPACES TO GL-NAME
               MOVE 'NO' TO STUD-EOF
               OPEN INPUT STUDENT-IN
               READ STUDENT-IN AT END MOVE 'YES' TO STUD-EOF
               END-READ
               PERFORM SNAME-RTN UNTIL STUD-EOF = 'YES'
               CLOSE STUDENT-IN
               COMPUTE AVE-GRADE ROUNDED =
                   (GI-MID + GI-FIN) / 2
               MOVE AVE-GRADE TO GL-AVE
               PERFORM REMARK-RTN
               MOVE GDETAIL-LINE TO GOUT-LINE
               WRITE GOUT-LINE.
           READ GRADE-IN AT END MOVE 'YES' TO GRADE-EOF.

       REMARK-RTN.
           IF AVE-GRADE NOT > 3.12
               MOVE 'PASSED' TO GL-REM
               ADD 1 TO PASS-CNT
           ELSE
               MOVE 'FAILED' TO GL-REM
               ADD 1 TO FAIL-CNT.

       SNAME-RTN.
           IF SI-SUBJ = GI-SUBJ AND SI-FAC = GI-FAC
               AND SI-NUM = GI-NUM
               MOVE SI-NAME TO GL-NAME.
           READ STUDENT-IN AT END MOVE 'YES' TO STUD-EOF.

       GRADE-BREAK-RTN.
           CLOSE GRADE-IN.
           OPEN INPUT GRADE-IN.
           MOVE 'NO' TO GRADE-EOF.
           READ GRADE-IN AT END MOVE 'YES' TO GRADE-EOF.
           PERFORM GRADE-RTN UNTIL GRADE-EOF = 'YES'.
           CLOSE GRADE-IN.
           OPEN INPUT GRADE-IN.
           MOVE PASS-CNT TO PL-COUNT.
           MOVE PASS-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.
           MOVE FAIL-CNT TO FL-COUNT.
           MOVE FAIL-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.
           PERFORM GBLANK-RTN.

       EBLANK-RTN.
           MOVE SPACES TO EOUT-LINE.
           WRITE EOUT-LINE.

       GBLANK-RTN.
           MOVE SPACES TO GOUT-LINE.
           WRITE GOUT-LINE.

       FINISH-RTN.
           DISPLAY OBLITERATE.
           DISPLAY 'REPORTS DONE.'.
           STOP RUN.
