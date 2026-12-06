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
           SELECT STUDENT-WORK ASSIGN TO "STUDWORK.TMP".
           SELECT GRADE-WORK ASSIGN TO "GRADWORK.TMP".
           SELECT STUDENT-SRT ASSIGN TO "STUDSORT.TXT".
           SELECT GRADE-SRT ASSIGN TO "GRADSORT.TXT".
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
       SD  STUDENT-WORK
           DATA RECORD IS STUDENT-WORK-REC.
       01  STUDENT-WORK-REC.
           05 SW-SUBJ PIC X(10).
           05 SW-FAC PIC X(12).
           05 SW-NUM PIC X(12).
           05 SW-NAME PIC X(25).
       SD  GRADE-WORK
           DATA RECORD IS GRADE-WORK-REC.
       01  GRADE-WORK-REC.
           05 GW-SUBJ PIC X(10).
           05 GW-FAC PIC X(12).
           05 GW-NUM PIC X(12).
           05 GW-MID PIC 9V99.
           05 GW-FIN PIC 9V99.
       FD  STUDENT-SRT
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 59 CHARACTERS
           DATA RECORD IS STUDENT-SRT-REC.
       01  STUDENT-SRT-REC.
           05 SS-SUBJ PIC X(10).
           05 SS-FAC PIC X(12).
           05 SS-NUM PIC X(12).
           05 SS-NAME PIC X(25).
       FD  GRADE-SRT
           LABEL RECORD IS STANDARD
           RECORD CONTAINS 40 CHARACTERS
           DATA RECORD IS GRADE-SRT-REC.
       01  GRADE-SRT-REC.
           05 GS-SUBJ PIC X(10).
           05 GS-FAC PIC X(12).
           05 GS-NUM PIC X(12).
           05 GS-MID PIC 9V99.
           05 GS-FIN PIC 9V99.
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
       PROCEDURE DIVISION.
       MAIN-RTN.
           SORT STUDENT-WORK
               ON ASCENDING KEY SW-SUBJ SW-NUM
               USING STUDENT-IN
               GIVING STUDENT-SRT.
           SORT GRADE-WORK
               ON ASCENDING KEY GW-SUBJ GW-FAC GW-NUM
               USING GRADE-IN
               GIVING GRADE-SRT.
           PERFORM ENROLL-RTN.
           PERFORM GRADES-RTN.
           PERFORM FINISH-RTN.

       ENROLL-RTN.
           OPEN INPUT STUDENT-SRT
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
           READ STUDENT-SRT AT END MOVE 'YES' TO EOF-SW.
           PERFORM SUBJECT-RTN UNTIL EOF-SW = 'YES'.
           MOVE TOT-CNT TO GT-COUNT.
           MOVE GRAND-LINE TO EOUT-LINE.
           WRITE EOUT-LINE.
           CLOSE STUDENT-SRT, ENROLL-OUT.

       SUBJECT-RTN.
           MOVE SS-SUBJ TO PREV-SUBJ.
           MOVE ZERO TO SUBJ-CNT.
           PERFORM EHEADING-RTN.
           PERFORM STUDENT-RTN UNTIL EOF-SW = 'YES'
               OR SS-SUBJ NOT = PREV-SUBJ.
           PERFORM ETOTAL-RTN.

       EHEADING-RTN.
           MOVE SS-SUBJ TO SL-CODE.
           MOVE SPACES TO DS-DESC.
           MOVE 'NO' TO SUBJ-EOF.
           OPEN INPUT SUBJECT-IN.
           READ SUBJECT-IN AT END MOVE 'YES' TO SUBJ-EOF.
           PERFORM DESC-RTN UNTIL SUBJ-EOF = 'YES'.
           CLOSE SUBJECT-IN.
           MOVE SUBJ-LINE TO EOUT-LINE.
           WRITE EOUT-LINE.
           MOVE DESC-LINE TO EOUT-LINE.
           WRITE EOUT-LINE.
           MOVE EHEADER-LINE TO EOUT-LINE.
           WRITE EOUT-LINE.

       DESC-RTN.
           IF SUBJ-CODE = SS-SUBJ
               MOVE SJ-DESC TO DS-DESC.
           READ SUBJECT-IN AT END MOVE 'YES' TO SUBJ-EOF.

       STUDENT-RTN.
           MOVE SS-NUM TO EL-NUM.
           MOVE SS-NAME TO EL-NAME.
           MOVE EDETAIL-LINE TO EOUT-LINE.
           WRITE EOUT-LINE.
           ADD 1 TO SUBJ-CNT.
           ADD 1 TO TOT-CNT.
           READ STUDENT-SRT AT END MOVE 'YES' TO EOF-SW.

       ETOTAL-RTN.
           MOVE SUBJ-CNT TO ET-COUNT.
           MOVE ETOTAL-LINE TO EOUT-LINE.
           WRITE EOUT-LINE.
           PERFORM EBLANK-RTN.

       GRADES-RTN.
           OPEN INPUT GRADE-SRT
                OUTPUT GRADES-OUT.
           MOVE TITLE-1 TO GOUT-LINE.
           WRITE GOUT-LINE.
           MOVE TITLE-2 TO GOUT-LINE.
           WRITE GOUT-LINE.
           PERFORM GBLANK-RTN 2 TIMES.
           MOVE TITLE-3G TO GOUT-LINE.
           WRITE GOUT-LINE.
           PERFORM GBLANK-RTN 2 TIMES.
           MOVE 'NO' TO EOF-SW.
           READ GRADE-SRT AT END MOVE 'YES' TO EOF-SW.
           PERFORM FACULTY-RTN UNTIL EOF-SW = 'YES'.
           CLOSE GRADE-SRT, GRADES-OUT.

       FACULTY-RTN.
           MOVE GS-SUBJ TO PREV-SUBJ.
           MOVE GS-FAC TO PREV-FAC.
           MOVE ZERO TO PASS-CNT.
           MOVE ZERO TO FAIL-CNT.
           PERFORM GHEADING-RTN.
           PERFORM GRADE-RTN UNTIL EOF-SW = 'YES'
               OR GS-SUBJ NOT = PREV-SUBJ
               OR GS-FAC NOT = PREV-FAC.
           PERFORM GTOTAL-RTN.

       GHEADING-RTN.
           MOVE GS-SUBJ TO SL-CODE.
           MOVE GS-FAC TO FL-ID.
           MOVE SPACES TO FL-NAME.
           MOVE 'NO' TO FAC-EOF.
           OPEN INPUT FACULTY-IN.
           READ FACULTY-IN AT END MOVE 'YES' TO FAC-EOF.
           PERFORM FNAME-RTN UNTIL FAC-EOF = 'YES'.
           CLOSE FACULTY-IN.
           MOVE SUBJ-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.
           MOVE FACID-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.
           MOVE FACNAME-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.
           MOVE GHEADER-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.

       FNAME-RTN.
           IF FI-SUBJ = GS-SUBJ AND FI-ID = GS-FAC
               MOVE FI-NAME TO FL-NAME.
           READ FACULTY-IN AT END MOVE 'YES' TO FAC-EOF.

       GRADE-RTN.
           MOVE GS-NUM TO GL-NUM.
           MOVE SPACES TO GL-NAME.
           MOVE 'NO' TO STUD-EOF.
           OPEN INPUT STUDENT-IN.
           READ STUDENT-IN AT END MOVE 'YES' TO STUD-EOF.
           PERFORM SNAME-RTN UNTIL STUD-EOF = 'YES'.
           CLOSE STUDENT-IN.
           COMPUTE AVE-GRADE ROUNDED = (GS-MID + GS-FIN) / 2.
           MOVE AVE-GRADE TO GL-AVE.
           IF AVE-GRADE NOT > 3.12
               MOVE 'PASSED' TO GL-REM
               ADD 1 TO PASS-CNT
           ELSE
               MOVE 'FAILED' TO GL-REM
               ADD 1 TO FAIL-CNT.
           MOVE GDETAIL-LINE TO GOUT-LINE.
           WRITE GOUT-LINE.
           READ GRADE-SRT AT END MOVE 'YES' TO EOF-SW.

       SNAME-RTN.
           IF SI-SUBJ = GS-SUBJ AND SI-FAC = GS-FAC
               AND SI-NUM = GS-NUM
               MOVE SI-NAME TO GL-NAME.
           READ STUDENT-IN AT END MOVE 'YES' TO STUD-EOF.

       GTOTAL-RTN.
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
           DISPLAY 'REPORTS DONE.'.
           STOP RUN.
