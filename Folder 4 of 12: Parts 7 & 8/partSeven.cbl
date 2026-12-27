>>SOURCE FORMAT FREE
IDENTIFICATION DIVISION.
PROGRAM-ID. PART-SEVEN-CBL.

ENVIRONMENT DIVISION.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT BAR-FILE ASSIGN TO "input4.txt"
        ORGANIZATION IS LINE SEQUENTIAL.

DATA DIVISION.
FILE SECTION.
FD BAR-FILE.
01 BAR-LINE           PIC X(5000).

WORKING-STORAGE SECTION.
01 WS-EOF             PIC X VALUE "N".
01 WS-BAR.
   05 WS-CH           PIC X OCCURS 5000 TIMES.
01 WS-N               PIC 9(5).
01 WS-POS             PIC 9(5).
01 WS-CHAR            PIC X.
01 WS-P               PIC 9(5).
01 WS-I               PIC 9(5).
01 WS-J               PIC 9(5).
01 WS-KNOWN           PIC X.
01 WS-OK              PIC X.
01 WS-FOUND           PIC X.
01 WS-LINES           PIC 9(6) VALUE 0.
01 WS-MAXLEN          PIC 9(5) VALUE 0.
01 WS-TOTAL           PIC 9(9) VALUE 0.

PROCEDURE DIVISION.
MAIN-PARA.
    OPEN INPUT BAR-FILE
    PERFORM UNTIL WS-EOF = "Y"
        READ BAR-FILE
            AT END MOVE "Y" TO WS-EOF
            NOT AT END PERFORM PROCESS-LINE
        END-READ
    END-PERFORM
    CLOSE BAR-FILE
    DISPLAY WS-LINES " barcodes, longest " WS-MAXLEN
    DISPLAY "TOTAL INSTRUCTIONS: " WS-TOTAL
    STOP RUN.

PROCESS-LINE.
    MOVE 0 TO WS-N
    PERFORM VARYING WS-POS FROM 1 BY 1 UNTIL WS-POS > 5000
        MOVE BAR-LINE(WS-POS:1) TO WS-CHAR
        IF WS-CHAR = "r" OR "o" OR "y" OR "g" OR "b" OR "v" OR "?"
            ADD 1 TO WS-N
            MOVE WS-CHAR TO WS-CH(WS-N)
        END-IF
    END-PERFORM
    IF WS-N > 0
        ADD 1 TO WS-LINES
        IF WS-N > WS-MAXLEN
            MOVE WS-N TO WS-MAXLEN
        END-IF
        PERFORM FIND-PERIOD
    END-IF.

FIND-PERIOD.
    MOVE "N" TO WS-FOUND
    PERFORM VARYING WS-P FROM 1 BY 1
            UNTIL WS-P > WS-N OR WS-FOUND = "Y"
        MOVE "Y" TO WS-OK
        PERFORM VARYING WS-I FROM 1 BY 1
                UNTIL WS-I > WS-P OR WS-OK = "N"
            MOVE SPACE TO WS-KNOWN
            PERFORM VARYING WS-J FROM WS-I BY WS-P
                    UNTIL WS-J > WS-N OR WS-OK = "N"
                IF WS-CH(WS-J) NOT = "?"
                    IF WS-KNOWN = SPACE
                        MOVE WS-CH(WS-J) TO WS-KNOWN
                    ELSE
                        IF WS-CH(WS-J) NOT = WS-KNOWN
                            MOVE "N" TO WS-OK
                        END-IF
                    END-IF
                END-IF
            END-PERFORM
        END-PERFORM
        IF WS-OK = "Y"
            ADD WS-P TO WS-TOTAL
            MOVE "Y" TO WS-FOUND
        END-IF
    END-PERFORM.