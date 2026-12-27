>>SOURCE FORMAT FREE
IDENTIFICATION DIVISION.
PROGRAM-ID. PART-NINE-CBL.

ENVIRONMENT DIVISION.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT BTN-FILE ASSIGN TO "input5.txt"
        ORGANIZATION IS LINE SEQUENTIAL.

DATA DIVISION.
FILE SECTION.
FD BTN-FILE.
01 BTN-LINE           PIC X(5000).

WORKING-STORAGE SECTION.
01 WS-EOF             PIC X VALUE "N".
01 WS-BTNS.
   05 WS-BTN OCCURS 300 TIMES.
      10 B-TYPE       PIC 9.
      10 B-A-STR      PIC X(20).
      10 B-A-LEN      PIC 99.
      10 B-A-NUM      PIC 9(18).
      10 B-B-STR      PIC X(20).
      10 B-B-LEN      PIC 99.
01 WS-NBTN            PIC 999 VALUE 0.
01 WS-IN-TOK          PIC X VALUE "N".
01 WS-TOK             PIC X(40).
01 WS-TLEN            PIC 99 VALUE 0.
01 WS-POS             PIC 9(5).
01 WS-CHAR            PIC X.
01 WS-I               PIC 99.

01 WS-VALS.
   05 S-VAL           PIC 9(18) OCCURS 200000 TIMES.
01 WS-NS              PIC 9(6) VALUE 0.
01 WS-PS              PIC 9(6).
01 WS-PE              PIC 9(6).
01 WS-NEW-START       PIC 9(6).
01 WS-ROUND           PIC 9.
01 WS-X               PIC 9(6).
01 WS-Y               PIC 9(6).
01 WS-BI              PIC 999.
01 WS-CUR             PIC 9(18).
01 WS-NEW             PIC 9(18).
01 WS-OVF             PIC X.
01 WS-FOUND           PIC X.
01 WS-SUM             PIC 9(18) VALUE 0.

01 WS-EDIT            PIC Z(17)9.
01 WS-STR             PIC X(40).
01 WS-SLEN            PIC 99.
01 WS-OUT             PIC X(80).
01 WS-OLEN            PIC 99.
01 WS-K               PIC 99.
01 WS-ALEN            PIC 99.
01 WS-BLEN            PIC 99.
01 WS-Q               PIC 9(18).
01 WS-R               PIC 9.
01 WS-PLACE           PIC 9(18).

PROCEDURE DIVISION.
MAIN-PARA.
    OPEN INPUT BTN-FILE
    PERFORM UNTIL WS-EOF = "Y"
        READ BTN-FILE
            AT END MOVE "Y" TO WS-EOF
            NOT AT END PERFORM SCAN-LINE
        END-READ
    END-PERFORM
    CLOSE BTN-FILE
    DISPLAY WS-NBTN " buttons"

    MOVE 1 TO WS-NS
    MOVE 0 TO S-VAL(1)
    MOVE 1 TO WS-PS
    MOVE 1 TO WS-PE
    PERFORM VARYING WS-ROUND FROM 1 BY 1 UNTIL WS-ROUND > 3
        COMPUTE WS-NEW-START = WS-NS + 1
        PERFORM VARYING WS-X FROM WS-PS BY 1 UNTIL WS-X > WS-PE
            MOVE S-VAL(WS-X) TO WS-CUR
            PERFORM VARYING WS-BI FROM 1 BY 1 UNTIL WS-BI > WS-NBTN
                PERFORM APPLY-BTN
                IF WS-OVF = "N"
                    PERFORM ADD-IF-NEW
                END-IF
            END-PERFORM
        END-PERFORM
        MOVE WS-NEW-START TO WS-PS
        MOVE WS-NS TO WS-PE
    END-PERFORM

    PERFORM VARYING WS-X FROM 1 BY 1 UNTIL WS-X > WS-NS
        ADD S-VAL(WS-X) TO WS-SUM
    END-PERFORM
    DISPLAY WS-NS " distinct reachable numbers"
    DISPLAY "SUM: " WS-SUM
    STOP RUN.

SCAN-LINE.
    PERFORM VARYING WS-POS FROM 1 BY 1 UNTIL WS-POS > 5000
        MOVE BTN-LINE(WS-POS:1) TO WS-CHAR
        EVALUATE TRUE
            WHEN WS-CHAR = "["
                MOVE "Y" TO WS-IN-TOK
                MOVE 0 TO WS-TLEN
                MOVE SPACES TO WS-TOK
            WHEN WS-CHAR = "]"
                IF WS-IN-TOK = "Y"
                    PERFORM CLASSIFY-TOKEN
                    MOVE "N" TO WS-IN-TOK
                END-IF
            WHEN WS-IN-TOK = "Y"
                IF WS-TLEN < 40
                    ADD 1 TO WS-TLEN
                    MOVE WS-CHAR TO WS-TOK(WS-TLEN:1)
                END-IF
        END-EVALUATE
    END-PERFORM.

CLASSIFY-TOKEN.
    ADD 1 TO WS-NBTN
    MOVE SPACES TO B-A-STR(WS-NBTN) B-B-STR(WS-NBTN)
    MOVE 0 TO B-A-LEN(WS-NBTN) B-B-LEN(WS-NBTN) B-A-NUM(WS-NBTN)
    EVALUATE TRUE
        WHEN WS-TLEN = 3 AND WS-TOK(1:3) = "oct"
            MOVE 5 TO B-TYPE(WS-NBTN)
        WHEN WS-TLEN = 4 AND WS-TOK(1:4) = "bksp"
            MOVE 6 TO B-TYPE(WS-NBTN)
        WHEN WS-TOK(1:1) = "*"
            MOVE 2 TO B-TYPE(WS-NBTN)
            COMPUTE B-A-LEN(WS-NBTN) = WS-TLEN - 1
            MOVE WS-TOK(2:WS-TLEN - 1) TO B-A-STR(WS-NBTN)
            COMPUTE B-A-NUM(WS-NBTN) =
                FUNCTION NUMVAL(WS-TOK(2:WS-TLEN - 1))
        WHEN WS-TOK(1:1) = "/"
            MOVE 3 TO B-TYPE(WS-NBTN)
            COMPUTE B-A-LEN(WS-NBTN) = WS-TLEN - 1
            MOVE WS-TOK(2:WS-TLEN - 1) TO B-A-STR(WS-NBTN)
            COMPUTE B-A-NUM(WS-NBTN) =
                FUNCTION NUMVAL(WS-TOK(2:WS-TLEN - 1))
        WHEN OTHER
            MOVE 0 TO WS-I
            PERFORM VARYING WS-K FROM 1 BY 1
                    UNTIL WS-K >= WS-TLEN OR WS-I > 0
                IF WS-TOK(WS-K:2) = "->"
                    MOVE WS-K TO WS-I
                END-IF
            END-PERFORM
            IF WS-I > 0
                MOVE 4 TO B-TYPE(WS-NBTN)
                COMPUTE B-A-LEN(WS-NBTN) = WS-I - 1
                COMPUTE B-B-LEN(WS-NBTN) = WS-TLEN - WS-I - 1
                MOVE WS-TOK(1:WS-I - 1) TO B-A-STR(WS-NBTN)
                MOVE WS-TOK(WS-I + 2:WS-TLEN - WS-I - 1)
                    TO B-B-STR(WS-NBTN)
            ELSE
                MOVE 1 TO B-TYPE(WS-NBTN)
                MOVE WS-TLEN TO B-A-LEN(WS-NBTN)
                MOVE WS-TOK(1:WS-TLEN) TO B-A-STR(WS-NBTN)
                COMPUTE B-A-NUM(WS-NBTN) =
                    FUNCTION NUMVAL(WS-TOK(1:WS-TLEN))
            END-IF
    END-EVALUATE.

APPLY-BTN.
    MOVE "N" TO WS-OVF
    MOVE 0 TO WS-NEW
    EVALUATE B-TYPE(WS-BI)
        WHEN 1
            IF WS-CUR = 0
                MOVE B-A-NUM(WS-BI) TO WS-NEW
            ELSE
                COMPUTE WS-NEW = WS-CUR * 10 ** B-A-LEN(WS-BI)
                                 + B-A-NUM(WS-BI)
                    ON SIZE ERROR MOVE "Y" TO WS-OVF
                END-COMPUTE
            END-IF
        WHEN 2
            COMPUTE WS-NEW = WS-CUR * B-A-NUM(WS-BI)
                ON SIZE ERROR MOVE "Y" TO WS-OVF
            END-COMPUTE
        WHEN 3
            IF B-A-NUM(WS-BI) = 0
                MOVE "Y" TO WS-OVF
            ELSE
                DIVIDE WS-CUR BY B-A-NUM(WS-BI) GIVING WS-NEW
            END-IF
        WHEN 4
            PERFORM DO-REPLACE
        WHEN 5
            PERFORM DO-OCTAL
        WHEN 6
            DIVIDE WS-CUR BY 10 GIVING WS-NEW
    END-EVALUATE.

DO-REPLACE.
    MOVE WS-CUR TO WS-EDIT
    MOVE FUNCTION TRIM(WS-EDIT) TO WS-STR
    COMPUTE WS-SLEN = FUNCTION LENGTH(FUNCTION TRIM(WS-EDIT))
    MOVE B-A-LEN(WS-BI) TO WS-ALEN
    MOVE B-B-LEN(WS-BI) TO WS-BLEN
    MOVE SPACES TO WS-OUT
    MOVE 0 TO WS-OLEN
    MOVE 1 TO WS-K
    PERFORM UNTIL WS-K > WS-SLEN OR WS-OVF = "Y"
        IF WS-K + WS-ALEN - 1 <= WS-SLEN
           AND WS-STR(WS-K:WS-ALEN) = B-A-STR(WS-BI)(1:WS-ALEN)
            IF WS-OLEN + WS-BLEN > 18
                MOVE "Y" TO WS-OVF
            ELSE
                MOVE B-B-STR(WS-BI)(1:WS-BLEN)
                    TO WS-OUT(WS-OLEN + 1:WS-BLEN)
                ADD WS-BLEN TO WS-OLEN
                ADD WS-ALEN TO WS-K
            END-IF
        ELSE
            IF WS-OLEN + 1 > 18
                MOVE "Y" TO WS-OVF
            ELSE
                MOVE WS-STR(WS-K:1) TO WS-OUT(WS-OLEN + 1:1)
                ADD 1 TO WS-OLEN
                ADD 1 TO WS-K
            END-IF
        END-IF
    END-PERFORM
    IF WS-OVF = "N"
        IF WS-OLEN = 0
            MOVE 0 TO WS-NEW
        ELSE
            COMPUTE WS-NEW = FUNCTION NUMVAL(WS-OUT(1:WS-OLEN))
        END-IF
    END-IF.

DO-OCTAL.
    MOVE WS-CUR TO WS-Q
    MOVE 0 TO WS-NEW
    MOVE 1 TO WS-PLACE
    PERFORM UNTIL WS-Q = 0 OR WS-OVF = "Y"
        COMPUTE WS-R = FUNCTION MOD(WS-Q, 8)
        COMPUTE WS-NEW = WS-NEW + WS-R * WS-PLACE
            ON SIZE ERROR MOVE "Y" TO WS-OVF
        END-COMPUTE
        DIVIDE WS-Q BY 8 GIVING WS-Q
        IF WS-Q > 0
            COMPUTE WS-PLACE = WS-PLACE * 10
                ON SIZE ERROR MOVE "Y" TO WS-OVF
            END-COMPUTE
        END-IF
    END-PERFORM.

ADD-IF-NEW.
    MOVE "N" TO WS-FOUND
    PERFORM VARYING WS-Y FROM 1 BY 1
            UNTIL WS-Y > WS-NS OR WS-FOUND = "Y"
        IF S-VAL(WS-Y) = WS-NEW
            MOVE "Y" TO WS-FOUND
        END-IF
    END-PERFORM
    IF WS-FOUND = "N"
        ADD 1 TO WS-NS
        MOVE WS-NEW TO S-VAL(WS-NS)
    END-IF.