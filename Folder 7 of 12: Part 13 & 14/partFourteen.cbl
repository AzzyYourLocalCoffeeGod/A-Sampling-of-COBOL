>>SOURCE FORMAT FREE
IDENTIFICATION DIVISION.
PROGRAM-ID. PART-FOURTEEN-CBL.

ENVIRONMENT DIVISION.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT LOC-FILE ASSIGN TO "input7.txt"
        ORGANIZATION IS LINE SEQUENTIAL.

DATA DIVISION.
FILE SECTION.
FD LOC-FILE.
01 LOC-LINE           PIC X(200).

WORKING-STORAGE SECTION.
01 WS-EOF             PIC X VALUE "N".
01 WS-NAMES.
   05 NAME-ENTRY OCCURS 10000 TIMES.
      10 N-STR        PIC X(8).
      10 N-KNOWN      PIC X VALUE "N".
      10 N-PX         PIC S9(9).
      10 N-PY         PIC S9(9).
01 WS-NNAMES          PIC 9(5) VALUE 0.
01 WS-RULES.
   05 RULE-ENTRY OCCURS 10000 TIMES.
      10 R-TYPE       PIC 9.
      10 R-S          PIC 9(5).
      10 R-X          PIC 9(5).
      10 R-Y          PIC 9(5).
      10 R-DX         PIC S9(9).
      10 R-DY         PIC S9(9).
01 WS-NRULES          PIC 9(5) VALUE 0.

01 WS-T1              PIC X(40).
01 WS-T2              PIC X(40).
01 WS-T3              PIC X(40).
01 WS-T4              PIC X(40).
01 WS-T5              PIC X(40).
01 WS-T6              PIC X(40).
01 WS-NUMA            PIC X(20).
01 WS-NUMB            PIC X(20).
01 WS-NAME            PIC X(8).
01 WS-NIDX            PIC 9(5).
01 WS-I               PIC 9(5).
01 WS-J               PIC 9(5).

01 WS-CHANGED         PIC X.
01 WS-CONFLICTS       PIC 9(5) VALUE 0.
01 WS-ODD             PIC 9(5) VALUE 0.
01 WS-NEWX            PIC S9(9).
01 WS-NEWY            PIC S9(9).
01 WS-SUM             PIC S9(9).
01 WS-TARGET-ID       PIC 9(4).
01 WS-SHOVEL          PIC 9(4).
01 WS-SOLVED          PIC 9(5) VALUE 0.
01 WS-SHOW-X          PIC -(8)9.
01 WS-SHOW-Y          PIC -(8)9.
01 WS-MATRIX.
   05 M-ROW OCCURS 10000 TIMES.
      10 M-C PIC S9(12)V9(6) OCCURS 10001 TIMES.
01 WS-PIVOTS.
   05 PIVOT-COL PIC 9(5) OCCURS 10000 TIMES.
01 WS-PIVOT          PIC 9(5) VALUE 0.
01 WS-PIVOT-ROW      PIC 9(5).
01 WS-PIVOT-CAND     PIC 9(5).
01 WS-COL            PIC 9(5).
01 WS-ROW            PIC 9(5).
01 WS-SOLUTION       PIC S9(12)V9(6) OCCURS 10000 TIMES.
01 WS-PIVOT-VALUE    PIC S9(12)V9(6).
01 WS-FACTOR         PIC S9(12)V9(6).
01 WS-ZERO-TOL       PIC S9(12)V9(6) VALUE 0.000001.
01 WS-SOLVE-X        PIC X VALUE "Y".
01 WS-RANK           PIC 9(5) VALUE 0.

PROCEDURE DIVISION.
MAIN-PARA.
    OPEN INPUT LOC-FILE
    PERFORM UNTIL WS-EOF = "Y"
        READ LOC-FILE
            AT END MOVE "Y" TO WS-EOF
            NOT AT END PERFORM PARSE-LINE
        END-READ
    END-PERFORM
    CLOSE LOC-FILE
    DISPLAY WS-NRULES " instructions, " WS-NNAMES " names"

    MOVE "Y" TO WS-SOLVE-X
    PERFORM SOLVE-SYSTEM
    MOVE "N" TO WS-SOLVE-X
    PERFORM SOLVE-SYSTEM

    PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-NNAMES
        IF N-KNOWN(WS-I) = "Y"
            ADD 1 TO WS-SOLVED
        END-IF
    END-PERFORM
    MOVE "X" TO WS-NAME
    PERFORM FIND-NAME
    MOVE WS-NIDX TO WS-SHOVEL
    DISPLAY WS-SOLVED " locations solved, " WS-CONFLICTS " conflicts, "
            WS-ODD " odd halvings"
    IF N-KNOWN(WS-SHOVEL) = "Y"
        MOVE N-PX(WS-SHOVEL) TO WS-SHOW-X
        MOVE N-PY(WS-SHOVEL) TO WS-SHOW-Y
        DISPLAY "X: " FUNCTION TRIM(WS-SHOW-X) ","
                FUNCTION TRIM(WS-SHOW-Y)
    ELSE
        DISPLAY "X could not be resolved"
    END-IF
    STOP RUN.

PARSE-LINE.
    MOVE SPACES TO WS-T1 WS-T2 WS-T3 WS-T4 WS-T5 WS-T6
    UNSTRING LOC-LINE DELIMITED BY ALL SPACE
        INTO WS-T1 WS-T2 WS-T3 WS-T4 WS-T5 WS-T6
    IF WS-T1 = SPACES
        EXIT PARAGRAPH
    END-IF
    ADD 1 TO WS-NRULES
    MOVE WS-T1 TO WS-NAME
    PERFORM FIND-NAME
    MOVE WS-NIDX TO R-S(WS-NRULES)
    EVALUATE TRUE
        WHEN WS-T3 = "at"
            MOVE 1 TO R-TYPE(WS-NRULES)
            UNSTRING WS-T4 DELIMITED BY "," INTO WS-NUMA WS-NUMB
            COMPUTE R-DX(WS-NRULES) = FUNCTION NUMVAL(WS-NUMA)
            COMPUTE R-DY(WS-NRULES) = FUNCTION NUMVAL(WS-NUMB)
        WHEN WS-T3 = "between"
            MOVE 3 TO R-TYPE(WS-NRULES)
            MOVE WS-T4 TO WS-NAME
            PERFORM FIND-NAME
            MOVE WS-NIDX TO R-X(WS-NRULES)
            MOVE WS-T6 TO WS-NAME
            PERFORM FIND-NAME
            MOVE WS-NIDX TO R-Y(WS-NRULES)
        WHEN OTHER
            MOVE 2 TO R-TYPE(WS-NRULES)
            UNSTRING WS-T3 DELIMITED BY "," INTO WS-NUMA WS-NUMB
            COMPUTE R-DX(WS-NRULES) = FUNCTION NUMVAL(WS-NUMA)
            COMPUTE R-DY(WS-NRULES) = FUNCTION NUMVAL(WS-NUMB)
            MOVE WS-T5 TO WS-NAME
            PERFORM FIND-NAME
            MOVE WS-NIDX TO R-X(WS-NRULES)
    END-EVALUATE.

SOLVE-SYSTEM.
    PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-NRULES
        PERFORM VARYING WS-J FROM 1 BY 1 UNTIL WS-J > WS-NNAMES + 1
            MOVE 0 TO M-C(WS-I, WS-J)
        END-PERFORM
        MOVE 0 TO PIVOT-COL(WS-I)
    END-PERFORM

    PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-NRULES
        MOVE 0 TO WS-COL
        EVALUATE R-TYPE(WS-I)
            WHEN 1
                MOVE R-S(WS-I) TO WS-COL
                ADD 1 TO M-C(WS-I, WS-COL)
                IF WS-SOLVE-X = "Y"
                    MOVE R-DX(WS-I) TO M-C(WS-I, WS-NNAMES + 1)
                ELSE
                    MOVE R-DY(WS-I) TO M-C(WS-I, WS-NNAMES + 1)
                END-IF
            WHEN 2
                MOVE R-S(WS-I) TO WS-COL
                ADD 1 TO M-C(WS-I, WS-COL)
                MOVE R-X(WS-I) TO WS-COL
                SUBTRACT 1 FROM M-C(WS-I, WS-COL)
                IF WS-SOLVE-X = "Y"
                    MOVE R-DX(WS-I) TO M-C(WS-I, WS-NNAMES + 1)
                ELSE
                    MOVE R-DY(WS-I) TO M-C(WS-I, WS-NNAMES + 1)
                END-IF
            WHEN 3
                MOVE R-S(WS-I) TO WS-COL
                ADD 2 TO M-C(WS-I, WS-COL)
                MOVE R-X(WS-I) TO WS-COL
                SUBTRACT 1 FROM M-C(WS-I, WS-COL)
                MOVE R-Y(WS-I) TO WS-COL
                SUBTRACT 1 FROM M-C(WS-I, WS-COL)
        END-EVALUATE
    END-PERFORM

    MOVE 0 TO WS-PIVOT
    MOVE 1 TO WS-PIVOT-ROW
    PERFORM VARYING WS-COL FROM 1 BY 1
            UNTIL WS-COL > WS-NNAMES OR WS-PIVOT-ROW > WS-NRULES
        MOVE 0 TO WS-PIVOT-CAND
        PERFORM VARYING WS-I FROM WS-PIVOT-ROW BY 1
                UNTIL WS-I > WS-NRULES OR WS-PIVOT-CAND > 0
            IF M-C(WS-I, WS-COL) NOT = 0
                MOVE WS-I TO WS-PIVOT-CAND
            END-IF
        END-PERFORM
        IF WS-PIVOT-CAND > 0
            IF WS-PIVOT-CAND NOT = WS-PIVOT-ROW
                PERFORM VARYING WS-J FROM 1 BY 1
                        UNTIL WS-J > WS-NNAMES + 1
                    MOVE M-C(WS-PIVOT-ROW, WS-J) TO WS-PIVOT-VALUE
                    MOVE M-C(WS-PIVOT-CAND, WS-J) TO M-C(WS-PIVOT-ROW, WS-J)
                    MOVE WS-PIVOT-VALUE TO M-C(WS-PIVOT-CAND, WS-J)
                END-PERFORM
            END-IF
            MOVE M-C(WS-PIVOT-ROW, WS-COL) TO WS-PIVOT-VALUE
            PERFORM VARYING WS-J FROM 1 BY 1
                    UNTIL WS-J > WS-NNAMES + 1
                DIVIDE WS-PIVOT-VALUE INTO M-C(WS-PIVOT-ROW, WS-J)
            END-PERFORM
            PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-NRULES
                IF WS-I NOT = WS-PIVOT-ROW
                    MOVE M-C(WS-I, WS-COL) TO WS-FACTOR
                    IF WS-FACTOR NOT = 0
                        PERFORM VARYING WS-J FROM 1 BY 1
                                UNTIL WS-J > WS-NNAMES + 1
                            COMPUTE M-C(WS-I, WS-J) =
                                M-C(WS-I, WS-J) -
                                WS-FACTOR * M-C(WS-PIVOT-ROW, WS-J)
                        END-PERFORM
                    END-IF
                END-IF
            END-PERFORM
            ADD 1 TO WS-PIVOT
            MOVE WS-COL TO PIVOT-COL(WS-PIVOT)
            ADD 1 TO WS-PIVOT-ROW
        END-IF
    END-PERFORM
    MOVE WS-PIVOT TO WS-RANK

    PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-NNAMES
        MOVE 0 TO WS-SOLUTION(WS-I)
    END-PERFORM
    PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-RANK
        MOVE PIVOT-COL(WS-I) TO WS-COL
        MOVE M-C(WS-I, WS-NNAMES + 1) TO WS-SOLUTION(WS-COL)
    END-PERFORM

    PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-NNAMES
        IF WS-SOLVE-X = "Y"
            MOVE WS-SOLUTION(WS-I) TO N-PX(WS-I)
        ELSE
            MOVE WS-SOLUTION(WS-I) TO N-PY(WS-I)
        END-IF
        MOVE "Y" TO N-KNOWN(WS-I)
    END-PERFORM.

FIND-NAME.
    MOVE 0 TO WS-NIDX
    PERFORM VARYING WS-J FROM 1 BY 1
            UNTIL WS-J > WS-NNAMES OR WS-NIDX > 0
        IF N-STR(WS-J) = WS-NAME
            MOVE WS-J TO WS-NIDX
        END-IF
    END-PERFORM
    IF WS-NIDX = 0
        ADD 1 TO WS-NNAMES
        MOVE WS-NAME TO N-STR(WS-NNAMES)
        MOVE "N" TO N-KNOWN(WS-NNAMES)
        MOVE WS-NNAMES TO WS-NIDX
    END-IF.

APPLY-RULE.
    EVALUATE R-TYPE(WS-I)
        WHEN 1
            MOVE R-DX(WS-I) TO WS-NEWX
            MOVE R-DY(WS-I) TO WS-NEWY
            MOVE R-S(WS-I) TO WS-TARGET-ID
            PERFORM STORE-VALUE
        WHEN 2
            IF N-KNOWN(R-X(WS-I)) = "Y"
                COMPUTE WS-NEWX = N-PX(R-X(WS-I)) + R-DX(WS-I)
                COMPUTE WS-NEWY = N-PY(R-X(WS-I)) + R-DY(WS-I)
                MOVE R-S(WS-I) TO WS-TARGET-ID
                PERFORM STORE-VALUE
            ELSE
                IF N-KNOWN(R-S(WS-I)) = "Y"
                    COMPUTE WS-NEWX = N-PX(R-S(WS-I)) - R-DX(WS-I)
                    COMPUTE WS-NEWY = N-PY(R-S(WS-I)) - R-DY(WS-I)
                    MOVE R-X(WS-I) TO WS-TARGET-ID
                    PERFORM STORE-VALUE
                END-IF
            END-IF
        WHEN 3
            IF N-KNOWN(R-X(WS-I)) = "Y" AND N-KNOWN(R-Y(WS-I)) = "Y"
                COMPUTE WS-SUM = N-PX(R-X(WS-I)) + N-PX(R-Y(WS-I))
                IF FUNCTION MOD(WS-SUM, 2) NOT = 0
                    ADD 1 TO WS-ODD
                END-IF
                DIVIDE WS-SUM BY 2 GIVING WS-NEWX
                COMPUTE WS-SUM = N-PY(R-X(WS-I)) + N-PY(R-Y(WS-I))
                IF FUNCTION MOD(WS-SUM, 2) NOT = 0
                    ADD 1 TO WS-ODD
                END-IF
                DIVIDE WS-SUM BY 2 GIVING WS-NEWY
                MOVE R-S(WS-I) TO WS-TARGET-ID
                PERFORM STORE-VALUE
            ELSE
                IF N-KNOWN(R-S(WS-I)) = "Y"
                    IF N-KNOWN(R-X(WS-I)) = "Y"
                        COMPUTE WS-NEWX = N-PX(R-S(WS-I)) * 2 - N-PX(R-X(WS-I))
                        COMPUTE WS-NEWY = N-PY(R-S(WS-I)) * 2 - N-PY(R-X(WS-I))
                        MOVE R-Y(WS-I) TO WS-TARGET-ID
                        PERFORM STORE-VALUE
                    ELSE
                        IF N-KNOWN(R-Y(WS-I)) = "Y"
                            COMPUTE WS-NEWX = N-PX(R-S(WS-I)) * 2 - N-PX(R-Y(WS-I))
                            COMPUTE WS-NEWY = N-PY(R-S(WS-I)) * 2 - N-PY(R-Y(WS-I))
                            MOVE R-X(WS-I) TO WS-TARGET-ID
                            PERFORM STORE-VALUE
                        END-IF
                    END-IF
                END-IF
            END-IF
    END-EVALUATE.

STORE-VALUE.
    IF N-KNOWN(WS-TARGET-ID) = "N"
        MOVE "Y" TO N-KNOWN(WS-TARGET-ID)
        MOVE WS-NEWX TO N-PX(WS-TARGET-ID)
        MOVE WS-NEWY TO N-PY(WS-TARGET-ID)
        MOVE "Y" TO WS-CHANGED
    ELSE
        IF N-PX(WS-TARGET-ID) NOT = WS-NEWX
           OR N-PY(WS-TARGET-ID) NOT = WS-NEWY
            ADD 1 TO WS-CONFLICTS
        END-IF
    END-IF.
