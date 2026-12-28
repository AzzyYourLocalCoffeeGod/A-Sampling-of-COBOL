>>SOURCE FORMAT FREE
IDENTIFICATION DIVISION.
PROGRAM-ID. PART-TWENTY-FOUR-CBL.

ENVIRONMENT DIVISION.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT ROOM-FILE ASSIGN TO "input12.txt"
        ORGANIZATION IS LINE SEQUENTIAL.

DATA DIVISION.
FILE SECTION.
FD ROOM-FILE.
01 ROOM-LINE          PIC X(200).

WORKING-STORAGE SECTION.
01 WS-INF             PIC S9(18) COMP-5 VALUE 900000000000000000.
01 WS-EOF             PIC X VALUE "N".
01 WS-NT              PIC 99 VALUE 0.
01 WS-N               PIC 99 VALUE 0.
01 WS-STATE           PIC 9 VALUE 0.
01 WS-CNT             PIC 99 VALUE 0.
01 WS-HP              PIC 9.
01 WS-TY              PIC 99.
01 WS-ROOT            PIC 99 VALUE 0.
01 WS-R               PIC 99.
01 WS-C               PIC 99.

*> ---- room data -------------------------------------------------------
01 T-NAMES.
   05 T-NAME          PIC X OCCURS 64 TIMES.
01 RC-TBL.
   05 RC-T OCCURS 64 TIMES.
      10 RC-R OCCURS 25 TIMES.
         15 RC-C      PIC X OCCURS 25 TIMES.
01 RI-TBL.
   05 RI-T OCCURS 64 TIMES.
      10 RI-R OCCURS 25 TIMES.
         15 RI-C      PIC 99 OCCURS 25 TIMES.
01 MU-TBL.
   05 MU-T OCCURS 64 TIMES.
      10 MU-R OCCURS 25 TIMES.
         15 MU-C      PIC X OCCURS 25 TIMES.

*> ---- interfaces: CUR = previous level, NEW = level being built --------
01 CUR-TBL.
   05 CT-T OCCURS 64 TIMES.
      10 CT-NP        PIC 99 COMP-5.
      10 CT-L         PIC 9(12) COMP-5.
      10 CT-SIDE      PIC 9 OCCURS 8 TIMES.
      10 CT-IDX       PIC 9(12) COMP-5 OCCURS 8 TIMES.
      10 CT-DR OCCURS 8 TIMES.
         15 CT-D      PIC S9(18) COMP-5 OCCURS 8 TIMES.
01 NEW-TBL.
   05 NW-T OCCURS 64 TIMES.
      10 NW-NP        PIC 99 COMP-5.
      10 NW-L         PIC 9(12) COMP-5.
      10 NW-SIDE      PIC 9 OCCURS 8 TIMES.
      10 NW-IDX       PIC 9(12) COMP-5 OCCURS 8 TIMES.
      10 NW-DR OCCURS 8 TIMES.
         15 NW-D      PIC S9(18) COMP-5 OCCURS 8 TIMES.

*> ---- single-room BFS ---------------------------------------------------
01 WS-DOORS.
   05 DR-R            PIC 99 OCCURS 4 TIMES.
   05 DR-C            PIC 99 OCCURS 4 TIMES.
01 BD-TBL.
   05 BD-R OCCURS 25 TIMES.
      10 BD-C         PIC S9(9) COMP-5 OCCURS 25 TIMES.
01 BQ-TBL.
   05 BQ-R            PIC 99 OCCURS 700 TIMES.
   05 BQ-C            PIC 99 OCCURS 700 TIMES.
01 DOORD-TBL.
   05 DOORD-R OCCURS 4 TIMES.
      10 DOORD        PIC S9(18) COMP-5 OCCURS 4 TIMES.
01 MAP-TBL.
   05 MAP-P           PIC 99 OCCURS 4 TIMES.
01 WS-A               PIC 9(5) COMP-5.
01 WS-B               PIC 9(5) COMP-5.
01 WS-DIR             PIC 9.
01 WS-QH              PIC 9(5) COMP-5.
01 WS-QT              PIC 9(5) COMP-5.
01 WS-QC              PIC 9(5) COMP-5.
01 WS-CR              PIC S9(5) COMP-5.
01 WS-CC              PIC S9(5) COMP-5.
01 WS-NR              PIC S9(5) COMP-5.
01 WS-NC              PIC S9(5) COMP-5.
01 WS-ALIVE           PIC X.

*> ---- stitched graph for one expansion -------------------------------
01 WS-L               PIC 9(12) COMP-5.
01 WS-NNODES          PIC 9(5) COMP-5.
01 ND-TBL.
   05 ND-TY           PIC 99 COMP-5 OCCURS 5000 TIMES.
   05 ND-I            PIC 99 COMP-5 OCCURS 5000 TIMES.
   05 ND-J            PIC 99 COMP-5 OCCURS 5000 TIMES.
   05 ND-K            PIC 9 COMP-5 OCCURS 5000 TIMES.
   05 ND-PART         PIC 9(5) COMP-5 OCCURS 5000 TIMES.
   05 ND-DV           PIC S9(18) COMP-5 OCCURS 5000 TIMES.
   05 ND-INQ          PIC X OCCURS 5000 TIMES.
01 Q-TBL.
   05 Q-ID            PIC 9(5) COMP-5 OCCURS 6000 TIMES.
01 OS-TBL.
   05 OS-NODE         PIC 9(5) COMP-5 OCCURS 600 TIMES.
   05 OS-SIDE         PIC 9 OCCURS 600 TIMES.
   05 OS-IDX          PIC 9(12) COMP-5 OCCURS 600 TIMES.
   05 OS-ALIVE        PIC X OCCURS 600 TIMES.
   05 OS-NEWP         PIC 99 COMP-5 OCCURS 600 TIMES.
01 OD-TBL.
   05 OD-R OCCURS 600 TIMES.
      10 OD-C         PIC S9(18) COMP-5 OCCURS 600 TIMES.
01 WS-NS              PIC 9(5) COMP-5.
01 WS-I               PIC 99 COMP-5.
01 WS-J               PIC 99 COMP-5.
01 WS-K               PIC 99 COMP-5.
01 WS-S               PIC 99 COMP-5.
01 WS-S2              PIC 99 COMP-5.
01 WS-K2              PIC 99 COMP-5.
01 WS-ID              PIC 9(5) COMP-5.
01 WS-PID             PIC 9(5) COMP-5.
01 WS-SD              PIC 9.
01 WS-WANT            PIC 9.
01 WS-X               PIC 9(12) COMP-5.
01 WS-TI              PIC 99 COMP-5.
01 WS-TJ              PIC 99 COMP-5.
01 WS-HAVE            PIC X.
01 WS-SRC             PIC 9(5) COMP-5.
01 WS-U               PIC 9(5) COMP-5.
01 WS-V               PIC 9(5) COMP-5.
01 WS-DU              PIC S9(18) COMP-5.
01 WS-ND2             PIC S9(18) COMP-5.
01 WS-KU              PIC 99 COMP-5.
01 WS-B2              PIC 99 COMP-5.
01 WS-BASE            PIC 9(5) COMP-5.
01 WS-LVL             PIC 99.
01 WS-BEST            PIC S9(18) COMP-5.
01 WS-EDIT            PIC Z(17)9.
01 WS-MAXP            PIC 99.
01 WS-LEFT-EDIT       PIC Z(11)9.

PROCEDURE DIVISION.
MAIN-PARA.
    PERFORM READ-ROOMS
    PERFORM RESOLVE-NAMES
    PERFORM VARYING WS-TY FROM 1 BY 1 UNTIL WS-TY > WS-NT
        IF T-NAME(WS-TY) = "T"
            MOVE WS-TY TO WS-ROOT
        END-IF
    END-PERFORM
    IF WS-ROOT = 0
        DISPLAY "ERROR: no room named T"
        STOP RUN
    END-IF
    DISPLAY WS-NT " room types, rooms are " WS-N " x " WS-N
    PERFORM LEVEL-ZERO
    PERFORM VARYING WS-LVL FROM 1 BY 1 UNTIL WS-LVL > 9
        PERFORM EXPAND-ALL
        PERFORM SHOW-ANSWER
    END-PERFORM
    STOP RUN.

*> ====================== reading the schematic ==========================
READ-ROOMS.
    OPEN INPUT ROOM-FILE
    PERFORM UNTIL WS-EOF = "Y"
        READ ROOM-FILE
            AT END MOVE "Y" TO WS-EOF
            NOT AT END PERFORM HANDLE-LINE
        END-READ
    END-PERFORM
    CLOSE ROOM-FILE.

HANDLE-LINE.
    IF ROOM-LINE = SPACES
        EXIT PARAGRAPH
    END-IF
    MOVE 0 TO WS-HP
    IF ROOM-LINE(1:6) = 'Room "'
        MOVE 1 TO WS-HP
    ELSE
        IF ROOM-LINE(4:6) = 'Room "'
            MOVE 4 TO WS-HP
        END-IF
    END-IF
    IF WS-HP > 0
        ADD 1 TO WS-NT
        MOVE ROOM-LINE(WS-HP + 6:1) TO T-NAME(WS-NT)
        MOVE 1 TO WS-STATE
        MOVE 0 TO WS-CNT
    ELSE
        IF WS-STATE = 1
            IF WS-CNT = 0
                PERFORM FIND-N
            END-IF
            IF WS-CNT < WS-N
                COMPUTE WS-R = WS-CNT + 1
                PERFORM VARYING WS-C FROM 1 BY 1 UNTIL WS-C > WS-N
                    MOVE ROOM-LINE(WS-C:1) TO RC-C(WS-NT, WS-R, WS-C)
                END-PERFORM
            ELSE
                COMPUTE WS-R = WS-CNT - WS-N + 1
                PERFORM VARYING WS-C FROM 1 BY 1 UNTIL WS-C > WS-N
                    MOVE ROOM-LINE(WS-C:1) TO MU-C(WS-NT, WS-R, WS-C)
                END-PERFORM
            END-IF
            ADD 1 TO WS-CNT
            IF WS-CNT = 2 * WS-N
                MOVE 0 TO WS-STATE
            END-IF
        END-IF
    END-IF.

FIND-N.
    MOVE 0 TO WS-N
    PERFORM VARYING WS-C FROM 1 BY 1
            UNTIL WS-C > 100 OR ROOM-LINE(WS-C:1) = SPACE
                  OR ROOM-LINE(WS-C:1) = X"0D"
        ADD 1 TO WS-N
    END-PERFORM.

RESOLVE-NAMES.
    PERFORM VARYING WS-TY FROM 1 BY 1 UNTIL WS-TY > WS-NT
        PERFORM VARYING WS-R FROM 1 BY 1 UNTIL WS-R > WS-N
            PERFORM VARYING WS-C FROM 1 BY 1 UNTIL WS-C > WS-N
                PERFORM VARYING WS-S FROM 1 BY 1 UNTIL WS-S > WS-NT
                    IF T-NAME(WS-S) = RC-C(WS-TY, WS-R, WS-C)
                        MOVE WS-S TO RI-C(WS-TY, WS-R, WS-C)
                    END-IF
                END-PERFORM
            END-PERFORM
        END-PERFORM
    END-PERFORM.

*> ====================== level 0: one mundane room =======================
LEVEL-ZERO.
    PERFORM VARYING WS-TY FROM 1 BY 1 UNTIL WS-TY > WS-NT
        PERFORM SINGLE-ROOM
    END-PERFORM.

SINGLE-ROOM.
    PERFORM VARYING WS-C FROM 1 BY 1 UNTIL WS-C > WS-N
        IF MU-C(WS-TY, 1, WS-C) = "."
            MOVE 1 TO DR-R(1)
            MOVE WS-C TO DR-C(1)
        END-IF
        IF MU-C(WS-TY, WS-N, WS-C) = "."
            MOVE WS-N TO DR-R(2)
            MOVE WS-C TO DR-C(2)
        END-IF
    END-PERFORM
    PERFORM VARYING WS-R FROM 1 BY 1 UNTIL WS-R > WS-N
        IF MU-C(WS-TY, WS-R, 1) = "."
            MOVE WS-R TO DR-R(3)
            MOVE 1 TO DR-C(3)
        END-IF
        IF MU-C(WS-TY, WS-R, WS-N) = "."
            MOVE WS-R TO DR-R(4)
            MOVE WS-N TO DR-C(4)
        END-IF
    END-PERFORM

    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > 4
        PERFORM ROOM-BFS
        PERFORM VARYING WS-B FROM 1 BY 1 UNTIL WS-B > 4
            IF BD-C(DR-R(WS-B), DR-C(WS-B)) >= 0
                MOVE BD-C(DR-R(WS-B), DR-C(WS-B)) TO DOORD(WS-A, WS-B)
            ELSE
                MOVE WS-INF TO DOORD(WS-A, WS-B)
            END-IF
        END-PERFORM
    END-PERFORM

    MOVE 0 TO CT-NP(WS-TY)
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > 4
        MOVE "N" TO WS-ALIVE
        PERFORM VARYING WS-B FROM 1 BY 1 UNTIL WS-B > 4
            IF WS-B NOT = WS-A AND DOORD(WS-A, WS-B) < WS-INF
                MOVE "Y" TO WS-ALIVE
            END-IF
        END-PERFORM
        IF WS-ALIVE = "Y"
            ADD 1 TO CT-NP(WS-TY)
            MOVE WS-A TO CT-SIDE(WS-TY, CT-NP(WS-TY))
            MOVE 0 TO CT-IDX(WS-TY, CT-NP(WS-TY))
            MOVE CT-NP(WS-TY) TO MAP-P(WS-A)
        ELSE
            MOVE 0 TO MAP-P(WS-A)
        END-IF
    END-PERFORM
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > 8
        PERFORM VARYING WS-B FROM 1 BY 1 UNTIL WS-B > 8
            MOVE WS-INF TO CT-D(WS-TY, WS-A, WS-B)
        END-PERFORM
    END-PERFORM
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > CT-NP(WS-TY)
        MOVE 0 TO CT-D(WS-TY, WS-A, WS-A)
    END-PERFORM
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > 4
        PERFORM VARYING WS-B FROM 1 BY 1 UNTIL WS-B > 4
            IF WS-A NOT = WS-B AND MAP-P(WS-A) > 0
               AND MAP-P(WS-B) > 0 AND DOORD(WS-A, WS-B) < WS-INF
                MOVE DOORD(WS-A, WS-B)
                    TO CT-D(WS-TY, MAP-P(WS-A), MAP-P(WS-B))
            END-IF
        END-PERFORM
    END-PERFORM
    MOVE 1 TO CT-L(WS-TY).

ROOM-BFS.
    PERFORM VARYING WS-R FROM 1 BY 1 UNTIL WS-R > WS-N
        PERFORM VARYING WS-C FROM 1 BY 1 UNTIL WS-C > WS-N
            MOVE -1 TO BD-C(WS-R, WS-C)
        END-PERFORM
    END-PERFORM
    MOVE 0 TO BD-C(DR-R(WS-A), DR-C(WS-A))
    MOVE 1 TO WS-QH
    MOVE 1 TO WS-QT
    MOVE DR-R(WS-A) TO BQ-R(1)
    MOVE DR-C(WS-A) TO BQ-C(1)
    PERFORM UNTIL WS-QH > WS-QT
        MOVE BQ-R(WS-QH) TO WS-CR
        MOVE BQ-C(WS-QH) TO WS-CC
        ADD 1 TO WS-QH
        PERFORM VARYING WS-DIR FROM 1 BY 1 UNTIL WS-DIR > 4
            MOVE WS-CR TO WS-NR
            MOVE WS-CC TO WS-NC
            EVALUATE WS-DIR
                WHEN 1 SUBTRACT 1 FROM WS-NR
                WHEN 2 ADD 1 TO WS-NR
                WHEN 3 SUBTRACT 1 FROM WS-NC
                WHEN 4 ADD 1 TO WS-NC
            END-EVALUATE
            IF WS-NR >= 1 AND WS-NR <= WS-N
               AND WS-NC >= 1 AND WS-NC <= WS-N
                IF MU-C(WS-TY, WS-NR, WS-NC) = "."
                   AND BD-C(WS-NR, WS-NC) = -1
                    COMPUTE BD-C(WS-NR, WS-NC) =
                        BD-C(WS-CR, WS-CC) + 1
                    ADD 1 TO WS-QT
                    MOVE WS-NR TO BQ-R(WS-QT)
                    MOVE WS-NC TO BQ-C(WS-QT)
                END-IF
            END-IF
        END-PERFORM
    END-PERFORM.

*> ====================== one recursive expansion =======================
EXPAND-ALL.
    MOVE 0 TO WS-MAXP
    PERFORM VARYING WS-TY FROM 1 BY 1 UNTIL WS-TY > WS-NT
        PERFORM EXPAND-TYPE
        IF NW-NP(WS-TY) > WS-MAXP
            MOVE NW-NP(WS-TY) TO WS-MAXP
        END-IF
    END-PERFORM
    MOVE NEW-TBL TO CUR-TBL.

EXPAND-TYPE.
    MOVE CT-L(1) TO WS-L
    COMPUTE WS-NNODES = WS-N * WS-N * 8
    MOVE 0 TO WS-NS
    PERFORM VARYING WS-I FROM 0 BY 1 UNTIL WS-I >= WS-N
        PERFORM VARYING WS-J FROM 0 BY 1 UNTIL WS-J >= WS-N
            MOVE RI-C(WS-TY, WS-I + 1, WS-J + 1) TO WS-S
            PERFORM VARYING WS-K FROM 1 BY 1 UNTIL WS-K > CT-NP(WS-S)
                COMPUTE WS-ID = (WS-I * WS-N + WS-J) * 8 + WS-K
                MOVE WS-S TO ND-TY(WS-ID)
                MOVE WS-I TO ND-I(WS-ID)
                MOVE WS-J TO ND-J(WS-ID)
                MOVE WS-K TO ND-K(WS-ID)
            END-PERFORM
        END-PERFORM
    END-PERFORM

    PERFORM VARYING WS-I FROM 0 BY 1 UNTIL WS-I >= WS-N
        PERFORM VARYING WS-J FROM 0 BY 1 UNTIL WS-J >= WS-N
            MOVE RI-C(WS-TY, WS-I + 1, WS-J + 1) TO WS-S
            PERFORM VARYING WS-K FROM 1 BY 1 UNTIL WS-K > CT-NP(WS-S)
                COMPUTE WS-ID = (WS-I * WS-N + WS-J) * 8 + WS-K
                PERFORM FIND-PARTNER
                MOVE WS-PID TO ND-PART(WS-ID)
                PERFORM CHECK-OUTER
            END-PERFORM
        END-PERFORM
    END-PERFORM

    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > WS-NS
        MOVE OS-NODE(WS-A) TO WS-SRC
        PERFORM SPFA
        PERFORM VARYING WS-B FROM 1 BY 1 UNTIL WS-B > WS-NS
            MOVE ND-DV(OS-NODE(WS-B)) TO OD-C(WS-A, WS-B)
        END-PERFORM
    END-PERFORM

    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > WS-NS
        MOVE "N" TO OS-ALIVE(WS-A)
    END-PERFORM
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > WS-NS
        PERFORM VARYING WS-B FROM 1 BY 1 UNTIL WS-B > WS-NS
            IF WS-A NOT = WS-B AND OD-C(WS-A, WS-B) < WS-INF
                MOVE "Y" TO OS-ALIVE(WS-A)
                MOVE "Y" TO OS-ALIVE(WS-B)
            END-IF
        END-PERFORM
    END-PERFORM

    MOVE 0 TO NW-NP(WS-TY)
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > WS-NS
        IF OS-ALIVE(WS-A) = "Y"
            ADD 1 TO NW-NP(WS-TY)
            IF NW-NP(WS-TY) > 8
                DISPLAY "ERROR: more than 8 useful doors on one block"
                STOP RUN
            END-IF
            MOVE NW-NP(WS-TY) TO OS-NEWP(WS-A)
            MOVE OS-SIDE(WS-A) TO NW-SIDE(WS-TY, NW-NP(WS-TY))
            MOVE OS-IDX(WS-A) TO NW-IDX(WS-TY, NW-NP(WS-TY))
        END-IF
    END-PERFORM
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > 8
        PERFORM VARYING WS-B FROM 1 BY 1 UNTIL WS-B > 8
            MOVE WS-INF TO NW-D(WS-TY, WS-A, WS-B)
        END-PERFORM
    END-PERFORM
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > NW-NP(WS-TY)
        MOVE 0 TO NW-D(WS-TY, WS-A, WS-A)
    END-PERFORM
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > WS-NS
        PERFORM VARYING WS-B FROM 1 BY 1 UNTIL WS-B > WS-NS
            IF WS-A NOT = WS-B AND OD-C(WS-A, WS-B) < WS-INF
                MOVE OD-C(WS-A, WS-B)
                    TO NW-D(WS-TY, OS-NEWP(WS-A), OS-NEWP(WS-B))
            END-IF
        END-PERFORM
    END-PERFORM
    COMPUTE NW-L(WS-TY) = WS-L * WS-N.

FIND-PARTNER.
    MOVE 0 TO WS-PID
    MOVE "N" TO WS-HAVE
    MOVE CT-SIDE(WS-S, WS-K) TO WS-SD
    MOVE CT-IDX(WS-S, WS-K) TO WS-X
    EVALUATE WS-SD
        WHEN 4
            IF WS-J + 1 < WS-N
                MOVE WS-I TO WS-TI
                COMPUTE WS-TJ = WS-J + 1
                MOVE 3 TO WS-WANT
                MOVE "Y" TO WS-HAVE
            END-IF
        WHEN 3
            IF WS-J > 0
                MOVE WS-I TO WS-TI
                COMPUTE WS-TJ = WS-J - 1
                MOVE 4 TO WS-WANT
                MOVE "Y" TO WS-HAVE
            END-IF
        WHEN 2
            IF WS-I + 1 < WS-N
                COMPUTE WS-TI = WS-I + 1
                MOVE WS-J TO WS-TJ
                MOVE 1 TO WS-WANT
                MOVE "Y" TO WS-HAVE
            END-IF
        WHEN 1
            IF WS-I > 0
                COMPUTE WS-TI = WS-I - 1
                MOVE WS-J TO WS-TJ
                MOVE 2 TO WS-WANT
                MOVE "Y" TO WS-HAVE
            END-IF
    END-EVALUATE
    IF WS-HAVE = "Y"
        MOVE RI-C(WS-TY, WS-TI + 1, WS-TJ + 1) TO WS-S2
        PERFORM VARYING WS-K2 FROM 1 BY 1 UNTIL WS-K2 > CT-NP(WS-S2)
            IF CT-SIDE(WS-S2, WS-K2) = WS-WANT
               AND CT-IDX(WS-S2, WS-K2) = WS-X
                COMPUTE WS-PID = (WS-TI * WS-N + WS-TJ) * 8 + WS-K2
            END-IF
        END-PERFORM
    END-IF.

CHECK-OUTER.
    IF (WS-SD = 1 AND WS-I = 0)
       OR (WS-SD = 2 AND WS-I + 1 = WS-N)
       OR (WS-SD = 3 AND WS-J = 0)
       OR (WS-SD = 4 AND WS-J + 1 = WS-N)
        ADD 1 TO WS-NS
        IF WS-NS > 600
            DISPLAY "ERROR: too many outer doors"
            STOP RUN
        END-IF
        MOVE WS-ID TO OS-NODE(WS-NS)
        MOVE WS-SD TO OS-SIDE(WS-NS)
        IF WS-SD < 3
            COMPUTE OS-IDX(WS-NS) = WS-J * WS-L + WS-X
        ELSE
            COMPUTE OS-IDX(WS-NS) = WS-I * WS-L + WS-X
        END-IF
    END-IF.

SPFA.
    PERFORM VARYING WS-ID FROM 1 BY 1 UNTIL WS-ID > WS-NNODES
        MOVE WS-INF TO ND-DV(WS-ID)
        MOVE "N" TO ND-INQ(WS-ID)
    END-PERFORM
    MOVE 0 TO ND-DV(WS-SRC)
    MOVE "Y" TO ND-INQ(WS-SRC)
    MOVE 1 TO WS-QH
    MOVE 1 TO WS-QT
    MOVE 1 TO WS-QC
    MOVE WS-SRC TO Q-ID(1)
    PERFORM UNTIL WS-QC = 0
        MOVE Q-ID(WS-QH) TO WS-U
        ADD 1 TO WS-QH
        IF WS-QH > 6000
            MOVE 1 TO WS-QH
        END-IF
        SUBTRACT 1 FROM WS-QC
        MOVE "N" TO ND-INQ(WS-U)
        MOVE ND-DV(WS-U) TO WS-DU
        MOVE ND-TY(WS-U) TO WS-S2
        MOVE ND-K(WS-U) TO WS-KU
        COMPUTE WS-BASE = (ND-I(WS-U) * WS-N + ND-J(WS-U)) * 8
        PERFORM VARYING WS-B2 FROM 1 BY 1 UNTIL WS-B2 > CT-NP(WS-S2)
            IF WS-B2 NOT = WS-KU
                IF CT-D(WS-S2, WS-KU, WS-B2) < WS-INF
                    COMPUTE WS-V = WS-BASE + WS-B2
                    COMPUTE WS-ND2 = WS-DU + CT-D(WS-S2, WS-KU, WS-B2)
                    PERFORM RELAX
                END-IF
            END-IF
        END-PERFORM
        IF ND-PART(WS-U) > 0
            MOVE ND-PART(WS-U) TO WS-V
            COMPUTE WS-ND2 = WS-DU + 1
            PERFORM RELAX
        END-IF
    END-PERFORM.

RELAX.
    IF WS-ND2 < ND-DV(WS-V)
        MOVE WS-ND2 TO ND-DV(WS-V)
        IF ND-INQ(WS-V) = "N"
            MOVE "Y" TO ND-INQ(WS-V)
            ADD 1 TO WS-QT
            IF WS-QT > 6000
                MOVE 1 TO WS-QT
            END-IF
            MOVE WS-V TO Q-ID(WS-QT)
            ADD 1 TO WS-QC
        END-IF
    END-IF.

*> ====================== the answer for each level =======================
SHOW-ANSWER.
    MOVE WS-INF TO WS-BEST
    PERFORM VARYING WS-A FROM 1 BY 1 UNTIL WS-A > CT-NP(WS-ROOT)
        PERFORM VARYING WS-B FROM 1 BY 1 UNTIL WS-B > CT-NP(WS-ROOT)
            IF CT-SIDE(WS-ROOT, WS-A) = 3 AND CT-SIDE(WS-ROOT, WS-B) = 4
               AND CT-D(WS-ROOT, WS-A, WS-B) < WS-BEST
                MOVE CT-D(WS-ROOT, WS-A, WS-B) TO WS-BEST
            END-IF
        END-PERFORM
    END-PERFORM
    COMPUTE WS-ID = WS-LVL - 1
    MOVE CT-L(WS-ROOT) TO WS-LEFT-EDIT
    IF WS-BEST < WS-INF
        MOVE WS-BEST TO WS-EDIT
        DISPLAY WS-ID " expansions: " FUNCTION TRIM(WS-LEFT-EDIT)
                " rooms per side -> fewest steps "
                FUNCTION TRIM(WS-EDIT) "  (max doors/block " WS-MAXP ")"
    ELSE
        DISPLAY WS-ID " expansions: no path"
    END-IF.
    