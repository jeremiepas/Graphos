*> --- Main ---
*> Free-format sample: a program with a nested callback (cobol-language-support).
IDENTIFICATION DIVISION.
PROGRAM-ID. Main.

DATA DIVISION.
WORKING-STORAGE SECTION.
    COPY DD-SAMPLE.
    01 CALLBACK-PTR             PROGRAM-POINTER.
    01 MESSAGE-TEXT             PIC X(40)          VALUE "please CALL ""Not-A-Call"" now".

PROCEDURE DIVISION.
MAIN-LOOP.
    CALL "Util-Run" USING SAMPLE-COUNT
    *> CALL "Commented-Out"
    SET CALLBACK-PTR TO ENTRY "Main-Callback"
    CALL CALLBACK-PTR
    COPY ASSERT REPLACING COND BY ==SAMPLE-COUNT > 0==.
    CALL "Util-Helper" USING SAMPLE-COUNT                                                   SAMPLE-NAME
    GOBACK.

    *> --- Main-Callback ---
    IDENTIFICATION DIVISION.
    PROGRAM-ID. Main-Callback.

    DATA DIVISION.
    LINKAGE SECTION.
        01 LK-VALUE             BINARY-LONG.

    PROCEDURE DIVISION USING LK-VALUE.
        DISPLAY LK-VALUE
        GOBACK.

    END PROGRAM Main-Callback.

END PROGRAM Main.
