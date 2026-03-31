IDENTIFICATION DIVISION.
PROGRAM-ID. BANQUE-BATCH.

ENVIRONMENT DIVISION.
INPUT-OUTPUT SECTION.  
FILE-CONTROL.
    SELECT CLIENT-FILE ASSIGN TO "bank-clients.txt"
        ORGANIZATION IS LINE SEQUENTIAL.

    SELECT TRANSACTION-FILE ASSIGN TO "transaction.txt"
        ORGANIZATION IS LINE SEQUENTIAL.

    SELECT REPORT-FILE ASSIGN TO "report.txt"
        ORGANIZATION IS LINE SEQUENTIAL.

DATA DIVISION.
FILE SECTION.

FD CLIENT-FILE.
01 CLIENT-LINE PIC X(20).

FD TRANSACTION-FILE.
01 TRANSACTION-LINE PIC X(50).

FD REPORT-FILE.
01 REPORT-RECORD.
   05 RPT-NAME PIC X(20).
   05 RPT-SOLDE PIC Z(7).99.

WORKING-STORAGE SECTION.

01 WS-CLIENT PIC X(20).
01 WS-TNAME PIC X(20).
01 WS-TYPE PIC X(10).
01 WS-AMOUNT PIC 9(7)V99.
01 WS-SOLDE PIC S9(7)V99.

01 EOF-CLIENT PIC X VALUE "N".
01 EOF-TRANS PIC X VALUE "N".

PROCEDURE DIVISION.

    OPEN INPUT CLIENT-FILE
         INPUT TRANSACTION-FILE
         OUTPUT REPORT-FILE

    PERFORM UNTIL EOF-CLIENT = "Y"

        READ CLIENT-FILE
            AT END
                MOVE "Y" TO EOF-CLIENT
            NOT AT END

                MOVE FUNCTION UPPER-CASE(CLIENT-LINE) TO WS-CLIENT
                MOVE 0 TO WS-SOLDE

                *> Revenir au début du fichier transaction
                CLOSE TRANSACTION-FILE
                OPEN INPUT TRANSACTION-FILE
                MOVE "N" TO EOF-TRANS

                PERFORM UNTIL EOF-TRANS = "Y"

                    READ TRANSACTION-FILE
                        AT END
                            MOVE "Y" TO EOF-TRANS
                        NOT AT END

                            UNSTRING TRANSACTION-LINE
                                DELIMITED BY ","
                                INTO WS-TNAME WS-TYPE WS-AMOUNT
                            END-UNSTRING

                            IF WS-TNAME = WS-CLIENT

                                IF WS-TYPE = "DEPOT"
                                    ADD WS-AMOUNT TO WS-SOLDE
                                END-IF

                                IF WS-TYPE = "RETRAIT"
                                    SUBTRACT WS-AMOUNT FROM WS-SOLDE
                                END-IF

                            END-IF

                    END-READ

                END-PERFORM

                MOVE WS-CLIENT TO RPT-NAME
                MOVE WS-SOLDE TO RPT-SOLDE
                WRITE REPORT-RECORD

        END-READ

    END-PERFORM

    CLOSE CLIENT-FILE
          TRANSACTION-FILE
          REPORT-FILE

    DISPLAY "Traitement terminé"

    STOP RUN.
