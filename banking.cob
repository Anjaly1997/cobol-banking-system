       IDENTIFICATION DIVISION.
       PROGRAM-ID. BANKING.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT TRANSACTION-FILE ASSIGN TO "transaction.txt"
           ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  TRANSACTION-FILE.
       01  TRANSACTION-RECORD.
           05 ACCOUNT-NUMBER     PIC X(4).
           05 FILLER             PIC X(1).
           05 TRANSACTION-TYPE   PIC X(8).
           05 FILLER             PIC X(1).
           05 AMOUNT             PIC 9(4).

       WORKING-STORAGE SECTION.
       01  END-OF-FILE           PIC X VALUE "N".
       01  CURRENT-BALANCE       PIC 9(5) VALUE 0.

       PROCEDURE DIVISION.
           OPEN INPUT TRANSACTION-FILE

           PERFORM UNTIL END-OF-FILE = "Y"
               READ TRANSACTION-FILE
                   AT END
                       MOVE "Y" TO END-OF-FILE
                   NOT AT END
                       DISPLAY "ACCOUNT: " ACCOUNT-NUMBER
                       DISPLAY "TYPE   : " TRANSACTION-TYPE
                       DISPLAY "AMOUNT : " AMOUNT

                       IF TRANSACTION-TYPE = "DEPOSIT "
                           ADD AMOUNT TO CURRENT-BALANCE
                       END-IF

                       IF TRANSACTION-TYPE = "WITHDRAW"
                           SUBTRACT AMOUNT FROM CURRENT-BALANCE
                       END-IF

                       DISPLAY "BALANCE: " CURRENT-BALANCE
                       DISPLAY "-------------------------"
               END-READ
           END-PERFORM

           CLOSE TRANSACTION-FILE
           STOP RUN.
