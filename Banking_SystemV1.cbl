       IDENTIFICATION DIVISION.
       PROGRAM-ID. LEXI-BANKING-SYSTEM.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       SELECT USER-FILE ASSIGN TO "bank_user_data/users.csv"
               ORGANIZATION IS LINE SEQUENTIAL
               FIlE STATUS IS WS-FILE-STATUS.

       SELECT TRANSACTION-FILE ASSIGN TO "bank_user_data/transachis.csv"
               ORGANIZATION IS LINE SEQUENTIAL
               FIlE STATUS IS WS-FILE-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  USER-FILE.
       01  USER-RECORD               PIC X(100).

       FD  TRANSACTION-FILE.
       01  TRANSACTION-RECORD        PIC X(100).

       WORKING-STORAGE SECTION.
       01  WS-FILE-STATUS            PIC XX.
       01  CURRENT-DATE-FIELD.
           05  CURRENT-DATE    PIC 9(8).
           05  CURRENT-TIME    PIC 9(6).
       01  FORMATTED-DATE      PIC X(10).
       01  FORMATTED-TIME      PIC X(8).
       01  WS-RANDOM-NUMBER    PIC 9(9)V9(9).
       01  WS-SCALED-RANDOM    PIC 9(10).
       01  INPUT-PIN           PIC X(4).
       01  ACCOUNT-CREATED     PIC A VALUE 'N'.
       01  INVALID-ATTEMPTS    PIC 9 VALUE 0.
       01  WS-REMAINING-ATTEMPTS PIC 9 VALUE 3.
       01  USER-CHOICE         PIC 9.
       01  WS-CONTINUE         PIC A VALUE 'Y'.
       01  CONFIRM-PIN         PIC X(4).
       01  CHOICE              PIC 9.
       88  MAX-ATTEMPTS-EXCEEDED VALUE 3. 

      * TRANSACTION SECTION
       77  END-OF-FILE             PIC X VALUE 'N'.
       77  WS-TRANSACTION-DATE     PIC X(10).
       77  WS-TRANSACTION-TIME     PIC X(8).
       77  WS-TRANSACTION-TYPE     PIC X(10).
       77  WS-TRANSACTION-AMOUNT   PIC 9(9)V99.
       77  WS-TRANSACTION-BALANCE  PIC 9(9)V99.
       77  WS-INPUT-TRANSACTION-AMOUNT PIC 9(9)V99.

       01  WS-DELIMITER             PIC X VALUE ','.
       01  WS-INDEX                 PIC 9(2) VALUE 1.

       01  WS-USER-NAME            PIC X(30).
       01  WS-USER-AGE             PIC 9(3).
       01  WS-USER-SEX             PIC X(10).
       01  WS-USER-DOB             PIC X(8).
       01  WS-ACCOUNT-NUMBER       PIC 9(10).
       01  WS-ACCOUNT-BALANCE      PIC 9(7)V99.
       01  WS-PIN                  PIC X(4). 
       01  WS-REMAINING-LENGTH   PIC 9(3).

       PROCEDURE DIVISION.
       CURRENT-DATE-PARA.
           ACCEPT CURRENT-DATE-FIELD FROM DATE YYYYMMDD.
           ACCEPT CURRENT-TIME FROM TIME.
           MOVE CURRENT-DATE(1:4) TO FORMATTED-DATE(1:4).     *> Year
           MOVE '-' TO FORMATTED-DATE(5:1).                   *> Separator
           MOVE CURRENT-DATE(5:2) TO FORMATTED-DATE(6:2).     *> Month
           MOVE '-' TO FORMATTED-DATE(8:1).                   *> Separator
           MOVE CURRENT-DATE(7:2) TO FORMATTED-DATE(9:2).     *> Day
           MOVE CURRENT-TIME(1:2) TO FORMATTED-TIME(1:2).     *> Hour
           MOVE ':' TO FORMATTED-TIME(3:1).                   *> Separator
           MOVE CURRENT-TIME(3:2) TO FORMATTED-TIME(4:2).     *> Minutes
           MOVE ':' TO FORMATTED-TIME(6:1).                   *> Separator
           MOVE CURRENT-TIME(5:2) TO FORMATTED-TIME(7:2).     *> Seconds
       
       CHECK-FILE-EXISTS.
           OPEN INPUT USER-FILE
           IF WS-FILE-STATUS = "00"
               DISPLAY "File exists."
               CLOSE USER-FILE
           ELSE
               DISPLAY "File does not exist. Creating file..."
                OPEN OUTPUT USER-FILE
                CLOSE USER-FILE
           END-IF.

           OPEN INPUT TRANSACTION-FILE
           IF WS-FILE-STATUS = "00"
               DISPLAY "File exists."
               CLOSE TRANSACTION-FILE
           ELSE
               DISPLAY "File does not exist. Creating file..."
               OPEN OUTPUT TRANSACTION-FILE
               CLOSE TRANSACTION-FILE
           END-IF.

       LOGIN-LOGIC.
           DISPLAY "********************************************"
           DISPLAY "*            LEXI BANKING SYSTEM           *"
           DISPLAY "********************************************"
           DISPLAY "   "
           DISPLAY   "----------------------------------------"
           DISPLAY   "                Log in                  "
           DISPLAY   "----------------------------------------"
           PERFORM UNTIL WS-CONTINUE NOT = 'Y'
               DISPLAY "1. Log In"
               DISPLAY "2. Sign Up"
               DISPLAY "3. Exit"
               DISPLAY "Enter your choice: " WITH NO ADVANCING
               ACCEPT USER-CHOICE

               EVALUATE USER-CHOICE
                   WHEN 1
                       PERFORM LOG-IN
                   WHEN 2
                       PERFORM CREATE-ACCOUNT
                   WHEN 3 
                           MOVE 'N' TO WS-CONTINUE
                           DISPLAY 
                  "Thank you for trusting Lexi Banking System. Goodbye!"
                   WHEN OTHER
                       DISPLAY "Invalid choice! Please try again."
               END-EVALUATE
           END-PERFORM
           STOP RUN.

       LOG-IN.
           DISPLAY "Please enter your 4-digit PIN: " WITH NO ADVANCING
           ACCEPT INPUT-PIN
           
           OPEN INPUT USER-FILE
           PERFORM UNTIL END-OF-FILE = 'Y'
               READ USER-FILE INTO USER-RECORD
                   AT END
                       MOVE 'Y' TO END-OF-FILE
                   NOT AT END
                       PERFORM PARSE-USER-RECORD
                       IF INPUT-PIN = WS-PIN
                           DISPLAY "Access granted"
                           PERFORM DISPLAY-MENU
                           MOVE 'Y' TO END-OF-FILE
                       END-IF
               END-READ
           END-PERFORM
           CLOSE USER-FILE

           IF INPUT-PIN NOT = WS-PIN
               ADD 1 TO INVALID-ATTEMPTS
               COMPUTE WS-REMAINING-ATTEMPTS = 3 - INVALID-ATTEMPTS
               DISPLAY "Invalid PIN. Attempts remaining: " 
               WS-REMAINING-ATTEMPTS

               IF MAX-ATTEMPTS-EXCEEDED
                   DISPLAY "Too many failed attempts. Exiting system"
                   MOVE 'N' TO WS-CONTINUE
               END-IF
           END-IF.

       CREATE-ACCOUNT.
           CALL "SYSTEM" USING "clear"
           DISPLAY "********************************************"
           DISPLAY "*            LEXI BANKING SYSTEM           *"
           DISPLAY "********************************************"
           DISPLAY "   "
           DISPLAY   "----------------------------------------"
           DISPLAY   "                Sign up                 "
           DISPLAY   "----------------------------------------"

           DISPLAY "Enter Full name: " WITH NO ADVANCING
           ACCEPT USER-NAME
           DISPLAY "Enter Age: " WITH NO ADVANCING
           ACCEPT USER-AGE
           DISPLAY "Enter Sex: " WITH NO ADVANCING
           ACCEPT USER-SEX
           DISPLAY 
           "Enter Date of birth (YYYYMMDD): " WITH NO ADVANCING
           ACCEPT USER-DOB
           DISPLAY "SIGN UP MENU"
           DISPLAY "   "
           DISPLAY "Enter your name: " WITH NO ADVANCING
           ACCEPT WS-USER-NAME

           DISPLAY "Enter your age: " WITH NO ADVANCING
           ACCEPT WS-USER-AGE

           DISPLAY "Enter your gender: " WITH NO ADVANCING
           ACCEPT WS-USER-SEX

           DISPLAY "Enter your date of birth (YYYYMMDD): " 
           WITH NO ADVANCING
           ACCEPT WS-USER-DOB

           DISPLAY "Create a 4-digit PIN: " WITH NO ADVANCING
           ACCEPT WS-PIN
           DISPLAY "Confirm your PIN: " WITH NO ADVANCING
           ACCEPT CONFIRM-PIN

           IF WS-PIN NOT = CONFIRM-PIN
               DISPLAY "PIN mismatch! Please try again"
               PERFORM CREATE-ACCOUNT
           ELSE
               PERFORM GENERATE-ACCOUNT-NUMBER

               DISPLAY "Enter initial deposit amount: "
               WITH NO ADVANCING
               ACCEPT WS-ACCOUNT-BALANCE
               DISPLAY "Account successfully created!"
               MOVE 'Y' TO ACCOUNT-CREATED
               DISPLAY "***************************************"
               DISPLAY " "
               DISPLAY " "

               STRING WS-USER-NAME DELIMITED BY SIZE
                      WS-DELIMITER
                      WS-USER-AGE DELIMITED BY SIZE
                      WS-DELIMITER
                      WS-USER-SEX DELIMITED BY SIZE
                      WS-DELIMITER
                      WS-USER-DOB DELIMITED BY SIZE
                      WS-DELIMITER
                      WS-ACCOUNT-NUMBER DELIMITED BY SIZE
                      WS-DELIMITER
                      WS-ACCOUNT-BALANCE DELIMITED BY SIZE
                      WS-DELIMITER
                      WS-PIN DELIMITED BY SIZE
                      INTO USER-RECORD
                      WITH POINTER WS-INDEX

               COMPUTE WS-REMAINING-LENGTH = 100 - WS-INDEX + 1
               MOVE SPACES TO USER-RECORD (WS-INDEX:WS-REMAINING-LENGTH)
               DISPLAY USER-RECORD

               OPEN EXTEND USER-FILE
               DISPLAY "File status after OPEN EXTEND: " WS-FILE-STATUS
               WRITE USER-RECORD
               DISPLAY "File status after WRITE: " WS-FILE-STATUS
               CLOSE USER-FILE
           END-IF

           MOVE 0 TO INVALID-ATTEMPTS.

       GENERATE-ACCOUNT-NUMBER.
           MOVE FUNCTION RANDOM TO WS-RANDOM-NUMBER.
           COMPUTE WS-SCALED-RANDOM = 
           WS-RANDOM-NUMBER * 900000000 + 1000000000.
           MOVE FUNCTION NUMVAL-F(WS-SCALED-RANDOM) 
           TO WS-ACCOUNT-NUMBER.

       DISPLAY-MENU.
           PERFORM UNTIL WS-CONTINUE NOT = 'Y'
               DISPLAY "****************************************"
               DISPLAY "*          LEXI BANKING SYSTEM         *"
               DISPLAY "****************************************"
               DISPLAY " "
               DISPLAY "----------------------------------------"
               DISPLAY "                ACCOUNT                 "
               DISPLAY "----------------------------------------"
               DISPLAY "Date           : " FORMATTED-DATE
               DISPLAY "Time           : " FORMATTED-TIME
               DISPLAY "Name           : " WS-USER-NAME
               DISPLAY "Account Number : " WS-ACCOUNT-NUMBER
               DISPLAY "----------------------------------------"
               DISPLAY "CASH           : Php " WS-ACCOUNT-BALANCE
               DISPLAY "----------------------------------------"
               DISPLAY "TOTAL          : Php " WS-ACCOUNT-BALANCE
               DISPLAY "----------------------------------------"
               DISPLAY " "
               DISPLAY "1. View Account Details"
               DISPLAY "2. Deposit Amount"
               DISPLAY "3. Withdraw Amount"
               DISPLAY "4. Logout"
               DISPLAY "ENTER YOUR CHOICE: " WITH NO ADVANCING
               ACCEPT CHOICE
               DISPLAY " "
               DISPLAY " "

               EVALUATE CHOICE
                   WHEN 1
                       PERFORM DISPLAY-ACCOUNT-DETAILS
                   WHEN 2
                       PERFORM DEPOSIT-AMOUNT
                   WHEN 3
                       PERFORM WITHDRAW-AMOUNT
                   WHEN 4
                       PERFORM LOGIN-LOGIC
                   WHEN OTHER
                       DISPLAY "Invalid choice, please try again"
               END-EVALUATE
           END-PERFORM.

       DISPLAY-ACCOUNT-DETAILS.
           DISPLAY "********************************************"
           DISPLAY "*            LEXI BANKING SYSTEM           *"
           DISPLAY "********************************************"
           DISPLAY "   "
           DISPLAY   "----------------------------------------"
           DISPLAY   "            ACCOUNT DETAILS             "
           DISPLAY   "----------------------------------------"
           DISPLAY "Name           : " USER-NAME
           DISPLAY "Account Number : " ACCOUNT-NUMBER
           DISPLAY "Date of Birth  : " USER-DOB
           DISPLAY "Sex            : " USER-SEX
           DISPLAY "Balance        : Php" ACCOUNT-BALANCE
           CALL "SYSTEM" USING "clear"
           DISPLAY "****************************************"
           DISPLAY "*          ACCOUNT DETAILS             *"
           DISPLAY "****************************************"
           DISPLAY "Name           : " WS-USER-NAME
           DISPLAY "Account Number : " WS-ACCOUNT-NUMBER
           DISPLAY "Date of Birth  : " WS-USER-DOB
           DISPLAY "Sex            : " WS-USER-SEX
           DISPLAY "Balance        : Php" WS-ACCOUNT-BALANCE
           DISPLAY "****************************************"
           DISPLAY " "
           DISPLAY " ".

       DEPOSIT-AMOUNT.
           DISPLAY "********************************************"
           DISPLAY "*            LEXI BANKING SYSTEM           *"
           DISPLAY "********************************************"
           DISPLAY "   "
           DISPLAY   "----------------------------------------"
           DISPLAY   "             DEPOSIT AMOUNT             "
           DISPLAY   "----------------------------------------"
           CALL "SYSTEM" USING "clear"
           DISPLAY "****************************************"
           DISPLAY "*          DEPOSIT AMOUNT              *"
           DISPLAY "****************************************"
           DISPLAY "Enter amount to deposit: Php" WITH NO ADVANCING
           ACCEPT TRANSACTION-AMOUNT
           ADD TRANSACTION-AMOUNT TO ACCOUNT-BALANCE
           ACCEPT WS-TRANSACTION-AMOUNT

           ADD WS-TRANSACTION-AMOUNT TO WS-ACCOUNT-BALANCE
           DISPLAY "Deposit successful!"
           DISPLAY "Updated Balance: Php" WS-ACCOUNT-BALANCE
           DISPLAY "****************************************"
           DISPLAY " "
           DISPLAY " ".

           WITHDRAW-AMOUNT.
           DISPLAY "********************************************"
           DISPLAY "*            LEXI BANKING SYSTEM           *"
           DISPLAY "********************************************"
           DISPLAY "   "
           DISPLAY   "----------------------------------------"
           DISPLAY   "             WITHDRAW AMOUNT            "
           DISPLAY   "----------------------------------------"
       WITHDRAW-AMOUNT.
           CALL "SYSTEM" USING "clear"
           DISPLAY "****************************************"
           DISPLAY "*          WITHDRAW AMOUNT             *"
           DISPLAY "****************************************"
           DISPLAY "Enter amount to withdraw: " WITH NO ADVANCING
           ACCEPT WS-INPUT-TRANSACTION-AMOUNT

           IF WS-INPUT-TRANSACTION-AMOUNT < 30000
               SUBTRACT WS-INPUT-TRANSACTION-AMOUNT FROM ACCOUNT-BALANCE
               DISPLAY "****************************************"
               SUBTRACT WS-INPUT-TRANSACTION-AMOUNT 
               FROM WS-ACCOUNT-BALANCE
               DISPLAY "Withdrawal successful!"
               DISPLAY "Updated Balance: Php" ACCOUNT-BALANCE
               DISPLAY " (Thank you for banking with us!) "
               DISPLAY "Updated Balance: Php" WS-ACCOUNT-BALANCE
               DISPLAY "****************************************"
               DISPLAY " "
               DISPLAY " "
           ELSE IF WS-INPUT-TRANSACTION-AMOUNT > WS-ACCOUNT-BALANCE
               DISPLAY "Insufficient balance!"
           ELSE
               DISPLAY "*****************************************"
               DISPLAY "            WITHDRAWAL FAILED!"
               DISPLAY " You can only withdraw Php 30,000 below. "
               DISPLAY "              Try again..."
               DISPLAY "*****************************************"
               DISPLAY " "
               DISPLAY " "
           END-IF.

       TRANSACTION-HISTORY.
           DISPLAY "****************************************"
           DISPLAY "*          TRANSACTION HISTORY         *"
           DISPLAY "****************************************"
           OPEN INPUT TRANSACTION-FILE
           PERFORM UNTIL END-OF-FILE = 'Y'
               READ TRANSACTION-FILE INTO TRANSACTION-RECORD
                   AT END
                       MOVE 'Y' TO END-OF-FILE
                   NOT AT END
                       PERFORM PARSE-TRANSACTION-RECORD
                       DISPLAY "Date: " WS-TRANSACTION-DATE
                       DISPLAY "Time: " WS-TRANSACTION-TIME
                       DISPLAY "Type: " WS-TRANSACTION-TYPE
                       DISPLAY "Amount: Php " WS-TRANSACTION-AMOUNT
                       DISPLAY "Balance: Php " WS-TRANSACTION-BALANCE
                       DISPLAY 
                       "----------------------------------------"
               END-READ
           END-PERFORM
           CLOSE TRANSACTION-FILE
           DISPLAY "Press any key to return to the menu." 
           WITH NO ADVANCING
           ACCEPT OMITTED.

       PARSE-USER-RECORD.
           UNSTRING USER-RECORD
               DELIMITED BY WS-DELIMITER
               INTO WS-USER-NAME
                    WS-USER-AGE
                    WS-USER-SEX
                    WS-USER-DOB
                    WS-ACCOUNT-NUMBER
                    WS-ACCOUNT-BALANCE
                    WS-PIN
           END-UNSTRING.

       PARSE-TRANSACTION-RECORD.
           UNSTRING TRANSACTION-RECORD
               DELIMITED BY WS-DELIMITER
               INTO WS-TRANSACTION-DATE
                    WS-TRANSACTION-TIME
                    WS-TRANSACTION-TYPE
                    WS-TRANSACTION-AMOUNT
                    WS-TRANSACTION-BALANCE
           END-UNSTRING.