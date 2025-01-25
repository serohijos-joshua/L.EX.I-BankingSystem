       IDENTIFICATION DIVISION.
       PROGRAM-ID. LEXI-BANKING-SYSTEM.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT USER-FILE ASSIGN TO 
                   "bank_user_data/users.dat"
                   ORGANIZATION IS LINE SEQUENTIAL.

           SELECT TRANSACTION-FILE ASSIGN TO 
                   "bank_user_data/transachis.dat"
                   ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  USER-FILE.
       01  USER-RECORD.
           05  USER-NAME           PIC A(30).
           05  USER-AGE            PIC 9(3).
           05  USER-SEX            PIC A(10).
           05  USER-DOB            PIC X(8).
           05  ACCOUNT-NUMBER      PIC 9(10).
           05  ACCOUNT-BALANCE     PIC 9(7)V99.
           05  USER-PASSWORD       PIC X(20).
           05  USER-PIN            PIC X(4).
           01 LOGIN-ATTEMPTS      PIC 9(02) VALUE 0.

       FD  TRANSACTION-FILE.
       01  TRANSACTION-RECORD.
           05  TRANSACTION-DATE     PIC X(10).
           05  TRANSACTION-TIME     PIC X(8).
           05  TRANSACTION-TYPE     PIC X(10).
           05  TRANSACTION-AMOUNT   PIC 9(9)V99.
           05  TRANSACTION-BALANCE  PIC 9(9)V99.

       WORKING-STORAGE SECTION.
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
       01  MAX-ATTEMPTS-EXCEEDED PIC 9 VALUE 3. 
       01  LOGIN-SUCCESSFUL    PIC X VALUE 'N'.

      * TRANSACTION SECTION
       77  END-OF-FILE             PIC X VALUE 'N'.
       77  WS-TRANSACTION-DATE     PIC X(10).
       77  WS-TRANSACTION-TIME     PIC X(8).
       77  WS-TRANSACTION-TYPE     PIC X(10).
       77  WS-TRANSACTION-AMOUNT   PIC 9(9)V99.
       77  WS-TRANSACTION-BALANCE  PIC 9(9)V99.
       77  WS-INPUT-TRANSACTION-AMOUNT PIC 9(9)V99.


       01 CURRENCY-CHOICE       PIC 99.
       01 EXCHANGE-CONFIRM      PIC X.
       01 EXCHANGE-AMOUNT       PIC 9(8)V99.
       01 EXCHANGE-RESULT       PIC 9(8)V99.
       01 SELECTED-RATE         PIC 9(8)V99.

       01 CURRENCY-RATES.
          05 USD-TO-PHP         PIC 9(8)V99 VALUE 58.31.
          05 EUR-TO-PHP         PIC 9(8)V99 VALUE 61.20.
          05 GBP-TO-PHP         PIC 9(8)V99 VALUE 72.7.
          05 INR-TO-PHP         PIC 9(8)V99 VALUE 0.68.
          05 AUD-TO-PHP         PIC 9(8)V99 VALUE 38.61.
          05 CAD-TO-PHP         PIC 9(8)V99 VALUE 40.69.
          05 SGD-TO-PHP         PIC 9(8)V99 VALUE 43.32.
          05 CHF-TO-PHP         PIC 9(8)V99 VALUE 64.37.
          05 MYR-TO-PHP         PIC 9(8)V99 VALUE 13.32.
          05 JPY-TO-PHP         PIC 9(8)V99 VALUE 0.37.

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
           
           
       MAIN-MENU.
           PERFORM UNTIL WS-CONTINUE NOT = 'Y'
               DISPLAY "********************************************"
               DISPLAY "*            LEXI BANKING SYSTEM           *"
               DISPLAY "********************************************"
               DISPLAY "   "
               DISPLAY   "----------------------------------------"
               DISPLAY   "                Main Menu               "
               DISPLAY   "----------------------------------------"
               DISPLAY "1. Log In"
               DISPLAY "2. Sign Up"
               DISPLAY "3. About the Developers"
               DISPLAY "4. Exit"
               DISPLAY "Enter your choice: " WITH NO ADVANCING
               ACCEPT USER-CHOICE

               EVALUATE USER-CHOICE
                   WHEN 1
                       PERFORM LOG-IN
                       IF LOGIN-SUCCESSFUL = 'Y'
                           PERFORM DISPLAY-MENU
                       END-IF
                   WHEN 2
                       PERFORM CREATE-ACCOUNT
                   WHEN 3
                       PERFORM ABOUT-DEVELOPERS
                   WHEN 4
                       MOVE 'N' TO WS-CONTINUE
                       DISPLAY 
                     "Thank you for using Lexi Banking System. Goodbye!"
                   WHEN OTHER
                       DISPLAY "Invalid choice, please try again"
               END-EVALUATE
           END-PERFORM.

       LOG-IN.
           DISPLAY "********************************************"
           DISPLAY "*            LEXI BANKING SYSTEM           *"
           DISPLAY "********************************************"
           DISPLAY   "----------------------------------------"
           DISPLAY   "                Log in                  "
           DISPLAY   "----------------------------------------"
           
    
           PERFORM UNTIL LOGIN-SUCCESSFUL = 'Y' OR LOGIN-ATTEMPTS = 3
           DISPLAY "Enter Username: " WITH NO ADVANCING
           ACCEPT USER-NAME
           IF USER-NAME = SPACES
               DISPLAY "You must enter a username. Please try again."
               CONTINUE
           END-IF
   
           DISPLAY "Enter Password: " WITH NO ADVANCING
           ACCEPT USER-PASSWORD
           IF USER-PASSWORD = SPACES
               DISPLAY "You must enter a password. Please try again."
               CONTINUE
           END-IF
   
           DISPLAY "Enter PIN: " WITH NO ADVANCING
           ACCEPT USER-PIN
           IF USER-PIN = SPACES
               DISPLAY "You must enter a PIN. Please try again."
               CONTINUE
           END-IF

           INSPECT USER-NAME REPLACING TRAILING SPACES BY SPACE
           INSPECT USER-PASSWORD REPLACING TRAILING SPACES BY SPACE
           INSPECT USER-PIN REPLACING TRAILING SPACES BY SPACE

               OPEN INPUT USER-FILE
               MOVE 'N' TO END-OF-FILE
               PERFORM UNTIL END-OF-FILE = 'Y'
                   READ USER-FILE INTO USER-RECORD
                       AT END
                           MOVE 'Y' TO END-OF-FILE
                       NOT AT END
                           IF USER-NAME = USER-NAME OF USER-RECORD AND
                        USER-PASSWORD = USER-PASSWORD OF USER-RECORD AND
                        USER-PIN = USER-PIN OF USER-RECORD
                               DISPLAY "Login successful!"
                               MOVE 'Y' TO LOGIN-SUCCESSFUL
                               MOVE 'Y' TO END-OF-FILE
                           END-IF
                   END-READ
               END-PERFORM
               CLOSE USER-FILE

               IF LOGIN-SUCCESSFUL = 'N'
                   ADD 1 TO LOGIN-ATTEMPTS
                   DISPLAY 
               "Incorrect credentials. Attempt " LOGIN-ATTEMPTS " of 3."
                   IF LOGIN-ATTEMPTS = 3
                       DISPLAY 
                     "Too many failed attempts. Please try again later."
                   END-IF
               END-IF
              END-PERFORM.

       CREATE-ACCOUNT.
           DISPLAY "********************************************"
           DISPLAY "*            LEXI BANKING SYSTEM           *"
           DISPLAY "********************************************"
           DISPLAY "   "
           DISPLAY   "----------------------------------------"
           DISPLAY   "                Sign up                 "
           DISPLAY   "----------------------------------------"
           DISPLAY "   "
           DISPLAY "Enter Full name: " WITH NO ADVANCING
           ACCEPT USER-NAME OF USER-RECORD
           PERFORM UNTIL USER-NAME OF USER-RECORD NOT = SPACES
               DISPLAY "Full name cannot be empty. Please try again."
               DISPLAY "Enter Full name: " WITH NO ADVANCING
               ACCEPT USER-NAME OF USER-RECORD
           END-PERFORM
       
           DISPLAY "Enter Age: " WITH NO ADVANCING
           ACCEPT USER-AGE OF USER-RECORD
           PERFORM UNTIL USER-AGE OF USER-RECORD > 0
               DISPLAY "Age must be greater than 0. Please try again."
               DISPLAY "Enter Age: " WITH NO ADVANCING
               ACCEPT USER-AGE OF USER-RECORD
           END-PERFORM
       
           DISPLAY "Enter Sex: " WITH NO ADVANCING
           ACCEPT USER-SEX OF USER-RECORD
           PERFORM UNTIL USER-SEX OF USER-RECORD NOT = SPACES
               DISPLAY "Sex cannot be empty. Please try again."
               DISPLAY "Enter Sex: " WITH NO ADVANCING
               ACCEPT USER-SEX OF USER-RECORD
           END-PERFORM
       
           DISPLAY "Enter Date of birth (YYYYMMDD): " WITH NO ADVANCING
           ACCEPT USER-DOB OF USER-RECORD
           PERFORM UNTIL USER-DOB OF USER-RECORD NOT = SPACES
               DISPLAY 
               "Date of birth cannot be empty. Please try again."
               DISPLAY 
               "Enter Date of birth (YYYYMMDD): " WITH NO ADVANCING
               ACCEPT USER-DOB OF USER-RECORD
           END-PERFORM
       
           DISPLAY "Create a Password: " WITH NO ADVANCING
           ACCEPT USER-PASSWORD OF USER-RECORD
           PERFORM UNTIL USER-PASSWORD OF USER-RECORD NOT = SPACES
               DISPLAY "Password cannot be empty. Please try again."
               DISPLAY "Create a Password: " WITH NO ADVANCING
               ACCEPT USER-PASSWORD OF USER-RECORD
           END-PERFORM
       
           DISPLAY "Create a 4-digit PIN: " WITH NO ADVANCING
           ACCEPT USER-PIN OF USER-RECORD
           PERFORM UNTIL USER-PIN OF USER-RECORD NOT = SPACES
               DISPLAY "PIN cannot be empty. Please try again."
               DISPLAY "Create a 4-digit PIN: " WITH NO ADVANCING
               ACCEPT USER-PIN OF USER-RECORD
           END-PERFORM
       
           DISPLAY "Confirm your PIN: " WITH NO ADVANCING
           ACCEPT CONFIRM-PIN
           PERFORM UNTIL USER-PIN OF USER-RECORD = CONFIRM-PIN
               DISPLAY "PIN mismatch! Please try again."
               DISPLAY "Create a 4-digit PIN: " WITH NO ADVANCING
               ACCEPT USER-PIN OF USER-RECORD
               DISPLAY "Confirm your PIN: " WITH NO ADVANCING
               ACCEPT CONFIRM-PIN
           END-PERFORM
       
           PERFORM GENERATE-ACCOUNT-NUMBER
           MOVE ACCOUNT-NUMBER TO ACCOUNT-NUMBER OF USER-RECORD
           MOVE 0 TO ACCOUNT-BALANCE OF USER-RECORD
           OPEN OUTPUT USER-FILE
           WRITE USER-RECORD
           CLOSE USER-FILE
           DISPLAY "Account created successfully!"
       
           MOVE 0 TO INVALID-ATTEMPTS.


       GENERATE-ACCOUNT-NUMBER.
           MOVE FUNCTION RANDOM TO WS-RANDOM-NUMBER.
           COMPUTE 
           WS-SCALED-RANDOM = WS-RANDOM-NUMBER * 900000000 + 1000000000.
           MOVE FUNCTION NUMVAL-F(WS-SCALED-RANDOM) TO ACCOUNT-NUMBER.

           ABOUT-DEVELOPERS.
           DISPLAY "********************************************"
           DISPLAY "*            ABOUT THE DEVELOPERS          *"
           DISPLAY "********************************************"
           DISPLAY " "
                DISPLAY "Jermaine Razehl S. Agulto"
                DISPLAY "John Albert F. Olazo"
                DISPLAY "Joshua L. Serohijos"
                DISPLAY "Hanz Matthew A. Gagtan"
           DISPLAY " "
           DISPLAY 
           "Press any key to return to the main menu." WITH NO ADVANCING
           ACCEPT OMITTED.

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
               DISPLAY "Name           : " USER-NAME
               DISPLAY "Account Number : " ACCOUNT-NUMBER
               DISPLAY "----------------------------------------"
               DISPLAY "CASH           : Php " ACCOUNT-BALANCE
               DISPLAY "----------------------------------------"
               DISPLAY "TOTAL          : Php " ACCOUNT-BALANCE
               DISPLAY "----------------------------------------"
               DISPLAY " "
               DISPLAY "1. View Account Details"
               DISPLAY "2. Deposit Amount"
               DISPLAY "3. Withdraw Amount"
               DISPLAY "4. "
               DISPLAY "4. Transaction History"
               DISPLAY "5. Logout"
               DISPLAY "6. Exit"
               DISPLAY "ENTER YOUR CHOICE: " WITH NO ADVANCING
               ACCEPT CHOICE
               DISPLAY "----------------------------------------"
               DISPLAY " "

               EVALUATE CHOICE
                   WHEN 1
                       PERFORM DISPLAY-ACCOUNT-DETAILS
                   WHEN 2
                       PERFORM DEPOSIT-AMOUNT
                   WHEN 3
                       PERFORM WITHDRAW-AMOUNT
                   WHEN 4
                       PERFORM TRANSACTION-HISTORY
                   WHEN 5 
                       PERFORM LOG-IN
                   WHEN 6
                       MOVE 'N' TO WS-CONTINUE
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
           DISPLAY "Enter amount to deposit: Php" WITH NO ADVANCING
           ACCEPT TRANSACTION-AMOUNT
           ADD TRANSACTION-AMOUNT TO ACCOUNT-BALANCE
           DISPLAY "Deposit successful!"
           DISPLAY "Updated Balance: Php" ACCOUNT-BALANCE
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
           DISPLAY "Enter amount to withdraw: " WITH NO ADVANCING
           ACCEPT WS-INPUT-TRANSACTION-AMOUNT

           IF WS-INPUT-TRANSACTION-AMOUNT > ACCOUNT-BALANCE
               DISPLAY "Insufficient balance!"
           ELSE IF WS-INPUT-TRANSACTION-AMOUNT < 30000
               SUBTRACT WS-INPUT-TRANSACTION-AMOUNT FROM ACCOUNT-BALANCE
               DISPLAY "****************************************"
               DISPLAY "Withdrawal successful!"
               DISPLAY "Updated Balance: Php" ACCOUNT-BALANCE
               DISPLAY " (Thank you for banking with us!) "
               DISPLAY "****************************************"
               DISPLAY " "
               DISPLAY " "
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
                       MOVE TRANSACTION-DATE TO WS-TRANSACTION-DATE
                       MOVE TRANSACTION-TIME TO WS-TRANSACTION-TIME
                       MOVE TRANSACTION-TYPE TO WS-TRANSACTION-TYPE
                       MOVE TRANSACTION-AMOUNT TO WS-TRANSACTION-AMOUNT
                      MOVE TRANSACTION-BALANCE TO WS-TRANSACTION-BALANCE
                       DISPLAY "Date: " WS-TRANSACTION-DATE
                       DISPLAY "Time: " WS-TRANSACTION-TIME
                       DISPLAY "Type: " WS-TRANSACTION-TYPE
                       DISPLAY "Amount: Php " WS-TRANSACTION-AMOUNT
                       DISPLAY "Balance: Php " WS-TRANSACTION-BALANCE
                      DISPLAY "----------------------------------------"
               END-READ
           END-PERFORM
           CLOSE TRANSACTION-FILE
           DISPLAY 
           "Press any key to return to the menu." WITH NO ADVANCING
           ACCEPT OMITTED.
