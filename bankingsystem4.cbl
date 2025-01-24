      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. LEXI-BANKING-SYSTEM.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  CURRENT-DATE-FIELD.
        05  CURRENT-DATE    PIC 9(8).
        05  CURRENT-TIME    PIC 9(6).
       01  FORMATTED-DATE      PIC X(10).
       01  FORMATTED-TIME      PIC X(8).
       01 WS-RANDOM-NUMBER    PIC 9(9)V9(9).
       01 WS-SCALED-RANDOM    PIC 9(10).
       01 ACCOUNT-NUMBER          PIC 9(10).
       01 USER-NAME               PIC A(30).
       01 USER-SEX                PIC A(10).
       01 USER-AGE                PIC 9(3).
       01 USER-DOB                PIC X(8).
       01 ACCOUNT-BALANCE         PIC 9(7)V99.
       01 TRANSACTION-AMOUNT      PIC 9(7)V99.
       01 PIN                     PIC X(4).
       01 CONFIRM-PIN             PIC X(4).
       01 CHOICE                  PIC 9.
       01 WS-CONTINUE             PIC A VALUE 'Y'.
       01 INPUT-PIN               PIC X(4).
       01 ACCOUNT-CREATED         PIC A VALUE 'N'.
       01 INVALID-ATTEMPTS        PIC 9 VALUE 0.
       01 WS-REMAINING-ATTEMPTS   PIC 9 VALUE 3.
       88 MAX-ATTEMPTS-EXCEEDED   VALUE 3.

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

       MAIN-LOGIC.

           DISPLAY "********************************************"
           DISPLAY "*            LEXI BANKING SYSTEM           *"
           DISPLAY "********************************************"
           PERFORM UNTIL WS-CONTINUE NOT = 'Y'
               IF ACCOUNT-CREATED = 'N'
                   PERFORM CREATE-ACCOUNT
               ELSE
                   DISPLAY
                  "Please enter your 4-digit PIN: " WITH NO ADVANCING
                   ACCEPT INPUT-PIN

                   IF INPUT-PIN = PIN
                       DISPLAY "Access granted"
                       PERFORM DISPLAY-MENU
                   ELSE
                       ADD 1 TO INVALID-ATTEMPTS
                  COMPUTE WS-REMAINING-ATTEMPTS = 3 - INVALID-ATTEMPTS
                       DISPLAY
             "Invalid PIN. Attempts remaining: " WS-REMAINING-ATTEMPTS

                IF MAX-ATTEMPTS-EXCEEDED
                           DISPLAY
                           "Too many failed attempts. Exiting system"
                           MOVE 'N' TO WS-CONTINUE
                       END-IF
                   END-IF
               END-IF
           END-PERFORM

           STOP RUN.


       CREATE-ACCOUNT.
           DISPLAY "   "
           DISPLAY "CREATE AN ACCOUNT....."
           DISPLAY "   "
           DISPLAY "Enter your name: " WITH NO ADVANCING
           ACCEPT USER-NAME

           DISPLAY "Enter your age: " WITH NO ADVANCING
           ACCEPT USER-AGE

           DISPLAY "Enter your sex: " WITH NO ADVANCING
           ACCEPT USER-SEX

           DISPLAY
                   "Enter your date of birth (YYYYMMDD): " NO ADVANCING
           ACCEPT USER-DOB

           DISPLAY "Create a 4-digit PIN: " WITH NO ADVANCING
           ACCEPT PIN
           DISPLAY "Confirm your PIN: " WITH NO ADVANCING
           ACCEPT CONFIRM-PIN

           IF PIN NOT = CONFIRM-PIN
               DISPLAY "PIN mismatch! Please try again"
               PERFORM CREATE-ACCOUNT
           ELSE
               PERFORM GENERATE-ACCOUNT-NUMBER

               DISPLAY
               "Enter initial deposit amount: " WITH NO ADVANCING
               ACCEPT ACCOUNT-BALANCE
               DISPLAY "Account successfully created!"
               MOVE 'Y' TO ACCOUNT-CREATED
               DISPLAY "***************************************"
           END-IF

           MOVE 0 TO INVALID-ATTEMPTS.

       GENERATE-ACCOUNT-NUMBER.
       MOVE FUNCTION RANDOM TO WS-RANDOM-NUMBER.
       COMPUTE
       WS-SCALED-RANDOM = WS-RANDOM-NUMBER * 900000000 + 1000000000.
       MOVE FUNCTION NUMVAL-F(WS-SCALED-RANDOM) TO ACCOUNT-NUMBER.

           DISPLAY-MENU.
           CALL "SYSTEM" USING "cls"
           PERFORM UNTIL WS-CONTINUE NOT = 'Y'
               DISPLAY "****************************************"
               DISPLAY "*            LEXI BANKING SYSTEM       *"
               DISPLAY "****************************************"
               DISPLAY " "
               DISPLAY "----------------------------------------"
               DISPLAY "              DEPOSIT SLIP              "
               DISPLAY "----------------------------------------"
               DISPLAY "Date           : " FORMATTED-DATE
               DISPLAY "Time           : " FORMATTED-TIME
               DISPLAY "Name           : " USER-NAME
               DISPLAY "Account Number : " ACCOUNT-NUMBER
               DISPLAY "----------------------------------------"
               DISPLAY "CASH           : Php " ACCOUNT-BALANCE
               DISPLAY "CHECKS         : Php  0.00"
               DISPLAY "----------------------------------------"
               DISPLAY "Subtotal       : Php  0.00"
               DISPLAY "Less Cash Back : Php  0.00"
               DISPLAY "----------------------------------------"
               DISPLAY "TOTAL          : Php " ACCOUNT-BALANCE
               DISPLAY "----------------------------------------"
               DISPLAY " "
               DISPLAY "1. View Account Details"
               DISPLAY "2. Deposit Amount"
               DISPLAY "3. Withdraw Amount"
               DISPLAY "4. Exit"
               DISPLAY "ENTER YOUR CHOICE: " WITH NO ADVANCING
               ACCEPT CHOICE

               EVALUATE CHOICE
                   WHEN 1
                       PERFORM DISPLAY-ACCOUNT-DETAILS
                   WHEN 2
                       PERFORM DEPOSIT-AMOUNT
                   WHEN 3
                       PERFORM WITHDRAW-AMOUNT
                   WHEN 4
                       MOVE 'N' TO WS-CONTINUE
                       DISPLAY
                  "Thank you for trusting Lexi Banking System. Goodbye!"
                   WHEN OTHER
                       DISPLAY "Invalid choice, please try again"
               END-EVALUATE
           END-PERFORM.

       DISPLAY-ACCOUNT-DETAILS.
           CALL "SYSTEM" USING "cls"
           DISPLAY "****************************************"
           DISPLAY "*          ACCOUNT DETAILS             *"
           DISPLAY "****************************************"
           DISPLAY "Name           : " USER-NAME
           DISPLAY "Account Number : " ACCOUNT-NUMBER
           DISPLAY "Date of Birth  : " USER-DOB
           DISPLAY "Sex            : " USER-SEX
           DISPLAY "Balance        : Php" ACCOUNT-BALANCE
           DISPLAY "****************************************".

       DEPOSIT-AMOUNT.
           CALL "SYSTEM" USING "cls"
           DISPLAY "****************************************"
           DISPLAY "*          DEPOSIT AMOUNT              *"
           DISPLAY "****************************************"
           DISPLAY "Enter amount to deposit: Php" WITH NO ADVANCING
           ACCEPT TRANSACTION-AMOUNT

           ADD TRANSACTION-AMOUNT TO ACCOUNT-BALANCE
           DISPLAY "Deposit successful!"
           DISPLAY "Updated Balance: Php" ACCOUNT-BALANCE
           DISPLAY "****************************************".

       WITHDRAW-AMOUNT.
           CALL "SYSTEM" USING "cls"
           DISPLAY "****************************************"
           DISPLAY "*          WITHDRAW AMOUNT             *"
           DISPLAY "****************************************"
           DISPLAY "Enter amount to withdraw: " WITH NO ADVANCING
           ACCEPT TRANSACTION-AMOUNT

           IF TRANSACTION-AMOUNT > ACCOUNT-BALANCE
               DISPLAY "Insufficient balance!"
           ELSE
               SUBTRACT TRANSACTION-AMOUNT FROM ACCOUNT-BALANCE
               DISPLAY "Withdrawal successful!"
           END-IF

           DISPLAY "Updated Balance: $" ACCOUNT-BALANCE
           DISPLAY "****************************************".
