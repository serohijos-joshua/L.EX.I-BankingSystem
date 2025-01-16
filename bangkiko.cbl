      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BANK-ACCOUNT-SYSTEM.
       ENVIRONMENT DIVISION.
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 ACC-NUM PIC 9(10) VALUE 09812713.
       01 ACCOUNT-NUMBER PIC 99999999999.

       01 USER-DETAILS.
           05 USER-NAME          PIC A(30) .
           05 USER-SEX           PIC A(10).
            05 USER-AGE           PIC 9(3).
           05 USER-DOB           PIC X(8).

           05 ACCOUNT-BALANCE    PIC 9(7)V99.

       01 TRANSACTION-AMOUNT     PIC 9(7)V99.
       01 CHOICE                 PIC 9 .
       01 WS-CONTINUE            PIC A VALUE 'Y'.

       PROCEDURE DIVISION.

       MOVE ACC-NUM TO ACCOUNT-NUMBER.

       MAIN-LOGIC.

           DISPLAY "************************************".
           DISPLAY "*     BANK ACCOUNT SYSTEM          *".
           DISPLAY "************************************".


           PERFORM UNTIL WS-CONTINUE NOT = 'Y'
               DISPLAY "------------------------------------"
               DISPLAY "Please select an option: "
               DISPLAY "1. Create Account"
               DISPLAY "2. View Account Details"
               DISPLAY "3. Deposit Amount"
               DISPLAY "4. Exit"
               DISPLAY "ENTER YOUR CHOICE: " NO ADVANCING
               ACCEPT CHOICE

               EVALUATE CHOICE
                   WHEN 1
                       PERFORM CREATE-ACCOUNT
                   WHEN 2
                       PERFORM DISPLAY-ACCOUNT-DETAILS
                   WHEN 3
                       PERFORM DEPOSIT-AMOUNT
                   WHEN 4
                       MOVE 'N' TO WS-CONTINUE
                     DISPLAY "Thank LODS you for using the system."
                   WHEN OTHER
                       DISPLAY "Invalid choice, please try again."
               END-EVALUATE
           END-PERFORM.

           STOP RUN.

       CREATE-ACCOUNT.
           DISPLAY "------------------------------------"
           DISPLAY "Enter your name: " NO ADVANCING
           ACCEPT USER-NAME
           DISPLAY "Enter your age: " NO ADVANCING
           ACCEPT USER-AGE
           DISPLAY "Enter your sex: " NO ADVANCING
           ACCEPT USER-SEX
           DISPLAY "Enter your date of birth: " NO ADVANCING
           ACCEPT USER-DOB
           DISPLAY "Enter initial deposit amount: " NO ADVANCING
           ACCEPT ACCOUNT-BALANCE
           DISPLAY "Account successfully created!"
           DISPLAY "------------------------------------".


       DISPLAY-ACCOUNT-DETAILS.
           DISPLAY "------------------------------------"
           DISPLAY "Account Details:"
           DISPLAY "Name          : " USER-NAME
           DISPLAY "Account Number: " ACCOUNT-NUMBER
           DISPLAY "Balance       : $" ACCOUNT-BALANCE
           DISPLAY "------------------------------------".


       DEPOSIT-AMOUNT.
           DISPLAY "------------------------------------"
           DISPLAY "Enter amount to deposit: "
           ACCEPT TRANSACTION-AMOUNT
           ADD TRANSACTION-AMOUNT TO ACCOUNT-BALANCE
           DISPLAY "Deposit successful!"
           DISPLAY "Updated Balance: $" ACCOUNT-BALANCE
           DISPLAY "------------------------------------"
           .
