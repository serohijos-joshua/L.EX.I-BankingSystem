       IDENTIFICATION DIVISION.
       PROGRAM-ID. FINNOVA-BANKING-SYSTEM.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT USER-FILE ASSIGN TO 
               "bank_user_data/users.dat"
               ORGANIZATION IS RELATIVE
               ACCESS MODE IS DYNAMIC
               RELATIVE KEY IS REL-KEY
               FILE STATUS IS WS-FILE-STATUS.
           
           SELECT TRANSACTION-FILE ASSIGN TO 
               "bank_user_data/transachis.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FILE-STATUS.


       DATA DIVISION.

       FILE SECTION.
       FD  USER-FILE.
       01  USER-RECORD.          
           05  USER-NAME             PIC X(30).
           05  USER-AGE              PIC 9(3).
           05  USER-SEX              PIC X(10).
           05  USER-DOB              PIC X(10).
           05  ACCOUNT-NUMBER        PIC 9(10).
           05  RAW-BALANCE           PIC 9(9).
           05  USER-PASSWORD         PIC X(30).
           05  PIN                   PIC X(4).

           05  LOAN-AMOUNT           PIC 9(9).
           05  LOAN-BALANCE          PIC 9(9).
           05  MONTHLY-PAYMENT       PIC 9(9).
           05  DUE-DATE              PIC X(10).
           05  LOAN-USER-JOB         PIC X(30).
       
       FD  TRANSACTION-FILE.
       01  TRANSACTION-RECORD.
           05  TRANSACTION-ACCOUNT-NUMBER PIC 9(10).
           05  TRANSACTION-DATE      PIC X(10).
           05  TRANSACTION-TIME      PIC X(8).
           05  TRANSACTION-TYPE      PIC X(8).
           05  TRANSACTION-AMOUNT    PIC 9(9).
           05  TRANSACTION-BALANCE   PIC 9(9).
       
       WORKING-STORAGE SECTION.
       01  REL-KEY                  PIC 9(3).
       01  LOAN-CHOICE              PIC 9.
       01  WS-LOAN-AMOUNT           PIC 9(9).
       01  WS-LOAN-AMOUNT-DISPLAY   PIC X(10).
       01  WS-LOAN-BALANCE          PIC 9(9).
       01  WS-LOAN-BALANCE-DISPLAY  PIC X(10).
       01  WS-MONTHLY-PAYMENT       PIC 9(9).
       01  WS-MONTHLY-PAYMENT-DISPLAY PIC X(10).
       01  WS-DUE-DATE              PIC X(10).
       01  WS-OCCUPATION            PIC X(20).
       01  WS-MONTHLY-INCOME        PIC 9(8)V99.
       01  WS-INCOME-THRESHOLD      PIC 9(8)V99 VALUE 15000.00.
       01  WS-FILE-STATUS           PIC XX.
       01  WS-USER-RECORD           PIC X(200). 
       01  WS-RELATIVE-KEY          PIC 9(10).
       01  WS-INDEX                 PIC 9(3) VALUE 1.
       01  WS-AGREE-PRIVACY         PIC X.
       01  WS-USER-NAME             PIC X(30).
       01  WS-USER-AGE              PIC 9(3).
       01  WS-USER-SEX              PIC X(10).
       01  WS-INTEGER-SEX           PIC 9 VALUE 0.
       01  WS-USER-DOB              PIC X(10).
       01  WS-VALID-DATE            PIC X VALUE 'N'.
       01  WS-ACCOUNT-NUMBER        PIC 9(10).
       01  WS-UNIQUE-ACCOUNT-NUMBER PIC X VALUE 'N'.
       01  WS-INPUT-ACCOUNT-NUMBER  PIC 9(10).
       01  WS-RAW-BALANCE           PIC 9(9).
       01  WS-ACCOUNT-BALANCE       PIC X(10).
       01  WS-USER-PASSWORD         PIC X(30).
       01  WS-PIN                   PIC X(4). 
       01  WS-REMAINING-LENGTH      PIC 9(3).  
       01  WS-CURRENT-DATE-DATA.
           05  WS-CURRENT-DATE.
               10  WS-CURRENT-YEAR         PIC 9(04).
               10  WS-CURRENT-MONTH        PIC 9(02).
               10  WS-CURRENT-DAY          PIC 9(02).
           05  WS-CURRENT-TIME.
               10  WS-CURRENT-HOURS        PIC 9(02).
               10  WS-CURRENT-MINUTE       PIC 9(02).
               10  WS-CURRENT-SECOND       PIC 9(02).
               10  WS-CURRENT-MILLISECONDS PIC 9(02).
           05  WS-DUE-DATE.
               10 WS-YEAR                 PIC 9(4).
               10 WS-MONTH                PIC 9(2).
               10 WS-DAY                  PIC 9(2).
       01  FORMATTED-DATE           PIC X(10).
       01  FORMATTED-TIME           PIC X(8).
       01  WS-RANDOM-NUMBER         PIC 9(9)V9(9).
       01  WS-SCALED-RANDOM         PIC 9(10).
       01  USER-CHOICE              PIC 9.
       01  WS-CONTINUE              PIC A VALUE 'Y'.
       01  CONFIRM-PIN              PIC X(4).
       01  USER-PIN                 PIC X(30).
       01  CHOICE                   PIC 9.
       01  LOGIN-SUCCESSFUL         PIC X VALUE 'N'.
       77  END-OF-FILE              PIC X VALUE 'N'.
       77  WS-TRANSACTION-TYPE      PIC X(30).
       77  WS-TRANSACTION-AMOUNT    PIC X(10).
       77  WS-INPUT-TRANSACTION-AMOUNT PIC 9(9).
       01  CURRENCY-CHOICE          PIC 99.
       01  SELECTED-RATE            PIC 9(2)V99.
       01  EMPTY-SLOT-FOUND         PIC A VALUE 'N'.
       01  WS-EXCHANGE-VARS.
           05  EXCHANGE-RESULT      PIC 9(9)V99.
       01 RAW-BALANCE-NO-ZERO PIC Z(9).
       01 WS-RAW-BALANCE-STRING PIC X(9).
       01  WS-TRANSACTION-AMOUNT-NO-ZERO PIC Z(9).
       01  WS-TRANSACTION-AMOUNT-STRING PIC X(9).
       01  WS-TRANSACTION-BALANCE-NO-ZERO PIC Z(9).
       01  WS-TRANSACTION-BALANCE-STRING PIC X(9).
       01  JUDITH-STRING   PIC X(10).
       01  WS-LOAN-BALANCE-NO-ZERO PIC Z(9).
       01  WS-LOAN-BALANCE-STRING PIC X(9).
       01  WS-LOAN-AMOUNT-NO-ZERO PIC Z(9).
       01 WS-LOAN-AMOUNT-STRING PIC X(9).
       01  WS-MONTHLY-PAYMENT-NO-ZERO PIC Z(9).
       01  WS-MONTHLY-PAYMENT-STRING PIC X(9).
       01  WS-INPUT-TRANSACTION-AMOUNT-STRING PIC X(10).
       PROCEDURE DIVISION.
       CLEAR-SCREEN.
           CALL "SYSTEM" USING "clear".
       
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
       
       CURRENT-DATE-PARA.
           MOVE FUNCTION CURRENT-DATE to WS-CURRENT-DATE-DATA

           MOVE WS-CURRENT-YEAR TO FORMATTED-DATE(1:4).     *> Year
           MOVE '-' TO FORMATTED-DATE(5:1).                   *> Separator
           MOVE WS-CURRENT-MONTH TO FORMATTED-DATE(6:2).     *> Month
           MOVE '-' TO FORMATTED-DATE(8:1).                   *> Separator
           MOVE WS-CURRENT-DAY TO FORMATTED-DATE(9:2).     *> Day

           MOVE WS-CURRENT-HOURS TO FORMATTED-TIME(1:2).     *> Hour
           MOVE ':' TO FORMATTED-TIME(3:1).                   *> Separator
           MOVE WS-CURRENT-MINUTE TO FORMATTED-TIME(4:2).     *> Minutes
           MOVE ':' TO FORMATTED-TIME(6:1).                   *> Separator
           MOVE WS-CURRENT-SECOND TO FORMATTED-TIME(7:2).     *> Seconds
           
           
       MAIN-MENU.
           PERFORM UNTIL WS-CONTINUE = 'N'
               PERFORM CLEAR-SCREEN
               DISPLAY "**********************************************"
               DISPLAY "|           FINNOVA BANKING SYSTEM           |"
               DISPLAY "**********************************************"
               DISPLAY "  "
               DISPLAY "----------------------------------------------"
               DISPLAY "|                   MAIN MENU                |"
               DISPLAY "|--------------------------------------------|"
               DISPLAY "| [1] LOG IN                                 |"
               DISPLAY "| [2] SIGN UP                                |"
               DISPLAY "| [3] ABOUT THE DEVELOPERS                   |"
               DISPLAY "| [4] EXIT                                   |"
               DISPLAY "----------------------------------------------"
               DISPLAY "  ENTER YOUR CHOICE: " WITH NO ADVANCING
               ACCEPT USER-CHOICE
               DISPLAY "|********************************************|"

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
                       "THANK YOU FOR USIFINNOVA. GOODBYE USER! :>"
                   WHEN OTHER
                       DISPLAY "INVALID CHOICE. PLEASE TRY AGAIN..."
               END-EVALUATE
           END-PERFORM.
           ACCEPT OMITTED 
           STOP RUN.
       LOG-IN.
           PERFORM CLEAR-SCREEN
           DISPLAY "**********************************************"
           DISPLAY "|          FINNOVA BANKING SYSTEM            |"
           DISPLAY "**********************************************"
           DISPLAY SPACE
           DISPLAY "----------------------------------------------"
           DISPLAY "|                    Log in                  |"
           DISPLAY "----------------------------------------------"
       
           MOVE 'N' TO LOGIN-SUCCESSFUL
           PERFORM UNTIL LOGIN-SUCCESSFUL = 'Y' OR END-OF-FILE = 'Y'
               PERFORM UNTIL WS-INPUT-ACCOUNT-NUMBER NOT = 0 
                   DISPLAY "  ENTER ACCOUNT NUMBER : " WITH NO ADVANCING
                   ACCEPT WS-INPUT-ACCOUNT-NUMBER
                   IF WS-INPUT-ACCOUNT-NUMBER = SPACES
                       DISPLAY 
                 "YOU MUST ENTER YOUR ACCOUNT NUMBER. PLEASE TRY AGAIN."
                       DISPLAY "PRESS ANY KEY TO CONTINUE..." 
                       WITH NO ADVANCING
                       ACCEPT OMITTED
                       PERFORM CLEAR-SCREEN
                   END-IF
               END-PERFORM
       
               PERFORM UNTIL WS-USER-PASSWORD NOT = SPACES
                   DISPLAY "  ENTER PASSWORD       : " WITH NO ADVANCING
                   ACCEPT WS-USER-PASSWORD
                   IF WS-USER-PASSWORD = SPACES
                       DISPLAY 
                       "YOU MUST ENTER A PASSWORD. PLEASE TRY AGAIN."
                       DISPLAY "PRESS ANY KEY TO CONTINUE..." 
                       WITH NO ADVANCING
                       ACCEPT OMITTED
                       PERFORM CLEAR-SCREEN
                   END-IF
               END-PERFORM
       
               PERFORM UNTIL USER-PIN NOT = SPACES
                   DISPLAY "  ENTER PIN            : " WITH NO ADVANCING
                   ACCEPT USER-PIN
                   IF USER-PIN = SPACES
                       DISPLAY "YOU MUST ENTER A PIN. PLEASE TRY AGAIN."
                       DISPLAY "PRESS ANY KEY TO CONTINUE..." 
                       WITH NO ADVANCING
                       ACCEPT OMITTED
                       PERFORM CLEAR-SCREEN
                   END-IF
               END-PERFORM
       
               INSPECT WS-USER-NAME REPLACING TRAILING SPACES BY SPACE
               INSPECT WS-USER-PASSWORD REPLACING TRAILING 
               SPACES BY SPACE
               INSPECT USER-PIN REPLACING TRAILING SPACES BY SPACE
       
               OPEN I-O USER-FILE
               MOVE 'N' TO END-OF-FILE
               MOVE 1 TO WS-RELATIVE-KEY
       
               PERFORM UNTIL END-OF-FILE = 'Y' OR LOGIN-SUCCESSFUL = 'Y'
                   READ USER-FILE INTO USER-RECORD 
                   KEY IS WS-RELATIVE-KEY
                       AT END
                           MOVE 'Y' TO END-OF-FILE
                       NOT AT END
                           IF WS-INPUT-ACCOUNT-NUMBER = 
                           ACCOUNT-NUMBER OF USER-RECORD 
                               AND WS-USER-PASSWORD = 
                               USER-PASSWORD OF USER-RECORD
                               AND USER-PIN = PIN OF USER-RECORD
                               DISPLAY "LOGIN SUCCESSFUL!"
                               MOVE ACCOUNT-NUMBER OF USER-RECORD 
                               TO WS-ACCOUNT-NUMBER
                               MOVE 'Y' TO LOGIN-SUCCESSFUL
                           END-IF
                   END-READ
                   ADD 1 TO WS-RELATIVE-KEY
               END-PERFORM
               CLOSE USER-FILE
           END-PERFORM.

           IF LOGIN-SUCCESSFUL = 'N'
               DISPLAY "INCORRECT USERNAME OR PASSWORD." 
               MOVE 0 TO WS-INPUT-ACCOUNT-NUMBER
               MOVE SPACES TO WS-USER-PASSWORD
               MOVE SPACES TO USER-PIN
               MOVE "N" TO LOGIN-SUCCESSFUL
               MOVE "N" TO END-OF-FILE
               DISPLAY "PRESS ANY KEY TO TRY AGAIN..." 
               WITH NO ADVANCING
               ACCEPT OMITTED
               PERFORM LOG-IN
           END-IF.
       
       CREATE-ACCOUNT.
           PERFORM CLEAR-SCREEN
           DISPLAY "***********************************************"
           DISPLAY "|           FINNOVA BANKING SYSTEM            |"
           DISPLAY "***********************************************"
           DISPLAY SPACE
           DISPLAY "-----------------------------------------------"
           DISPLAY "|                    SIGN UP                  |"
           DISPLAY "-----------------------------------------------"
           DISPLAY SPACE
           DISPLAY "  ENTER FULL NAME                 : " 
           WITH NO ADVANCING
           ACCEPT WS-USER-NAME
           PERFORM UNTIL WS-USER-NAME NOT = SPACES
               DISPLAY "Full name cannot be empty. Please try again."
               DISPLAY "  ENTER FULL NAME                 : " 
               WITH NO ADVANCING
               ACCEPT WS-USER-NAME
           END-PERFORM

           DISPLAY "  ENTER AGE                       : " 
           WITH NO ADVANCING
           ACCEPT WS-USER-AGE
           PERFORM UNTIL WS-USER-AGE > 0
               DISPLAY "AGE MUST BE GREATER THAN 0. PLEASE TRY AGAIN."
               DISPLAY "  ENTER AGE                       : " 
               WITH NO ADVANCING
               ACCEPT WS-USER-AGE
           END-PERFORM

           DISPLAY "  ENTER SEX ([1] Male | [2] Female): " 
           WITH NO ADVANCING
           ACCEPT WS-INTEGER-SEX
           PERFORM UNTIL WS-INTEGER-SEX = 1 OR WS-INTEGER-SEX = 2
               DISPLAY 
            "INVALID INPUT. PLEASE ENTER [1] FOR MALE OR [2] FOR FEMALE"
               DISPLAY "  ENTER SEX ([1] Male | [2] Female): " 
               WITH NO ADVANCING
               ACCEPT WS-INTEGER-SEX
           END-PERFORM

           IF WS-INTEGER-SEX = 1
               MOVE "MALE" TO WS-USER-SEX
           ELSE
               MOVE "FEMALE" TO WS-USER-SEX
           END-IF

           DISPLAY "  ENTER DATE OF BIRTH (YYYY-MM-DD): " 
           WITH NO ADVANCING
           ACCEPT WS-USER-DOB
           PERFORM UNTIL WS-VALID-DATE = 'Y'
               IF FUNCTION LENGTH(WS-USER-DOB) = 10
                  AND WS-USER-DOB(5:1) = '-'
                  AND WS-USER-DOB(8:1) = '-'
                  AND FUNCTION NUMVAL(WS-USER-DOB(1:4)) > 0
                  AND FUNCTION NUMVAL(WS-USER-DOB(6:2)) > 0
                  AND FUNCTION NUMVAL(WS-USER-DOB(6:2)) <= 12
                  AND FUNCTION NUMVAL(WS-USER-DOB(9:2)) > 0
                  AND FUNCTION NUMVAL(WS-USER-DOB(9:2)) <= 31
               THEN
                   MOVE WS-USER-DOB(1:4) TO WS-CURRENT-YEAR
                   MOVE WS-USER-DOB(6:2) TO WS-CURRENT-MONTH
                   MOVE WS-USER-DOB(9:2) TO WS-CURRENT-DAY
                   IF WS-CURRENT-MONTH = 2 AND WS-CURRENT-DAY > 29
                       DISPLAY "Invalid date format. Please try again."
                       DISPLAY "  ENTER DATE OF BIRTH (YYYY-MM-DD): " 
                       WITH NO ADVANCING
                       ACCEPT WS-USER-DOB
                   ELSE
                       MOVE 'Y' TO WS-VALID-DATE
                   END-IF
               ELSE
                   DISPLAY "Invalid date format. Please try again."
                   DISPLAY "  ENTER DATE OF BIRTH (YYYY-MM-DD): " 
                   WITH NO ADVANCING
                   ACCEPT WS-USER-DOB
               END-IF
           END-PERFORM

           DISPLAY "  CREATE A PERSONAL PASSWORD      : " 
           WITH NO ADVANCING
           ACCEPT WS-USER-PASSWORD
           PERFORM UNTIL WS-USER-PASSWORD NOT = SPACES
               DISPLAY "Password cannot be empty. Please try again."
               DISPLAY "  CREATE A PERSONAL PASSWORD      : " 
               WITH NO ADVANCING
               ACCEPT WS-USER-PASSWORD
           END-PERFORM

           DISPLAY "  CREATE A 4 DIGIT PIN            : " 
           WITH NO ADVANCING
           ACCEPT WS-PIN
           PERFORM UNTIL FUNCTION LENGTH(WS-PIN) = 4 AND 
                         WS-PIN NUMERIC AND 
                         WS-PIN NOT = SPACES
               IF WS-PIN = SPACES OR NOT WS-PIN NUMERIC
                   DISPLAY "PIN MUST BE NUMERIC. PLEASE TRY AGAIN."
               ELSE
                   DISPLAY "PIN MUST BE 4 DIGITS. PLEASE TRY AGAIN."
               END-IF
               DISPLAY "  CREATE A 4 DIGIT PIN            : " 
               WITH NO ADVANCING
               ACCEPT WS-PIN
           END-PERFORM

           DISPLAY "  CONFIRM YOUR PIN                : " 
           WITH NO ADVANCING
           ACCEPT CONFIRM-PIN
           PERFORM UNTIL WS-PIN = CONFIRM-PIN
               DISPLAY "PIN DOES NOT MATCH. PLEASE TRY AGAIN."
               DISPLAY "  CREATE A 4 DIGIT PIN            : " 
               WITH NO ADVANCING
               ACCEPT WS-PIN
               PERFORM UNTIL FUNCTION LENGTH(WS-PIN) = 4 AND 
                             WS-PIN NUMERIC AND 
                             WS-PIN NOT = SPACES
                   IF WS-PIN = SPACES OR NOT WS-PIN NUMERIC
                       DISPLAY "PIN MUST BE NUMERIC. PLEASE TRY AGAIN."
                   ELSE
                       DISPLAY "PIN MUST BE 4 DIGITS. PLEASE TRY AGAIN."
                   END-IF
                   DISPLAY "  CREATE A 4 DIGIT PIN            : " 
                   WITH NO ADVANCING
                   ACCEPT WS-PIN
               END-PERFORM
               DISPLAY "  CONFIRM YOUR PIN                : " 
               WITH NO ADVANCING
               ACCEPT CONFIRM-PIN
           END-PERFORM
           PERFORM GENERATE-ACCOUNT-NUMBER 

           DISPLAY "  ENTER INITIAL DEPOSIT AMOUNT    : " 
           WITH NO ADVANCING
           ACCEPT WS-RAW-BALANCE
           PERFORM UNTIL FUNCTION NUMVAL(WS-RAW-BALANCE) > 499
               IF WS-RAW-BALANCE = SPACES OR NOT WS-RAW-BALANCE NUMERIC
                   DISPLAY 
                   "INITIAL AMOUNT MUST BE NUMERIC. PLEASE TRY AGAIN."
               ELSE
                   DISPLAY "INITIAL AMOUNT MUST BE GREATER THAN 499.00"
               END-IF
               DISPLAY "  ENTER INITIAL DEPOSIT AMOUNT    : " 
               WITH NO ADVANCING 
               ACCEPT WS-RAW-BALANCE
           END-PERFORM

           PERFORM CLEAR-SCREEN

            DISPLAY "***********************************************"
           DISPLAY "|              PRIVACY POLICY                 |"
           DISPLAY "***********************************************"
           DISPLAY SPACE
           DISPLAY 
           "  By creating an account,"
           " you agree to the following privacy policy:"
           DISPLAY 
           "  1. Your personal information will be kept confidential."
           DISPLAY 
           "  2. Your data will be used to provide"
           " and improve our services."
           DISPLAY 
           "  3. We may share your information with third"
           " parties for service-related purposes."
           DISPLAY SPACE
           DISPLAY "Do you agree to the privacy policy? (Y/N): " 
           WITH NO ADVANCING
           ACCEPT WS-AGREE-PRIVACY
           PERFORM UNTIL WS-AGREE-PRIVACY = 'Y' 
           OR WS-AGREE-PRIVACY = 'N'
               DISPLAY "Invalid input. Please enter 'Y'"
               " for Yes or 'N' for No."
               DISPLAY "Do you agree to the privacy policy? (Y/N): " 
               WITH NO ADVANCING
               ACCEPT WS-AGREE-PRIVACY
           END-PERFORM

           IF WS-AGREE-PRIVACY = 'N'
               DISPLAY "You must agree to the privacy policy"
               " to create an account."
               DISPLAY "Account creation cancelled."
               PERFORM MAIN-MENU
           END-IF

           COMPUTE WS-RAW-BALANCE = WS-RAW-BALANCE * 100

           STRING WS-USER-NAME DELIMITED BY SIZE
                      WS-USER-AGE DELIMITED BY SIZE
                      WS-USER-SEX DELIMITED BY SIZE
                      WS-USER-DOB DELIMITED BY SIZE
                      WS-ACCOUNT-NUMBER DELIMITED BY SIZE
                      WS-RAW-BALANCE DELIMITED BY SIZE
                      WS-USER-PASSWORD DELIMITED BY SIZE
                      WS-PIN DELIMITED BY SIZE
                      ZEROES DELIMITED BY SIZE
                      ZEROES DELIMITED BY SIZE
                      ZEROES DELIMITED BY SIZE
                      SPACES DELIMITED BY SIZE
                      SPACES DELIMITED BY SIZE
                      INTO WS-USER-RECORD
                      WITH POINTER WS-INDEX

           COMPUTE WS-REMAINING-LENGTH = 200 - WS-INDEX + 1
           MOVE SPACES TO USER-RECORD (WS-INDEX:WS-REMAINING-LENGTH)

           OPEN I-O USER-FILE
           PERFORM FIND-NEXT-KEY
           COMPUTE REL-KEY = WS-RELATIVE-KEY
           MOVE WS-USER-RECORD TO USER-RECORD
           OPEN I-O USER-FILE
           WRITE USER-RECORD 
               INVALID KEY
                   DISPLAY "ERROR UNABLE TO CREATE ACCOUNT." 
                   "PLEASE CONTACT ADMINISTRATOR."
               NOT INVALID KEY
                   DISPLAY "YOUR ACCOUNT NUMBER IS: " WS-ACCOUNT-NUMBER
                   DISPLAY "ACCOUNT CREATED SUCCESSFULLY!"
                   DISPLAY "WELCOME FINNOVA."
           END-WRITE

           CLOSE USER-FILE

           MOVE SPACES TO WS-USER-NAME  
           MOVE SPACES TO WS-USER-PASSWORD  
           MOVE SPACES TO USER-PIN  

           ACCEPT OMITTED.
       
       FIND-NEXT-KEY.
           MOVE 1 TO WS-RELATIVE-KEY
           PERFORM UNTIL EMPTY-SLOT-FOUND = 'Y'
             READ USER-FILE INTO USER-RECORD
                  AT END
                       MOVE 'Y' TO EMPTY-SLOT-FOUND
                  NOT AT END
                       ADD 1 TO WS-RELATIVE-KEY
             END-READ
           END-PERFORM.
       GENERATE-ACCOUNT-NUMBER.
           PERFORM UNTIL WS-UNIQUE-ACCOUNT-NUMBER = 'Y'
               MOVE FUNCTION RANDOM TO WS-RANDOM-NUMBER
               COMPUTE WS-SCALED-RANDOM = 
                   WS-RANDOM-NUMBER * 900000000 + 1000000000
               MOVE FUNCTION NUMVAL-F(WS-SCALED-RANDOM) 
                   TO WS-ACCOUNT-NUMBER
               PERFORM CHECK-ACCOUNT-NUMBER
           END-PERFORM.
       CHECK-ACCOUNT-NUMBER.
           OPEN INPUT USER-FILE
           MOVE 'N' TO END-OF-FILE
           MOVE 'Y' TO WS-UNIQUE-ACCOUNT-NUMBER
           PERFORM UNTIL END-OF-FILE = 'Y'
               READ USER-FILE INTO USER-RECORD
                   AT END
                       MOVE 'Y' TO END-OF-FILE
                   NOT AT END
                       IF WS-ACCOUNT-NUMBER = 
                       ACCOUNT-NUMBER OF USER-RECORD
                           MOVE 'N' TO WS-UNIQUE-ACCOUNT-NUMBER
                           MOVE 'Y' TO END-OF-FILE
                       END-IF
               END-READ
           END-PERFORM
           CLOSE USER-FILE.
       DISPLAY-MENU.
           PERFORM UNTIL WS-CONTINUE NOT = 'Y'
               PERFORM CLEAR-SCREEN
               MOVE RAW-BALANCE OF USER-RECORD TO RAW-BALANCE-NO-ZERO
               MOVE RAW-BALANCE-NO-ZERO TO WS-RAW-BALANCE-STRING
               STRING WS-RAW-BALANCE-STRING(1:7) DELIMITED BY SIZE
                   '.' DELIMITED BY SIZE
                   WS-RAW-BALANCE-STRING(8:2) DELIMITED BY SIZE
                   INTO WS-ACCOUNT-BALANCE
               DISPLAY "**********************************************"
               DISPLAY "|          FINNOVA BANKING SYSTEM            |"
               DISPLAY "**********************************************"
               DISPLAY SPACE             
               DISPLAY "----------------------------------------------"
               DISPLAY "|                  ACCOUNT                   |"
               DISPLAY "----------------------------------------------"
               DISPLAY "  DATE           : " FORMATTED-DATE 
               DISPLAY "  LOGIN TIME     : " FORMATTED-TIME
               DISPLAY "  NAME           : " USER-NAME
               DISPLAY "  ACCOUNT NUMBER : " ACCOUNT-NUMBER OF 
               USER-RECORD
               DISPLAY "----------------------------------------------"
               DISPLAY "  BALANCE        : Php " WS-ACCOUNT-BALANCE
               DISPLAY "----------------------------------------------"
               DISPLAY "| [1] VIEW ACCOUNT DETAILS                   |"
               DISPLAY "| [2] DEPOSIT AMOUNT                         |"
               DISPLAY "| [3] WITHDRAW AMOUNT                        |"
               DISPLAY "| [4] LOAN                                   |"
               DISPLAY "| [5] EXCHANGE CURRENCY                      |"
               DISPLAY "| [6] TRANSACTION HISTORY                    |"
               DISPLAY "| [7] LOGOUT                                 |"
               DISPLAY "| [8] EXIT                                   |"
               DISPLAY "----------------------------------------------"
               DISPLAY "  ENTER YOUR CHOICE: " WITH NO ADVANCING
               ACCEPT CHOICE
               DISPLAY "|********************************************|"
               DISPLAY " "

               EVALUATE CHOICE
                   WHEN 1
                       PERFORM DISPLAY-ACCOUNT-DETAILS
                   WHEN 2
                       PERFORM DEPOSIT-AMOUNT
                   WHEN 3
                       PERFORM WITHDRAW-AMOUNT
                   WHEN 4
                       PERFORM LOAN
                   WHEN 5
                       PERFORM EXCHANGE-CURRENCY
                   WHEN 6
                       PERFORM TRANSACTION-HISTORY
                   WHEN 7 
                       PERFORM MAIN-MENU
                   WHEN 8
                       MOVE 'N' TO WS-CONTINUE
                   WHEN OTHER
                       DISPLAY "INVALID OPTION. PLEASE TRY AGAIN..."
               END-EVALUATE
           END-PERFORM.
           STOP RUN.
       ABOUT-DEVELOPERS.
           PERFORM CLEAR-SCREEN
           DISPLAY "**********************************************"
           DISPLAY "|                    ABOUT                   |"
           DISPLAY "**********************************************"
           DISPLAY "|                    DEVS:                   |"
           DISPLAY "|         Jermaine Razehl S. Agulto          |"         
           DISPLAY "|          Hanz Matthew A. Gagtan            |"
           DISPLAY "|           John Albert F. Olazo             |"
           DISPLAY "|           Joshua L. Serohijos              |"
           DISPLAY "**********************************************"
           DISPLAY "|                VERSION 1.0                 |"
           DISPLAY "|********************************************|"
           DISPLAY 
           "PRESS ANY KEY TO RETURN..." WITH NO ADVANCING
           ACCEPT OMITTED.

       LOAN.
           PERFORM UNTIL LOAN-CHOICE = 4
               PERFORM CLEAR-SCREEN
               DISPLAY "**********************************************"
               DISPLAY "|          FINNOVA BANKING SYSTEM            |"
               DISPLAY "**********************************************"
               DISPLAY SPACE
               DISPLAY "----------------------------------------------"
               DISPLAY "|                LOAN MANAGER                |"
               DISPLAY "|--------------------------------------------|"
               DISPLAY "| [1] VIEW LOAN DETAILS                      |"
               DISPLAY "| [2] APPLY FOR A LOAN                       |"  
               DISPLAY "| [3] LOAN PAYMENT                           |"
               DISPLAY "| [4] EXIT                                   |"
               DISPLAY "----------------------------------------------"
               DISPLAY "  ENTER YOUR CHOICE: " WITH NO ADVANCING  
               ACCEPT LOAN-CHOICE  
               DISPLAY "|********************************************|"
           
               EVALUATE LOAN-CHOICE 
                   WHEN 1
                        PERFORM VIEW-LOAN-DETAILS
                   WHEN 2
                        PERFORM APPLY-FOR-LOAN
                   WHEN 3
                        PERFORM MAKE-A-LOAN-PAYMENT
                   WHEN 4
                       PERFORM DISPLAY-MENU
                   WHEN OTHER
                       DISPLAY "INVALID OPTION. PLEASE TRY AGAIN..."
               END-EVALUATE
           END-PERFORM.
     
       VIEW-LOAN-DETAILS.
           PERFORM CLEAR-SCREEN
           OPEN I-O USER-FILE
           MOVE 'N' TO END-OF-FILE
           MOVE 1 TO WS-RELATIVE-KEY
           PERFORM UNTIL END-OF-FILE = 'Y'
               READ USER-FILE INTO USER-RECORD KEY IS WS-RELATIVE-KEY
                   AT END
                       MOVE 'Y' TO END-OF-FILE
                   NOT AT END
                       IF ACCOUNT-NUMBER OF USER-RECORD 
                       = WS-ACCOUNT-NUMBER
                           MOVE 'Y' TO END-OF-FILE
                       END-IF
               END-READ
               ADD 1 TO WS-RELATIVE-KEY
           END-PERFORM

           CLOSE USER-FILE
           
           IF LOAN-BALANCE OF USER-RECORD = 0
               MOVE "0.00" TO WS-LOAN-BALANCE-DISPLAY
           ELSE
               MOVE LOAN-BALANCE OF USER-RECORD 
               TO WS-LOAN-BALANCE-NO-ZERO
               MOVE WS-LOAN-BALANCE-NO-ZERO TO WS-LOAN-BALANCE-STRING
               STRING WS-LOAN-BALANCE-STRING(1:7) DELIMITED BY SIZE
                     '.' WS-LOAN-BALANCE-STRING(8:2) DELIMITED BY SIZE
                     INTO WS-LOAN-BALANCE-DISPLAY
           END-IF

           IF MONTHLY-PAYMENT OF USER-RECORD = 0
               MOVE "0.00" TO WS-MONTHLY-PAYMENT-DISPLAY
           ELSE
               MOVE MONTHLY-PAYMENT OF USER-RECORD 
               TO WS-MONTHLY-PAYMENT-NO-ZERO
               MOVE WS-MONTHLY-PAYMENT-NO-ZERO 
               TO WS-MONTHLY-PAYMENT-STRING
               STRING WS-MONTHLY-PAYMENT-STRING(1:7) DELIMITED BY SIZE
                       '.' WS-MONTHLY-PAYMENT-STRING(8:2)
                        DELIMITED BY SIZE
                       INTO WS-MONTHLY-PAYMENT-DISPLAY
           END-IF

           DISPLAY "**********************************************"
           DISPLAY "|          FINNOVA BANKING SYSTEM            |"
           DISPLAY "**********************************************"
           DISPLAY SPACE
           DISPLAY "----------------------------------------------"
           DISPLAY "|                LOAN DETAILS                |"
           DISPLAY "----------------------------------------------"
           DISPLAY "  REMAINING BALANCE: Php " WS-LOAN-BALANCE-DISPLAY
           DISPLAY "  MONTHLY PAYMENT  : Php " 
           WS-MONTHLY-PAYMENT-DISPLAY
           DISPLAY "  DUE-DATE         : " DUE-DATE OF USER-RECORD
           DISPLAY "|********************************************|"
           DISPLAY "PRESS ANY KEY TO RETURN..." WITH NO ADVANCING
           ACCEPT OMITTED.
       
       APPLY-FOR-LOAN.
           PERFORM CLEAR-SCREEN
           DISPLAY "**********************************************"
           DISPLAY "|          FINNOVA BANKING SYSTEM            |"
           DISPLAY "**********************************************"
           DISPLAY SPACE
           DISPLAY "----------------------------------------------"
           DISPLAY "|              LOAN APPLICATION              |"
           DISPLAY "----------------------------------------------"

           OPEN I-O USER-FILE
           MOVE 'N' TO END-OF-FILE
           MOVE 1 TO WS-RELATIVE-KEY
           PERFORM UNTIL END-OF-FILE = 'Y'
               READ USER-FILE INTO USER-RECORD KEY IS WS-RELATIVE-KEY
                   AT END
                       MOVE 'Y' TO END-OF-FILE
                   NOT AT END
                       IF ACCOUNT-NUMBER OF USER-RECORD = 
                       WS-ACCOUNT-NUMBER
                           IF LOAN-BALANCE OF USER-RECORD > 0
                               DISPLAY 
                               "YOU ALREADY HAVE AN EXISTING LOAN."
                               DISPLAY 
           "PLEASE PAY OFF YOUR CURRENT LOAN" 
           " BEFORE APPLYING FOR A NEW ONE."
                               CLOSE USER-FILE
                               DISPLAY "PRESS ANY KEY TO RETURN..." 
                               WITH NO ADVANCING
                               ACCEPT OMITTED
                               EXIT PARAGRAPH
                           END-IF
                       END-IF
               END-READ
               ADD 1 TO WS-RELATIVE-KEY
           END-PERFORM
           CLOSE USER-FILE

           DISPLAY "  ENTER YOUR OCCUPATION: " WITH NO ADVANCING
           ACCEPT WS-OCCUPATION
           DISPLAY "  ENTER YOUR MONTHLY INCOME: Php " WITH NO ADVANCING
           ACCEPT WS-MONTHLY-INCOME
           IF WS-MONTHLY-INCOME >= WS-INCOME-THRESHOLD
               DISPLAY "  ENTER LOAN AMOUNT: Php " WITH NO ADVANCING 
               ACCEPT LOAN-AMOUNT
               IF FUNCTION NUMVAL(LOAN-AMOUNT) > 0
                   COMPUTE WS-MONTHLY-PAYMENT = (LOAN-AMOUNT / 12) * 100
                   STRING WS-MONTHLY-PAYMENT(1:7) DELIMITED BY SIZE
                          '.' WS-MONTHLY-PAYMENT(8:2) DELIMITED BY SIZE
                          INTO WS-MONTHLY-PAYMENT-DISPLAY
                   COMPUTE WS-LOAN-BALANCE = (LOAN-AMOUNT) * 100
                   STRING WS-LOAN-BALANCE(1:7) DELIMITED BY SIZE
                             '.' WS-LOAN-BALANCE(8:2) DELIMITED BY SIZE
                             INTO WS-LOAN-BALANCE-DISPLAY
                   PERFORM CURRENT-DATE-PARA
                   MOVE WS-CURRENT-YEAR TO WS-YEAR
                   ADD 1 TO WS-CURRENT-MONTH GIVING WS-MONTH
                   IF WS-MONTH > 12
                       SUBTRACT 12 FROM WS-MONTH
                       ADD 1 TO WS-YEAR
                   END-IF
                   MOVE 15 TO WS-DAY
                   STRING WS-YEAR DELIMITED BY SIZE
                          '-' WS-MONTH DELIMITED BY SIZE
                          '-' WS-DAY DELIMITED BY SIZE
                          INTO JUDITH-STRING
                   DISPLAY SPACE
                   DISPLAY 
              "YOUR LOAN HAS BEEN APPROVED!"
                   DISPLAY
              "TOTAL LOAN AMOUNT     : Php " LOAN-AMOUNT
                   DISPLAY 
              "MONTHLY PAYMENT       : Php " WS-MONTHLY-PAYMENT-DISPLAY
                   DISPLAY
              "LOAN BALANCE          : Php " WS-LOAN-BALANCE-DISPLAY
                   DISPLAY
              "FIRST PAYMENT DUE DATE: " JUDITH-STRING
               ELSE 
                   DISPLAY "INVALID AMOUNT. TRY AGAIN"
               END-IF
           ELSE
               DISPLAY
              "SORRY, YOUR MONTHLY INCOME DOESN'T MEET THE"
              " MINIMUM REQUIREMENT."
           END-IF
           DISPLAY "|********************************************|"
           DISPLAY "PRESS ANY KEY TO RETURN..." WITH NO ADVANCING
           PERFORM TRANSACTION-UPDATE
           PERFORM UPDATE-USER-RECORD
           ACCEPT OMITTED.
       MAKE-A-LOAN-PAYMENT.
           PERFORM CLEAR-SCREEN
           MOVE LOAN-BALANCE OF USER-RECORD TO WS-LOAN-BALANCE
           MOVE LOAN-BALANCE OF USER-RECORD TO WS-LOAN-BALANCE-DISPLAY

           IF LOAN-BALANCE OF USER-RECORD = 0
               MOVE "0.00" TO WS-LOAN-BALANCE-DISPLAY
           ELSE
               MOVE LOAN-BALANCE OF USER-RECORD 
               TO WS-LOAN-BALANCE-NO-ZERO
               MOVE WS-LOAN-BALANCE TO WS-LOAN-BALANCE-NO-ZERO
               MOVE WS-LOAN-BALANCE-NO-ZERO TO WS-LOAN-BALANCE-STRING
               STRING WS-LOAN-BALANCE-STRING(1:7) DELIMITED BY SIZE
                     '.' WS-LOAN-BALANCE-STRING(8:2) DELIMITED BY SIZE
                     INTO WS-LOAN-BALANCE-DISPLAY
           END-IF
           DISPLAY "**********************************************"
           DISPLAY "|          FINNOVA BANKING SYSTEM            |"
           DISPLAY "**********************************************"
           DISPLAY SPACE
           DISPLAY "----------------------------------------------"
           DISPLAY "|               LOAN PAYMENT                 |"
           DISPLAY "----------------------------------------------"
           DISPLAY "  CURRENT LOAN BALANCE: Php " 
           WS-LOAN-BALANCE-DISPLAY  
           DISPLAY "  ENTER PAYMENT AMOUNT: Php " WITH NO ADVANCING 
           ACCEPT LOAN-AMOUNT   
           COMPUTE LOAN-AMOUNT = LOAN-AMOUNT * 100
           IF FUNCTION NUMVAL(LOAN-AMOUNT) > 0 
           AND FUNCTION NUMVAL(LOAN-AMOUNT) <= 
           FUNCTION NUMVAL(WS-LOAN-BALANCE)
               SUBTRACT FUNCTION NUMVAL(LOAN-AMOUNT) 
               FROM WS-LOAN-BALANCE
               COMPUTE WS-MONTHLY-PAYMENT = (WS-LOAN-BALANCE / 12) * 100
               DISPLAY SPACE
               DISPLAY "PAYMENT SUCCESSFUL."
           IF WS-LOAN-BALANCE = 0
               MOVE "0.00" TO WS-LOAN-BALANCE-DISPLAY
           ELSE           
               MOVE WS-LOAN-BALANCE TO WS-LOAN-BALANCE-NO-ZERO
               MOVE WS-LOAN-BALANCE-NO-ZERO TO WS-LOAN-BALANCE-STRING
               STRING WS-LOAN-BALANCE-STRING(1:7) DELIMITED BY SIZE
                     '.' WS-LOAN-BALANCE-STRING(8:2) DELIMITED BY SIZE
                     INTO WS-LOAN-BALANCE-DISPLAY
           END-IF
               DISPLAY "REMAINING BALANCE : Php " 
               WS-LOAN-BALANCE-DISPLAY 
           ELSE 
               IF FUNCTION NUMVAL(LOAN-AMOUNT) > 
               FUNCTION NUMVAL(WS-LOAN-BALANCE)
                   DISPLAY "PAYMENT EXCEEDS LOAN BALANCE. TRY AGAIN."
               ELSE
                   DISPLAY "INVALID PAYMENT AMOUNT. TRY AGAIN."
               END-IF
           END-IF
           DISPLAY "|********************************************|"
           PERFORM TRANSACTION-UPDATE
           PERFORM UPDATE-USER-RECORD
           DISPLAY "PRESS ANY KEY TO RETURN..." WITH NO ADVANCING
           ACCEPT OMITTED.
       DISPLAY-ACCOUNT-DETAILS.
           PERFORM CLEAR-SCREEN
           MOVE RAW-BALANCE OF USER-RECORD TO RAW-BALANCE-NO-ZERO
           MOVE RAW-BALANCE-NO-ZERO TO WS-RAW-BALANCE-STRING
           STRING WS-RAW-BALANCE-STRING(1:7) DELIMITED BY SIZE
               '.' DELIMITED BY SIZE
               WS-RAW-BALANCE-STRING(8:2) DELIMITED BY SIZE
               INTO WS-ACCOUNT-BALANCE
           DISPLAY "*********************************************8"
           DISPLAY "|          FINNOVA BANKING SYSTEM            |"
           DISPLAY "**********************************************"
           DISPLAY SPACE
           DISPLAY "----------------------------------------------"
           DISPLAY "|               ACCOUNT DETAILS              |"
           DISPLAY "----------------------------------------------"
           DISPLAY "  NAME           : " USER-NAME 
           DISPLAY "  ACCOUNT NUMBER : " ACCOUNT-NUMBER OF USER-RECORD
           DISPLAY "  DATE OF BIRTH  : " USER-DOB OF USER-RECORD
           DISPLAY "  SEX            : " USER-SEX OF USER-RECORD
           DISPLAY "  BALANCE        : Php " WS-ACCOUNT-BALANCE
           DISPLAY "|********************************************|"
           ACCEPT OMITTED.

       DEPOSIT-AMOUNT.
           MOVE 0 TO WS-INPUT-TRANSACTION-AMOUNT
           PERFORM CLEAR-SCREEN
           DISPLAY "**********************************************"
           DISPLAY "|          FINNOVA BANKING SYSTEM            |"
           DISPLAY "**********************************************"
           DISPLAY SPACE 
           DISPLAY "----------------------------------------------"
           DISPLAY "|                DEPOSIT AMOUNT              |"
           DISPLAY "----------------------------------------------"
           DISPLAY "  ENTER DEPOSIT AMOUNT: Php " WITH NO ADVANCING
           ACCEPT WS-INPUT-TRANSACTION-AMOUNT
           COMPUTE WS-INPUT-TRANSACTION-AMOUNT = 
           WS-INPUT-TRANSACTION-AMOUNT * 100
           ADD WS-INPUT-TRANSACTION-AMOUNT TO RAW-BALANCE OF USER-RECORD
           MOVE RAW-BALANCE OF USER-RECORD TO WS-RAW-BALANCE
           MOVE RAW-BALANCE OF USER-RECORD TO RAW-BALANCE-NO-ZERO
           MOVE RAW-BALANCE-NO-ZERO TO WS-RAW-BALANCE-STRING
           STRING WS-RAW-BALANCE-STRING(1:7) DELIMITED BY SIZE
               '.' DELIMITED BY SIZE
               WS-RAW-BALANCE-STRING(8:2) DELIMITED BY SIZE
               INTO WS-ACCOUNT-BALANCE
           DISPLAY "  TRANSACTION SUCCESSFUL!"
           DISPLAY "  UPDATED BALANCE: Php " WS-ACCOUNT-BALANCE
           DISPLAY "|*********************************************|"
           
           PERFORM UPDATE-USER-RECORD
           PERFORM TRANSACTION-UPDATE

           DISPLAY "PRESS ANY KEY TO RETURN..." 
           WITH NO ADVANCING
           ACCEPT OMITTED.

       WITHDRAW-AMOUNT.
           MOVE 0 TO WS-INPUT-TRANSACTION-AMOUNT
           PERFORM CLEAR-SCREEN
           DISPLAY "**********************************************"
           DISPLAY "|           FINNOVA BANKING SYSTEM           |"
           DISPLAY "**********************************************"
           DISPLAY SPACE
           DISPLAY "----------------------------------------------"
           DISPLAY "|               WITHDRAW AMOUNT              |"
           DISPLAY "----------------------------------------------"
           DISPLAY "ENTER AMOUNT TO WITHDRAW: " WITH NO ADVANCING
           ACCEPT WS-INPUT-TRANSACTION-AMOUNT

           IF WS-INPUT-TRANSACTION-AMOUNT > 
           FUNCTION NUMVAL(WS-ACCOUNT-BALANCE)
               DISPLAY "INSUFFICIENT BALANCE!"
           ELSE IF WS-INPUT-TRANSACTION-AMOUNT < 30000
               COMPUTE WS-INPUT-TRANSACTION-AMOUNT = 
               WS-INPUT-TRANSACTION-AMOUNT * 100
               SUBTRACT WS-INPUT-TRANSACTION-AMOUNT FROM 
               RAW-BALANCE OF USER-RECORD
               MOVE RAW-BALANCE OF USER-RECORD TO WS-RAW-BALANCE
               MOVE RAW-BALANCE OF USER-RECORD TO RAW-BALANCE-NO-ZERO
               MOVE RAW-BALANCE-NO-ZERO TO WS-RAW-BALANCE-STRING
               STRING WS-RAW-BALANCE-STRING(1:7) DELIMITED BY SIZE
                   '.' DELIMITED BY SIZE
                   WS-RAW-BALANCE-STRING(8:2) DELIMITED BY SIZE
                   INTO WS-ACCOUNT-BALANCE
               DISPLAY "****************************************"
               DISPLAY "        WITHDRAWAL SUCCESSFUL!"
               DISPLAY "Updated Balance: Php" WS-ACCOUNT-BALANCE
               DISPLAY "    (THANK YOU FOR BANKING WITH US!) "
               DISPLAY "****************************************"
           ELSE
               DISPLAY "*****************************************"
               DISPLAY "            WITHDRAWAL FAILED!"
               DISPLAY " YOU CAN ONLY WITHDRAW UP TO Php 30,000"
               DISPLAY "              TRY AGAIN..."
               DISPLAY "*****************************************"
           END-IF

           PERFORM UPDATE-USER-RECORD
           PERFORM TRANSACTION-UPDATE

           ACCEPT OMITTED.

       TRANSACTION-HISTORY.
           PERFORM CLEAR-SCREEN
           DISPLAY "|****************************************|"
           DISPLAY "|           TRANSACTION HISTORY          |"
           DISPLAY "|****************************************|"
           OPEN INPUT TRANSACTION-FILE
           MOVE 'N' TO END-OF-FILE
           PERFORM UNTIL END-OF-FILE = 'Y'
               READ TRANSACTION-FILE INTO TRANSACTION-RECORD
                   AT END
                       MOVE 'Y' TO END-OF-FILE
                   NOT AT END
                       IF TRANSACTION-ACCOUNT-NUMBER OF 
                       TRANSACTION-RECORD = 
                       ACCOUNT-NUMBER OF USER-RECORD
                           MOVE TRANSACTION-AMOUNT OF TRANSACTION-RECORD
                           TO WS-TRANSACTION-AMOUNT-NO-ZERO
                           MOVE WS-TRANSACTION-AMOUNT-NO-ZERO TO
                           WS-TRANSACTION-AMOUNT-STRING

                           STRING WS-TRANSACTION-AMOUNT-STRING(1:7) 
                           DELIMITED BY SIZE '.' 
                           WS-TRANSACTION-AMOUNT-STRING(8:2) 
                           INTO WS-TRANSACTION-AMOUNT

                           MOVE TRANSACTION-BALANCE 
                           OF TRANSACTION-RECORD
                           TO WS-TRANSACTION-BALANCE-NO-ZERO
                           MOVE WS-TRANSACTION-BALANCE-NO-ZERO TO
                           WS-TRANSACTION-BALANCE-STRING

                           STRING WS-TRANSACTION-BALANCE-STRING(1:7)
                           DELIMITED BY SIZE '.'
                           WS-TRANSACTION-BALANCE-STRING(8:2)
                           INTO WS-ACCOUNT-BALANCE

                           DISPLAY 
                           "|----------------------------------------|"
                           DISPLAY "  DATE   : " TRANSACTION-DATE
                               OF TRANSACTION-RECORD
                           DISPLAY "  TIME   : " TRANSACTION-TIME
                               OF TRANSACTION-RECORD
                           DISPLAY "  TYPE   : " TRANSACTION-TYPE
                               OF TRANSACTION-RECORD
                           DISPLAY "  AMOUNT : Php " 
                           WS-TRANSACTION-AMOUNT
                           DISPLAY "  BALANCE: Php " WS-ACCOUNT-BALANCE
                           DISPLAY 
                           "|----------------------------------------|"
                       END-IF
               END-READ
           END-PERFORM
           CLOSE TRANSACTION-FILE
           DISPLAY 
           "PRESS ANY KEY TO RETURN..." WITH NO ADVANCING
           ACCEPT OMITTED.
       
       TRANSACTION-UPDATE.
           MOVE SPACES TO TRANSACTION-RECORD
           MOVE 1 TO WS-INDEX

           IF CHOICE = 2 OR CHOICE = 3
               IF CHOICE = 2
                   MOVE "DEPOSIT" TO WS-TRANSACTION-TYPE
               ELSE
                   MOVE "WITHDRAW" TO WS-TRANSACTION-TYPE
               END-IF
               PERFORM CURRENT-DATE-PARA
               STRING ACCOUNT-NUMBER OF USER-RECORD DELIMITED BY SIZE
                       FORMATTED-DATE DELIMITED BY SIZE
                       FORMATTED-TIME DELIMITED BY SIZE
                       WS-TRANSACTION-TYPE DELIMITED BY SIZE
                       INTO TRANSACTION-RECORD
                       WITH POINTER WS-INDEX
               MOVE WS-INPUT-TRANSACTION-AMOUNT TO TRANSACTION-AMOUNT 
               OF TRANSACTION-RECORD
               MOVE WS-RAW-BALANCE TO TRANSACTION-BALANCE 
               OF TRANSACTION-RECORD
           ELSE IF CHOICE = 5
               MOVE "EXCHANGE" TO WS-TRANSACTION-TYPE
               PERFORM CURRENT-DATE-PARA
               STRING ACCOUNT-NUMBER OF USER-RECORD DELIMITED BY SIZE
                         FORMATTED-DATE DELIMITED BY SIZE
                         FORMATTED-TIME DELIMITED BY SIZE
                         WS-TRANSACTION-TYPE DELIMITED BY SIZE
                         INTO TRANSACTION-RECORD
                         WITH POINTER WS-INDEX
               MOVE WS-INPUT-TRANSACTION-AMOUNT TO TRANSACTION-AMOUNT 
               OF TRANSACTION-RECORD
               MOVE WS-RAW-BALANCE TO TRANSACTION-BALANCE 
               OF TRANSACTION-RECORD
           ELSE IF CHOICE = 4
               IF LOAN-CHOICE = 2 
                   MOVE "LOAN" TO WS-TRANSACTION-TYPE
               ELSE 
                   MOVE "PAYMENT" TO WS-TRANSACTION-TYPE
               END-IF
               PERFORM CURRENT-DATE-PARA
               COMPUTE LOAN-AMOUNT = LOAN-AMOUNT * 100
               STRING ACCOUNT-NUMBER OF USER-RECORD DELIMITED BY SIZE
                         FORMATTED-DATE DELIMITED BY SIZE
                         FORMATTED-TIME DELIMITED BY SIZE
                         WS-TRANSACTION-TYPE DELIMITED BY SIZE
                         INTO TRANSACTION-RECORD
                         WITH POINTER WS-INDEX
               MOVE LOAN-AMOUNT TO TRANSACTION-AMOUNT 
               OF TRANSACTION-RECORD
               MOVE WS-LOAN-BALANCE TO TRANSACTION-BALANCE
               OF TRANSACTION-RECORD
           END-IF.
            DISPLAY TRANSACTION-RECORD
           COMPUTE WS-REMAINING-LENGTH = 300 - WS-INDEX + 1
           MOVE SPACES
           TO TRANSACTION-RECORD (WS-INDEX:WS-REMAINING-LENGTH)


           OPEN EXTEND TRANSACTION-FILE
           WRITE TRANSACTION-RECORD
           CLOSE TRANSACTION-FILE.

       UPDATE-USER-RECORD.
           OPEN I-O USER-FILE
           IF WS-FILE-STATUS NOT = "00"
               DISPLAY "ERROR OPENING USER FILE."
               STOP RUN
           END-IF

           MOVE 'N' TO END-OF-FILE
           MOVE 1 TO WS-RELATIVE-KEY
           
           MOVE WS-CURRENT-YEAR TO WS-YEAR
                   ADD 1 TO WS-CURRENT-MONTH GIVING WS-MONTH
                   IF WS-MONTH > 12
                       SUBTRACT 12 FROM WS-MONTH
                       ADD 1 TO WS-YEAR
                   END-IF
                   MOVE 15 TO WS-DAY
                   STRING WS-YEAR DELIMITED BY SIZE
                          '-' WS-MONTH DELIMITED BY SIZE
                          '-' WS-DAY DELIMITED BY SIZE
                          INTO JUDITH-STRING

           PERFORM UNTIL END-OF-FILE = 'Y'
               READ USER-FILE INTO USER-RECORD KEY IS WS-RELATIVE-KEY
                   INVALID KEY
                       MOVE 'Y' TO END-OF-FILE
                   NOT INVALID KEY
                       IF WS-ACCOUNT-NUMBER = 
                       ACCOUNT-NUMBER OF USER-RECORD
                           IF CHOICE NOT = 4
                               MOVE WS-RAW-BALANCE 
                               TO RAW-BALANCE OF USER-RECORD
                           ELSE 
                               IF LOAN-CHOICE = 2
                                    MOVE JUDITH-STRING
                                    TO DUE-DATE OF USER-RECORD
                                   MOVE WS-OCCUPATION 
                                   TO LOAN-USER-JOB OF USER-RECORD
                               END-IF
                               MOVE WS-MONTHLY-PAYMENT
                               TO MONTHLY-PAYMENT OF USER-RECORD
                               MOVE WS-LOAN-AMOUNT 
                               TO LOAN-AMOUNT OF USER-RECORD
                               MOVE WS-LOAN-BALANCE 
                               TO LOAN-BALANCE OF USER-RECORD
                           END-IF
                           REWRITE USER-RECORD
                           IF WS-FILE-STATUS NOT = "00"
                               DISPLAY "ERROR REWRITING USER RECORD."
                               STOP RUN
                           END-IF
                           MOVE 'Y' TO END-OF-FILE
                       END-IF
               END-READ
               ADD 1 TO WS-RELATIVE-KEY
           END-PERFORM

           CLOSE USER-FILE
           IF WS-FILE-STATUS NOT = "00"
               DISPLAY "ERROR CLOSING USER FILE."
               STOP RUN
           END-IF.

       EXCHANGE-CURRENCY.
           MOVE 0 TO WS-INPUT-TRANSACTION-AMOUNT
           MOVE 0 TO EXCHANGE-RESULT
           MOVE 0 TO WS-RAW-BALANCE
           MOVE SPACES TO WS-ACCOUNT-BALANCE
           MOVE 0 TO CURRENCY-CHOICE
           PERFORM CLEAR-SCREEN
           DISPLAY "**********************************************"
           DISPLAY "|          FINNOVA BANKING SYSTEM            |"
           DISPLAY "**********************************************"
           DISPLAY "----------------------------------------------"
           DISPLAY "|             CURRENCY EXCHANGE              |"
           DISPLAY "|--------------------------------------------|"
           DISPLAY "| [1] USD to PHP                             |"
           DISPLAY "| [2] EUR to PHP                             |"
           DISPLAY "| [3] GBP to PHP                             |"
           DISPLAY "| [4] INR to PHP                             |"
           DISPLAY "| [5] AUD to PHP                             |"
           DISPLAY "| [6] CAD to PHP                             |"
           DISPLAY "| [7] SGD to PHP                             |"
           DISPLAY "| [8] CHF to PHP                             |"
           DISPLAY "| [9] MYR to PHP                             |"
           DISPLAY "| [10] JPY to PHP                            |"
           DISPLAY "| [11] RETURN                                |"
           DISPLAY "----------------------------------------------"
           DISPLAY "  ENTER YOUR CHOICE: " WITH NO ADVANCING
           ACCEPT CURRENCY-CHOICE
           EVALUATE CURRENCY-CHOICE
               WHEN 1 
                   MOVE 58.31 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (USD): " 
                   WITH NO ADVANCING
               WHEN 2 
                   MOVE 61.20 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (EUR): " 
                   WITH NO ADVANCING
               WHEN 3 
                   MOVE 72.70 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (GBP): " 
                   WITH NO ADVANCING
               WHEN 4 
                   MOVE 0.68 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (INR): " 
                   WITH NO ADVANCING
               WHEN 5 
                   MOVE 38.61 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (AUD): " 
                   WITH NO ADVANCING
               WHEN 6 
                   MOVE 40.69 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (CAD): " 
                   WITH NO ADVANCING
               WHEN 7 
                   MOVE 43.32 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (SGD): " 
                   WITH NO ADVANCING
               WHEN 8 
                   MOVE 64.37 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (CHF): " 
                   WITH NO ADVANCING
               WHEN 9 
                   MOVE 13.32 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (MYR): " 
                   WITH NO ADVANCING
               WHEN 10 
                   MOVE 0.37 TO SELECTED-RATE
                   DISPLAY "  ENTER AMOUNT TO EXCHANGE (JPY): " 
                   WITH NO ADVANCING
               WHEN 11
                   PERFORM DISPLAY-MENU
               WHEN OTHER
                   DISPLAY "INVALID OPTION. PLEASE TRY AGAIN..."
           END-EVALUATE.
           
           ACCEPT WS-INPUT-TRANSACTION-AMOUNT
           
           COMPUTE EXCHANGE-RESULT = 
               FUNCTION NUMVAL(WS-INPUT-TRANSACTION-AMOUNT) 
               * SELECTED-RATE

           COMPUTE EXCHANGE-RESULT = EXCHANGE-RESULT * 100

           ADD EXCHANGE-RESULT TO RAW-BALANCE OF USER-RECORD
           MOVE EXCHANGE-RESULT TO WS-INPUT-TRANSACTION-AMOUNT

           COMPUTE EXCHANGE-RESULT = EXCHANGE-RESULT / 100

           MOVE RAW-BALANCE OF USER-RECORD TO WS-RAW-BALANCE
           STRING WS-RAW-BALANCE(1:7) DELIMITED BY SIZE
                  '.' WS-RAW-BALANCE(8:2) DELIMITED BY SIZE
                  INTO WS-ACCOUNT-BALANCE
           
           DISPLAY "  EXCHANGE RESULT: Php " EXCHANGE-RESULT
           DISPLAY "  UPDATED BALANCE: Php " WS-ACCOUNT-BALANCE

           PERFORM TRANSACTION-UPDATE
           PERFORM UPDATE-USER-RECORD
           
           DISPLAY "PRESS ANY KEY TO RETURN..."
           ACCEPT OMITTED.

      