      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. YOUR-PROGRAM-NAME.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 NUMERO1    PIC 9(2).
       77 NUMERO2 PIC 9(2).
       77 SOMA PIC 9(3).
       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
            DISPLAY "DIGITE O 1. NUMERO:"AT 0101.
            ACCEPT NUMERO1               AT 0120.
            DISPLAY "DIGITE O 2. NUMERO:"AT 0101.
            ACCEPT NUMERO2          AT 0120.
            ADD NUMERO1, NUMERO2 TO SOMA.
            DISPLAY SOMA  AT 0501.
            STOP RUN.
       END PROGRAM YOUR-PROGRAM-NAME.
