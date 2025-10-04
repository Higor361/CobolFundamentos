      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_P02.

       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 A PIC 9(2).
       77 B PIC 9(2).
       77 TEMP PIC 9(2).
       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
            DISPLAY "DIGITE O VALOR DE A:" AT 0101.
            ACCEPT A                       AT 0121.
            DISPLAY "DIGITE O VALOR DE B:" AT 0301.
            ACCEPT B                       AT 0321.
       TROCA.
            MOVE A TO TEMP.
            MOVE B TO A.
            MOVE TEMP TO B.
       SAIDA.
           DISPLAY FUNCTION CONCATENATE ("O VALOR DE A E:",A,
           "/ O VALOR DE B E :",B)         AT 0501.
           ACCEPT OMITTED AT 0701.
            STOP RUN.
       END PROGRAM 0807_P02.
