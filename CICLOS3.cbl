      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CICLOS3.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 NUMERO               PIC 9(02).
       77 SOMA                 PIC 9(03).
       77 TEMP                 PIC X(02).
       77 SAIDA                PIC ZZ9.
       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           PERFORM 5 TIMES
               DISPLAY "DIGITE UM NUMERO:" AT 0301
               ACCEPT TEMP AT 0318 PROMPT
               MOVE FUNCTION NUMVAL(TEMP) TO NUMERO
               ADD NUMERO TO SOMA
           END-PERFORM.
           MOVE SOMA TO SAIDA.
           DISPLAY FUNCTION CONCATENATE("A SOMA E ",SOMA) AT 0501.
           STOP RUN.
       END PROGRAM CICLOS3.
