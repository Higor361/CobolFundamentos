      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CICLOS4.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 CONTADOR             PIC S9(02).
       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           PERFORM VARYING CONTADOR FROM 19 BY -2 UNTIL CONTADOR < 0
               DISPLAY CONTADOR
           END-PERFORM.
           STOP RUN.
       END PROGRAM CICLOS4.
