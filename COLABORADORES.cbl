      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. COLABORADORES.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       01 TABELAS.
           05 NUM-DE-FUNCIONARIOS     PIC 9(02) OCCURS 10 TIMES.
           05 NOME-DE-FUNCIONARIOS    PIC X(30) OCCURS 10 TIMES.
           05 NOTA-DE-FUNCIONARIOS    PIC 9(02) OCCURS 10 TIMES.
       77 INDICE                      PIC 9.
       77 OPCAO                       PIC 9.
           88 VALIDAR-OPCAO           VALUES 1 THRU 10.
       77 LINHA                       PIC 9(2).

       SCREEN SECTION.
       01 CLS BLANK SCREEN.
       01 LAYOUT.
           05 COL 1 VALUE "GESTÃO "



       PROCEDURE DIVISION.
       INICIO.
           DISPLAY CLS.
           DISPLAY LAYOUT.

       MAIN-PROCEDURE.
            DISPLAY "Hello world"
            STOP RUN.
       END PROGRAM COLABORADORES.
