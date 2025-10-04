      ******************************************************************
      *
      *
      *
      *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T02.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 IDADE                           PIC 9(02).
           88 VALIDAR-IDADE VALUES 18 THRU 67.
       77 ANTIGUIDADE                     PIC 9(02).
           88 VALIDAR-ANTIGUIDADE VALUES 0 THRU 49.
       77 FILHOS                          PIC 9(02).
           88 VALIDA-FILHOS VALUES 0 THRU 15.
       77 BONUS                           PIC 9(04)V9(02).
       77 SAIDA-BONUS                     PIC Z,ZZ9.99.
       77 TEMP                            PIC X(02).

       PROCEDURE DIVISION.
       INICIO.
           DISPLAY "CALCULO DE BONUS DE NATAL" FOREGROUND-COLOR 2
           HIGHLIGHT AT 0101.
       LER-IDADE.
           DISPLAY "DIGITE A IDADE:" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0301.
           ACCEPT TEMP AT 0316.
           DISPLAY "" ERASE EOL AT 0320.
           MOVE FUNCTION NUMVAL (TEMP) TO IDADE.
           IF NOT VALIDAR-IDADE THEN
               DISPLAY "A IDADE NAO E VALIDA" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0320
               GO LER-IDADE
           END-IF.
       LER-ANTIGUIDADE.
            STOP RUN.
       END PROGRAM 0807_T02.
