      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T02.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 IDADE                PIC 9(02).
           88 VALIDAR-IDADE VALUES 18 THRU 67.
       77 ANTIGUIDADE          PIC 9(02).
           88 VALIDAR-ANTIGUIDADE VALUES 0 THRU 49.
       77 FILHOS               PIC 9(02).
           88 VALIDA-FILHOS VALUES 0 THRU 15.
       77 BONUS                PIC 9(04)V9(02).
       77 SAIDA-BONUS          PIC Z,ZZ9.99.
       77 TEMP                 PIC X(02).
       77 REPETIR              PIC A.
           88 VALIDAR-REPETIR VALUES "s","S","n","N".
       77 DIF-IDADE-18         PIC 9(02).
       SCREEN SECTION.
       01 LIMPAR-ECRAN BLANK SCREEN.

       PROCEDURE DIVISION.
       INICIO.
           MOVE 0 TO BONUS.
           DISPLAY LIMPAR-ECRAN.
           DISPLAY "CALCULO DO BONUS DE NATAL" FOREGROUND-COLOR 2
           HIGHLIGHT AT 0101.
       LER-IDADE.
           DISPLAY "DIGITE A IDADE:" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0301.
           ACCEPT TEMP AT 0316.
           DISPLAY " " ERASE EOL AT 0320.
           MOVE FUNCTION NUMVAL(TEMP) TO IDADE.
           IF NOT VALIDAR-IDADE THEN
               DISPLAY "A IDADE NAO E VALIDA." FOREGROUND-COLOR 4
               HIGHLIGHT AT 0320
               GO LER-IDADE
           END-IF.
       LER-ANTIGUIDADE.
           DISPLAY "DIGITE A ANTIGUIDADE:" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0501.
           ACCEPT TEMP AT 0522.
           DISPLAY " " ERASE EOL AT 0525.
           MOVE FUNCTION NUMVAL(TEMP) TO ANTIGUIDADE.
           COMPUTE DIF-IDADE-18=IDADE - 18.
           IF NOT VALIDAR-ANTIGUIDADE OR ANTIGUIDADE > DIF-IDADE-18 THEN
               DISPLAY "ANTIGUIDADE INVALIDA." FOREGROUND-COLOR 4
               HIGHLIGHT AT 0525
               GO LER-ANTIGUIDADE
           END-IF.
       LER-FILHOS.
           DISPLAY "DIGITE O NUMERO DE FILHOS:" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0701.
           ACCEPT TEMP AT 0727.
           DISPLAY " " ERASE EOL AT 0731.
           MOVE FUNCTION NUMVAL(TEMP) TO FILHOS.
           IF NOT VALIDA-FILHOS THEN
               DISPLAY "NUMERO DE FILHOS INVALIDO." FOREGROUND-COLOR 4
               HIGHLIGHT AT 0731
               GO LER-FILHOS
           END-IF.
       CALCULO.
           IF (IDADE>45) THEN
               COMPUTE BONUS=(IDADE - 45) * 5
           END-IF.
           IF (ANTIGUIDADE<=10) THEN
               COMPUTE BONUS=BONUS+(ANTIGUIDADE * 10)
           ELSE
               COMPUTE BONUS=BONUS + (ANTIGUIDADE - 10) * 20 + 100
           END-IF.
           IF (FILHOS<=3) THEN
               COMPUTE BONUS=BONUS+(FILHOS * 25)
           ELSE
               COMPUTE BONUS=BONUS + 75
           END-IF.
       RESULTADOS.
           MOVE BONUS TO SAIDA-BONUS.
           DISPLAY FUNCTION CONCATENATE("O BONUS DE NATAL E ",
           SAIDA-BONUS) AT 0901 FOREGROUND-COLOR 2 HIGHLIGHT.
       LER-REPETIR.
           DISPLAY "DIGITE S PARA CONTINUAR OU N PARA TERMINAR:"
           AT 1101 FOREGROUND-COLOR 2.
           ACCEPT REPETIR AT 1144.
           DISPLAY " " ERASE EOL AT 1146.
           IF NOT VALIDAR-REPETIR THEN
               DISPLAY "OPCAO INVALIDA!" AT 1146 FOREGROUND-COLOR
               4 HIGHLIGHT
               GO LER-REPETIR
           ELSE
               IF(REPETIR="S" OR REPETIR="s") THEN
                   GO INICIO
               END-IF
           END-IF.
           STOP RUN.
       END PROGRAM 0807_T02.
