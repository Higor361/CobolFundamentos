      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_ARRAY.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       01 TABELAS.
           05 VNUMERO      PIC 9(02) OCCURS 5 TIMES.
           05 VNOME        PIC X(30) OCCURS 5 TIMES.
       77 OPCAO           PIC 9.
           88 VALIDAR-OPCAO VALUES 1 THRU 4.
       77 INDICE           PIC 9.
       77 LINHA            PIC 9(02).
       77 NUMERO-ALUNO     PIC 9.
           88 VALIDAR-NUMERO-ALUNO VALUES 1 THRU 5.
       SCREEN SECTION.
       01 LIMPAR-ECRAN          BLANK SCREEN.

       01 MENU.
           05 COL 1 VALUE "REGISTRO DE ALUNOS" FOREGROUND-COLOR 2
           HIGHLIGHT LINE 01.

           05 COL 1 VALUE "LISTAR OS ALUNOS (ASCEDENTES)"
           FOREGROUND-COLOR 2 HIGHLIGHT LINE 01.

           05 COL 1 VALUE "RDESCENDENTES" FOREGROUND-COLOR 2
           HIGHLIGHT LINE 01.

           05 COL 1 VALUE "LISTAR OS ALUNOS DESCENDENTES"
           FOREGROUND-COLOR 2 HIGHLIGHT LINE 01.

           05 COL 1 VALUE "REGISTRO DE ALUNOS" FOREGROUND-COLOR 2
           HIGHLIGHT LINE 01.
       PROCEDURE DIVISION.
       CARREGA-ARRAY.

           MOVE 1 TO VNUMERO(1).
           MOVE "HENRIQUE" TO VNOME(1).

           MOVE 2 TO VNUMERO(2).
           MOVE "IGOR" TO VNOME(2).

           MOVE 3 TO VNUMERO(3).
           MOVE "JANICE" TO VNOME(3).

           MOVE 4 TO VNUMERO(4).
           MOVE "FERNANDA" TO VNOME(4).

           MOVE 5 TO VNUMERO(5).
           MOVE "GISELE" TO VNOME(5).
       INICIO.
           DISPLAY LIMPAR-ECRAN.
           DISPLAY MENU.
       VALIDAROPCAO.
           ACCEPT OPCAO AT 1102.
           IF NOT VALIDAR-OPCAO THEN
               DISPLAY"OPCAO INVALIDA" FOREGROUND-COLOR 4 HIGHLIGHT
               AT 1302
               GO VALIDAROPCAO
           ELSE
               DISPLAY " " ERASE EOL AT 1301

           END-IF.

      *VERIFICAR A OPCAO
           EVALUATE OPCAO
               WHEN 1
               GO LISTAR-ALUNO-ASCENDENTE
               WHEN 2
                   GO LISTAR-ALUNO-DESCENDENTE
               WHEN 3
                   GO PESQUISAR
               WHEN 4
                   STOP RUN
           END-EVALUATE.
       LISTAR-ALUNO-ASCEDENTE.
           DISPLAY LIMPAR-ECRAN.
           DISPLAY "LISTAGEM DOS MELHORES ALUNOS"
           FOREGROUND-COLOR 2 HIGHLIGHT AT 0101.

           DISPLAY "NUMERO NOME" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0301.
           DISPLAY "----------------------------------------"
           FOREGROUND-COLOR 3 HIGHLIGHT AT 0401.
            MOVE 5 TO LINHA.
            PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE >5
            DISPLAY VNUMERO(INDICE) LINE LINHA POSITION 3
            DISPLAY VNOME(INDICE) LINE LINHA POSITION 8
            ADD 1 TO LINHA
           END-PERFORM.
            DISPLAY "PRESSIONE ENTER PARA CONTINUAR." LINE LINHA
            POSITION 1.
            ACCEPT OMITTED LINE LINHA POSITION 32.
            GO INICIO.
       PESQUISAR.
           DISPLAY LIMPAR-ECRAN.
           DISPLAY "PESQUISAR ALUNO:" FOREGROUND-COLOR 2
           HIGHLIGHT  AT 0101.
           DISPLAY "DIGITE O NUMERO DO ALUNO:" FOREGROUND-COLOR 4
           HIGHLIGHT AT 0327
           GO LER-ALUNO
           ELSE
               DISPLAY " " ERASE EOL AT 0327
           END-IF.
               PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE >5
               IF (VNUMERO(INDICE)=NUMERO-ALUNO) THEN
                   DISPLAY FUNCTION CONCATENATE ("NOME:", VNOME(INDICE))
                   FOREGROUND-COLOR 3 HIGHLIGHT AT0501
                   END-IF
                   END-PERFORM.
                       DISPLAY "ENTER PARA CONTINUAR." AT 0701.
                       ACCEPT OMITTED AT 0722.
                       GO INICIO.

       END PROGRAM 0807_ARRAY.
