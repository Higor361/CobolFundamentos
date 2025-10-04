      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ALUNOS.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       01 TABELAS.
           05 NUMERO-DO-ALUNO         PIC 9(04) OCCURS 5 TIMES.
           05 NOME-DO-ALUNO           PIC X(30) OCCURS 5 TIMES.
           05 NOTA-DO-ALUNO           PIC 9(02) OCCURS 5 TIMES.
       77 INDICE                      PIC 9.
       77 OPCAO                       PIC 9.
            88 VALIDAR-OPCAO          VALUES 1 THRU 5.
       77 LINHA                       PIC 9(02).
       SCREEN SECTION.
       01 CLS BLANK SCREEN.
       01 LAYOUT.
            05 COL 1 VALUE "GESTAO DE ALUNOS"            LINE 1.
            05 COL 1 VALUE "1-RECOLHA DE NOTAS"          LINE 3.
            05 COL 1 VALUE "2-LISTAGEM DAS NOTAS"        LINE 4.
            05 COL 1 VALUE "3-LISTAGEM DE APROVADOS"     LINE 5.
            05 COL 1 VALUE "4-LISTAGEM DE REPROVADOS"    LINE 6.
            05 COL 1 VALUE "5-SAIR"                      LINE 7.
            05 COL 1 VALUE "[ ] DIGITE A SUA OPCAO"      LINE 9.
       01 LISTAGEM.
            05 COL 1 VALUE "LISTAGEM DE ALUNOS"          LINE 1.
            05 COL 1 VALUE "NUMERO  NOME                         NOTA "
            LINE 3.
            05 COL 1 VALUE "------------------------------------------"
            LINE 4.
       PROCEDURE DIVISION.
       INICIO.
           DISPLAY CLS.
           DISPLAY LAYOUT.
       ESCOLHA.
           ACCEPT OPCAO AT 0902.
           IF (NOT VALIDAR-OPCAO) THEN
               DISPLAY "OPCAO INVALIDA!!!"               AT 1101
               GO ESCOLHA
           ELSE
               DISPLAY " " ERASE EOL                     AT 1101
           END-IF.
           EVALUATE OPCAO
               WHEN 1
                   PERFORM RECOLHA
               WHEN 2
                   PERFORM LISTAGEM-GERAL
               WHEN 3
                   PERFORM APROVADOS
               WHEN 4
                   PERFORM REPROVADOS
               WHEN OTHER
                  STOP RUN
           END-EVALUATE.
       RECOLHA.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           MOVE 5 TO LINHA.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 5
               ACCEPT NUMERO-DO-ALUNO(INDICE) LINE LINHA POSITION 2
               ACCEPT NOME-DO-ALUNO(INDICE) LINE LINHA POSITION 8
               PROMPT
               ACCEPT NOTA-DO-ALUNO(INDICE) LINE LINHA POSITION 40
               ADD 1 TO LINHA
           END-PERFORM.
           GO INICIO.

       LISTAGEM-GERAL.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           MOVE 5 TO LINHA.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 5
               DISPLAY NUMERO-DO-ALUNO(INDICE) LINE LINHA POSITION 2
               DISPLAY NOME-DO-ALUNO(INDICE) LINE LINHA POSITION 8
               DISPLAY NOTA-DO-ALUNO(INDICE) LINE LINHA POSITION 40
               ADD 1 TO LINHA
           END-PERFORM.
           ACCEPT OMITTED LINE LINHA POSITION 1.
           GO INICIO.

       APROVADOS.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           MOVE 5 TO LINHA.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 5
               IF NOTA-DO-ALUNO(INDICE) >= 10 THEN
                 DISPLAY NUMERO-DO-ALUNO(INDICE) LINE LINHA POSITION 2
                 DISPLAY NOME-DO-ALUNO(INDICE) LINE LINHA POSITION 8
                 DISPLAY NOTA-DO-ALUNO(INDICE) LINE LINHA POSITION 40
                 ADD 1 TO LINHA
               END-IF
           END-PERFORM.
           ACCEPT OMITTED LINE LINHA POSITION 1.
           GO INICIO.

       REPROVADOS.
            DISPLAY CLS.
           DISPLAY LISTAGEM.
           MOVE 5 TO LINHA.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 5
               IF NOTA-DO-ALUNO(INDICE) < 10 THEN
                 DISPLAY NUMERO-DO-ALUNO(INDICE) LINE LINHA POSITION 2
                 DISPLAY NOME-DO-ALUNO(INDICE) LINE LINHA POSITION 8
                 DISPLAY NOTA-DO-ALUNO(INDICE) LINE LINHA POSITION 40
                 ADD 1 TO LINHA
               END-IF
           END-PERFORM.
           ACCEPT OMITTED LINE LINHA POSITION 1.
           GO INICIO.
       END PROGRAM ALUNOS.
