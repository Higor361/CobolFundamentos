      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0808_T01.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT OPTIONAL FICH ASSIGN "INQUERITO.TXT"
           ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD FICH.
       01 REGISTO.
           05 NOME                 PIC X(20).
           05 DEPARTAMENTO         PIC X(3).
           05 GRAU                 PIC 9.
       WORKING-STORAGE SECTION.
       01 TABELAS.
           05 VNOME                PIC X(20) OCCURS 10 TIMES.
           05 VDEPARTAMENTO        PIC X(3)  OCCURS 10 TIMES.
           05 VGRAU                PIC 9     OCCURS 10 TIMES.
       77 INDICE                   PIC 9(2).
       77 LINHA                    PIC 9(2).
       77 OPCAO                    PIC 9.
           88 VALIDAR-OPCAO VALUES 1 THRU 8.
       77 WRK-DEPARTAMENTO         PIC X(3).
       77 WRK-MAIS-ALTA            PIC 9.
       77 WRK-MAIS-BAIXA           PIC 9.
       77 WRK-SOMA                 PIC 99.
       77 WRK-MEDIA                PIC 9V99.
       77 SAIDA-MEDIA              PIC 9.99.
       SCREEN SECTION.
       01 CLS BLANK SCREEN.
       01 LAYOUT.
           05 COL 1 VALUE "INDUSTRIA DO PORCO, S.A."           LINE 1.
           05 COL 1 VALUE "INQUERITO DE SATISFACAO " &
           "(servicos de contabilidade)"                       LINE 2.
           05 COL 1 VALUE "--------------------------------" &
           "-----------------------------------"   LINE 3.
           05 COL 1 VALUE "MENU"                               LINE 4.
           05 COL 1 VALUE "--------------------------------" &
           "-----------------------------------"   LINE 5.
           05 COL 1 VALUE "1-RECOLHA DE DADOS"                 LINE 6.
           05 COL 1 VALUE "2-LISTAGEM DE FUNCIONARIOS " &
           "POR DEPARTAMENTO"                                  LINE 7.
           05 COL 1 VALUE "3-LISTAGEM DE FUNCIONARIOS QUE " &
           "ATRIBUIRAM A NOTA MAIS ALTA"                       LINE 8.
           05 COL 1 VALUE "4-LISTAGEM DE FUNCIONARIOS QUE " &
           "ATRIBUIRAM A NOTA MAIS BAIXA"                      LINE 9.
           05 COL 1 VALUE "5-MEDIA GLOBAL DE SATISFACAO " &
           "OBTIDA"                                            LINE 10.
           05 COL 1 VALUE "6-LER DO FICHEIRO DE TEXTO"         LINE 11.
           05 COL 1 VALUE "7-ESCREVER NO FICHEIRO DE TEXTO"    LINE 12.
           05 COL 1 VALUE "8-SAIR"                             LINE 13.
           05 COL 1 VALUE "[ ] DIGITE A SUA OPCAO"             LINE 14.
       01 LISTAGEM.
           05 COL 1 VALUE "NOME                DEP NOTA"       LINE 3.
           05 COL 1 VALUE "----------------------------"       LINE 4.
       PROCEDURE DIVISION.
       PARA-INICIAL.
           PERFORM PARA-INICIO THRU PARA-FIM UNTIL OPCAO=8.
       FIM.
           STOP RUN.
       PARA-INICIO.
           DISPLAY CLS.
           DISPLAY LAYOUT.
           PERFORM WITH TEST AFTER UNTIL VALIDAR-OPCAO
               ACCEPT OPCAO AT 1402
               IF(NOT VALIDAR-OPCAO) THEN
                   DISPLAY "OPCAO INVALIDA!" AT 1601 FOREGROUND-COLOR 4
                   HIGHLIGHT
               ELSE
                   DISPLAY " " ERASE EOL AT 1601
               END-IF
           END-PERFORM.
           EVALUATE OPCAO
               WHEN 1
                   PERFORM RECOLHA
               WHEN 2
                   PERFORM LISTAGEM-DEPARTAMENTO
               WHEN 3
                   PERFORM MAIS-ALTA
               WHEN 4
                   PERFORM MAIS-BAIXA
               WHEN 5
                   PERFORM MEDIA
               WHEN 6
                   PERFORM LER-FICHEIRO
               WHEN 7
                   PERFORM GUARDAR-FICHEIRO
           END-EVALUATE.
       PARA-FIM.
           EXIT.
       RECOLHA.
           DISPLAY CLS.
           DISPLAY "RECOLHA DE INQUERITOS" AT 0101 FOREGROUND-COLOR 2
           HIGHLIGHT.
           DISPLAY LISTAGEM.
           MOVE 5 TO LINHA.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               ACCEPT VNOME(INDICE) LINE LINHA  COL 1 PROMPT
               ACCEPT VDEPARTAMENTO(INDICE) LINE LINHA  COL 22 PROMPT
               PERFORM WITH TEST AFTER UNTIL VGRAU(INDICE)>0 AND
                   VGRAU(INDICE)<6
                   ACCEPT VGRAU(INDICE) LINE LINHA  COL 26
                   IF (VGRAU(INDICE)<0 OR VGRAU(INDICE)>5) THEN
                       DISPLAY "GRAU INVALIDO!!!" FOREGROUND-COLOR 4
                       HIGHLIGHT LINE LINHA COL 28
                   ELSE
                       DISPLAY " " ERASE EOL LINE LINHA COL 28
                   END-IF
               END-PERFORM
               ADD 1 TO LINHA
           END-PERFORM.
           DISPLAY "RECOLHA EFETUADA. ENTER PARA CONTINUAR." LINE LINHA
           COL 1.
           ACCEPT OMITTED LINE LINHA COL 40.
       LISTAGEM-DEPARTAMENTO.
           DISPLAY CLS.
           DISPLAY "DIGITE O DEPARTAMENTO A LISTAR:" AT 0101.
           ACCEPT WRK-DEPARTAMENTO AT 0132.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           DISPLAY FUNCTION CONCATENATE("DEPARTAMENTO:",
           WRK-DEPARTAMENTO) AT 0101.
           MOVE 5 TO LINHA.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               IF(VDEPARTAMENTO(INDICE)=WRK-DEPARTAMENTO) THEN
                   DISPLAY VNOME(INDICE) LINE LINHA COL 1
                   DISPLAY VDEPARTAMENTO(INDICE) LINE LINHA COL 22
                   DISPLAY VGRAU(INDICE) LINE LINHA COL 28
                   ADD 1 TO LINHA
               END-IF
           END-PERFORM.
           DISPLAY "FIM DA LISTAGEM. ENTER PARA CONTINUAR." LINE LINHA
           COL 1.
           ACCEPT OMITTED LINE LINHA COL 40.
       MAIS-ALTA.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           DISPLAY "LISTAGEM COM NOTA MAIS ALTA:" AT 0101.
           MOVE 5 TO LINHA.

           MOVE 0 TO WRK-MAIS-ALTA.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               IF(VGRAU(INDICE)>WRK-MAIS-ALTA) THEN
                   MOVE VGRAU(INDICE) TO WRK-MAIS-ALTA
               END-IF
           END-PERFORM.

           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               IF(VGRAU(INDICE)=WRK-MAIS-ALTA) THEN
                   DISPLAY VNOME(INDICE) LINE LINHA COL 1
                   DISPLAY VDEPARTAMENTO(INDICE) LINE LINHA COL 22
                   DISPLAY VGRAU(INDICE) LINE LINHA COL 28
                   ADD 1 TO LINHA
               END-IF
           END-PERFORM.
           DISPLAY "FIM DA LISTAGEM. ENTER PARA CONTINUAR." LINE LINHA
           COL 1.
           ACCEPT OMITTED LINE LINHA COL 40.
       MAIS-BAIXA.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           DISPLAY "LISTAGEM COM NOTA MAIS BAIXA:" AT 0101.
           MOVE 5 TO LINHA.

           MOVE 6 TO WRK-MAIS-BAIXA.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               IF(VGRAU(INDICE)<WRK-MAIS-BAIXA) THEN
                   MOVE VGRAU(INDICE) TO WRK-MAIS-BAIXA
               END-IF
           END-PERFORM.

           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               IF(VGRAU(INDICE)=WRK-MAIS-BAIXA) THEN
                   DISPLAY VNOME(INDICE) LINE LINHA COL 1
                   DISPLAY VDEPARTAMENTO(INDICE) LINE LINHA COL 22
                   DISPLAY VGRAU(INDICE) LINE LINHA COL 28
                   ADD 1 TO LINHA
               END-IF
           END-PERFORM.
           DISPLAY "FIM DA LISTAGEM. ENTER PARA CONTINUAR." LINE LINHA
           COL 1.
           ACCEPT OMITTED LINE LINHA COL 40.
       MEDIA.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           DISPLAY "MEDIA DE SATISFACAO OBTIDA:" AT 0101.
           MOVE 0 TO WRK-SOMA.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               ADD VGRAU(INDICE) TO WRK-SOMA
           END-PERFORM.
           COMPUTE WRK-MEDIA=(WRK-SOMA/10).
           MOVE WRK-MEDIA TO SAIDA-MEDIA.
           DISPLAY FUNCTION CONCATENATE("A MEDIA E: ",SAIDA-MEDIA)
           AT 0301.
           DISPLAY "ENTER PARA CONTINUAR." AT 0501.
           ACCEPT OMITTED AT 0522.
       LER-FICHEIRO.
           DISPLAY CLS.
           DISPLAY "LER DADOS" AT 0101.
           OPEN INPUT FICH.
           MOVE 1 TO INDICE.
           PERFORM UNTIL REGISTO=HIGH-VALUES
               READ FICH
                  AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF(NOT REGISTO=HIGH-VALUES) THEN
                   MOVE NOME TO VNOME(INDICE)
                   MOVE DEPARTAMENTO TO VDEPARTAMENTO(INDICE)
                   MOVE GRAU TO VGRAU(INDICE)
                   ADD 1 TO INDICE
                  END-IF
                 END-PERFORM.
             CLOSE FICH.
             DISPLAY "ENTER PARA CONTINUAR." AT 0501.
             ACCEPT OMITTED AT 0522.

       GUARDAR-FICHEIRO.
           DISPLAY CLS.
           DISPLAY "GUARDAR/EXPORTAR DADOS"  AT 0101.
           OPEN OUTPUT FICH.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               MOVE VNOME(INDICE) TO NOME
               MOVE VDEPARTAMENTO(INDICE) TO DEPARTAMENTO
               MOVE VGRAU(INDICE) TO GRAU
               WRITE REGISTO
           END-PERFORM.
           CLOSE FICH.
           DISPLAY "OPERACAO EFETUADA. ENTER PARA CONTINUAR." AT 0501.
           ACCEPT OMITTED AT 0541.
       END PROGRAM 0808_T01.
