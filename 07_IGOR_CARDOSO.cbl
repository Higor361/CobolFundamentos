
      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 07_IGOR_CARDOSO.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT OPTIONAL FICH ASSIGN "INQUERITO.TXT"
           ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD FICH.
       01 REGISTO.
           05 FILIAL            PIC X(20).
           05 VENDAS           PIC 9(6)V99.

       WORKING-STORAGE SECTION.
       01 TABELAS.
           05 VFILIAL           PIC X(3)  OCCURS 3 TIMES.
           05 VVENDAS           PIC 9     OCCURS 3 TIMES.
       77 INDICE                PIC 9(2).
       77 LINHA                 PIC 9(2).
       77 OPCAO                 PIC 9.
           88 VALIDAR-OPCAO VALUES 1 THRU 5.
       77  WRK-FILIAL           PIC X(3).
       77  WRK-VENDAS           PIC 9(6)V99.
       77  WRK-SOMA             PIC 9(6)V99.
       77  WRK-MEDIA            PIC 9(6)V99.
       77  SAIDA-MEDIA          PIC ZZ9,99.
       SCREEN SECTION.
       01 CLS BLANK SCREEN.
       01 LAYOUT.
           05 COL 1 VALUE "Empresa Vende Tudo, S.A."            LINE 1.
           05 COL 1 VALUE "Recolha do total das vendas" &
             "realizadas nas suas 3 filiais em 2024."           LINE 2.
           05 COL 1 VALUE "MENU"                                LINE 3.
           05 COL 1 VALUE "--------------------------------" &
           "-----------------------------------"   LINE 4.
           05 COL 1 VALUE "VENDAS POR FILIAL "                  LINE 5.
           05 COL 1 VALUE "VOLUME DE VENDAS "                   LINE 6.
           05 COL 1 VALUE "1-RECOLHA DE DADOS"                  LINE 7.
           05 COL 1 VALUE "2-VENDAS POR FILIAL "                LINE 8.
           05 COL 1 VALUE "3-TOTAL DE VENDAS "                  LINE 9.
           05 COL 1 VALUE "4-ESCREVER NO FICHEIRO DE TEXTO"    LINE 10.
           05 COL 1 VALUE "5-SAIR"                             LINE 11.
           05 COL 1 VALUE "[ ] DIGITE A SUA OPCAO"             LINE 12.

       01 LISTAGEM.
           05 COL 1 VALUE "EMPRESA              VENDAS"        LINE 3.
           05 COL 1 VALUE "---------------------------------"  LINE 4.

       PROCEDURE DIVISION.
       PARA-INICIAL.
           PERFORM PARA-INICIO THRU PARA-FIM UNTIL OPCAO=5.
       FIM.
           STOP RUN.
       PARA-INICIO.
           DISPLAY CLS.
           DISPLAY LAYOUT.
           PERFORM WITH TEST AFTER UNTIL VALIDAR-OPCAO
                ACCEPT OPCAO AT 1202
                IF(NOT VALIDAR-OPCAO) THEN
                  DISPLAY "OPCAO INVALIDA!" AT 1601
                  FOREGROUND-COLOR 4
                  HIGHLIGHT
               ELSE
                   DISPLAY "  " ERASE EOL AT 1601
             END-IF
           END-PERFORM.
           EVALUATE OPCAO
               WHEN 1
                  PERFORM RECOLHA-DADOS
               WHEN 2
                  PERFORM MOSTRAR-VENDAS
               WHEN 3
                  PERFORM CALCULAR-TOTAL
               WHEN 4
                  PERFORM GUARDAR-FICHEIRO
               WHEN 5
                  MOVE 5 TO OPCAO
           END-EVALUATE.
             RECOLHA-DADOS.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 3
               DISPLAY "Digite o nome da filial " LINE 10 COL 02
               ACCEPT WRK-FILIAL LINE 10 COL 30
               MOVE WRK-FILIAL TO VFILIAL(INDICE)
               DISPLAY "Digite o valor das vendas " LINE 11 COL 02
               ACCEPT WRK-VENDAS LINE 11 COL 30
               MOVE WRK-VENDAS TO VVENDAS(INDICE)
           END-PERFORM.

       MOSTRAR-VENDAS.
           DISPLAY CLS
           DISPLAY LISTAGEM
           MOVE 15 TO LINHA
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 3
               DISPLAY VFILIAL(INDICE) AT LINE LINHA COL 1
               MOVE VVENDAS(INDICE) TO WRK-VENDAS
               DISPLAY WRK-VENDAS AT LINE LINHA COL 20
               ADD 1 TO LINHA
           END-PERFORM.
           ACCEPT OPCAO AT 2002.

       CALCULAR-TOTAL.
           MOVE ZERO TO WRK-SOMA
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 3
               ADD VVENDAS(INDICE) TO WRK-SOMA
           END-PERFORM
           COMPUTE WRK-MEDIA = WRK-SOMA / 3
           MOVE WRK-MEDIA TO SAIDA-MEDIA
           DISPLAY "Total de vendas: " LINE 15 COL 02
           DISPLAY WRK-SOMA LINE 15 COL 20
           DISPLAY "Media de vendas: " LINE 16 COL 02
           DISPLAY SAIDA-MEDIA LINE 16 COL 20.
           ACCEPT OPCAO AT 2002.



       GUARDAR-FICHEIRO.
           OPEN OUTPUT FICH
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 3
               MOVE VFILIAL(INDICE) TO FILIAL
               MOVE VVENDAS(INDICE) TO VENDAS
               WRITE REGISTO
           END-PERFORM
           CLOSE FICH
           ACCEPT OPCAO AT 2002.

       PARA-FIM.
           EXIT.

       END PROGRAM 07_IGOR_CARDOSO.
