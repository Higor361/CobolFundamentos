      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. AGUIAR.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT OPTIONAL FISH ASSIGN "DADOS.TXT"
           ORGANIZATION IS LINE SEQUENTIAL.
       DATA DIVISION.
       FILE SECTION.
       FD FISH.
       01 REGISTO.
           05 NOME                 PIC X(30).
           05 CONTATO              PIC X(20).
           05 EMAIL                PIC X(50).
           05 MATRICULA            PIC X(06).
           05 MARCA                PIC X(10).
           05 MODELO               PIC X(15).
           05 ANO-FABRICACAO       PIC 9(4).
           05 QUILOMETRAGEM        PIC 9(6).
           05 VALOR-VENDA          PIC 9(8)V99.
           05 DATA-VENDA           PIC X(10).
       WORKING-STORAGE SECTION.
       77 OPCAO                    PIC 9 VALUE ZERO.
           88 VALIDAR-OPCAO VALUES 0 THRU 9.
       77 CONFIRMA                 PIC X VALUE SPACE.
           88 VALIDAR-CONFIRMA VALUES "S","s","N","n".
       77 LINHA                    PIC 9(2) VALUE ZERO.
       77 PAGINA                   PIC 9(2) VALUE ZERO.
       77 REGISTOS-PAGINA          PIC 9(2) VALUE ZERO.
       77 TIPO-DE-CARRO            PIC 9 VALUE ZERO.
           88 VALIDAR-TIPO-DE-CARRO      VALUES  1 THRU 3.
       77 IVA                     PIC 9(8)V99 VALUE ZERO.
       77 TOTAL-GERAL             PIC 9(10)V99 VALUE ZERO.
       77 TOTAL-MARCA             PIC 9(10)V99 VALUE ZERO.
       77 CONTADOR-MARCA          PIC 9(4) VALUE ZERO.
       77 MAIOR-VENDA             PIC 9(8)V99 VALUE ZERO.
       77 MATRICULA-MAIOR         PIC X(6) VALUE SPACES.
       77 MARCA-PESQUISA          PIC X(10) VALUE SPACES.
       77 WS-VALOR-FORMATADO      PIC ZZZ.ZZZ.ZZ9,99.
       SCREEN SECTION.
       01 CLS BLANK SCREEN.
       01 MENU.
           05 COL 1 VALUE "SISTEMA DE REGISTRO DE VEICULOS"   LINE 1.
           05 COL 1 VALUE "1-NOVO REGISTRO"                   LINE 3.
           05 COL 1 VALUE "2-PESQUISA POR MATRICULA"          LINE 4.
           05 COL 1 VALUE "3-MOSTRAR TODAS AS VIATURAS"       LINE 5.
           05 COL 1 VALUE "4-MOSTRAR VIATURAS POR MARCA"      LINE 6.
           05 COL 1 VALUE "5-LISTAGEM COM IVA(23%)"           LINE 7.
           05 COL 1 VALUE "6-VIATURAS ANTES DE 2019"          LINE 8.
           05 COL 1 VALUE "7-CONTAGEM POR MARCA"              LINE 9.
           05 COL 1 VALUE "8-TOTAIS POR MARCA"                LINE 10.
           05 COL 1 VALUE "9-MAIOR VENDA"                     LINE 11.
           05 COL 1 VALUE "0-SAIR"                            LINE 12.
           05 COL 1 VALUE "[ ] DIGITE A SUA OPCAO"            LINE 14.
       01 LISTAGEM.
           05 COL 1 VALUE "LISTAGEM DE VEICULOS"          LINE 1.
           05 COL 1 VALUE "MATRICULA  MARCA      MODELO    ANO   VALOR    DATA"
                                                           LINE 3.
           05 COL 1 VALUE "----------------------------------------" &
                         "-------------------------"        LINE 4.


       PROCEDURE DIVISION.
       MAIN SECTION.
       PARAGRAFO-INICIAL.
           PERFORM PARAGRAFO-INICIO THRU PARAGRAFO-FIM UNTIL OPCAO=0.
           STOP RUN.

       PARAGRAFO-INICIO.
           DISPLAY CLS.
           DISPLAY MENU.
           PERFORM WITH TEST AFTER UNTIL VALIDAR-OPCAO
               ACCEPT OPCAO AT 1302
               IF(NOT VALIDAR-OPCAO) THEN
                   DISPLAY "Erro: Opção inválida" FOREGROUND-COLOR 4
                   HIGHLIGHT AT 1502
               ELSE
                   DISPLAY " " ERASE EOL AT 1502
               END-IF
           END-PERFORM.
           EVALUATE OPCAO
               WHEN 1
                   PERFORM REGISTAR
               WHEN 2
                   PERFORM PESQUISAR-MATRICULA
               WHEN 3
                   PERFORM LISTAR-TODAS
               WHEN 4
                   PERFORM LISTAR-POR-MARCA
               WHEN 5
                   PERFORM LISTAR-COM-IVA
               WHEN 6
                   PERFORM LISTAR-ANTES-2019
               WHEN 7
                   PERFORM CONTAGEM-POR-MARCA
               WHEN 8
                   PERFORM TOTAIS-POR-MARCA
               WHEN 9
                   PERFORM MAIOR-VENDA
           END-EVALUATE.
       PARAGRAFO-FIM.
           EXIT.
       REGISTAR.
           DISPLAY CLS.
        DISPLAY "REGISTRAR VEICULO"                            AT 0101.
           DISPLAY "NOME DO CLIENTE:"                         AT 0301.
           ACCEPT NOME                                       AT 0316.
           DISPLAY "CONTATO:"                                AT 0501.
           ACCEPT CONTATO                                    AT 0510.
           DISPLAY "EMAIL:"                                  AT 0701.
           ACCEPT EMAIL                                      AT 0708.
           DISPLAY "MATRICULA:"                              AT 0901.
           ACCEPT MATRICULA                                  AT 0911.
           DISPLAY "MARCA:"                                  AT 1101.
           ACCEPT MARCA                                      AT 1108.
           DISPLAY "MODELO:"                                 AT 1301.
           ACCEPT MODELO                                     AT 1309.
           DISPLAY "ANO DE FABRICACAO:"                      AT 1501.
           ACCEPT ANO-FABRICACAO                             AT 1518.
           DISPLAY "QUILOMETRAGEM:"                          AT 1701.
           ACCEPT QUILOMETRAGEM                              AT 1715.
           DISPLAY "VALOR DE VENDA:"                         AT 1901.
           ACCEPT VALOR-VENDA                                AT 1915.
           DISPLAY "DATA DA VENDA (DD/MM/AAAA):"            AT 2101.
           ACCEPT DATA-VENDA                                 AT 2124.
           DISPLAY "CONFIRMA OS DADOS? (S/N):"               AT 1501.
           PERFORM WITH TEST AFTER UNTIL VALIDAR-CONFIRMA
               ACCEPT CONFIRMA AT 1326
               IF(NOT VALIDAR-CONFIRMA) THEN
                   DISPLAY "Erro: Opção inválida (S/N)" FOREGROUND-COLOR 4
                   HIGHLIGHT AT 1602
               ELSE
                   DISPLAY " " ERASE EOL AT 1602
               END-IF
           END-PERFORM.
           IF(CONFIRMA="S" OR CONFIRMA="s") THEN
               OPEN EXTEND FISH
               WRITE REGISTO
               CLOSE FISH
               DISPLAY "REGISTO INSERIDO. ENTER PARA CONTINUAR" AT 1501
               ACCEPT OMITTED AT 1601
           END-IF.
       PESQUISAR-MATRICULA.
           DISPLAY CLS.
           DISPLAY "PESQUISA POR MATRICULA"       AT 0101.
           DISPLAY "DIGITE A MATRICULA:"          AT 0301.
           ACCEPT MATRICULA                       AT 0319.
           MOVE 5 TO LINHA.
           DISPLAY LISTAGEM.
           OPEN INPUT FISH.
           PERFORM UNTIL REGISTO=HIGH-VALUES
               READ FISH
                   AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF(NOT REGISTO=HIGH-VALUES AND MATRICULA = MATRICULA OF
                   REGISTO) THEN
                   PERFORM MOSTRAR-VEICULO
               END-IF
           END-PERFORM.
           CLOSE FISH.
           ADD 2 TO LINHA.
           DISPLAY "PRESSIONE ENTER PARA CONTINUAR" LINE LINHA
           POSITION 1.
           ACCEPT OMITTED LINE LINHA POSITION 40.
       LISTAR-TODAS.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           MOVE 5 TO LINHA.
           OPEN INPUT FISH.
           PERFORM UNTIL REGISTO=HIGH-VALUES
               READ FISH
                   AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF(NOT REGISTO=HIGH-VALUES) THEN
                   PERFORM MOSTRAR-VEICULO
               END-IF
           END-PERFORM.
           CLOSE FISH.
           ADD 2 TO LINHA.
           DISPLAY "PRESSIONE ENTER PARA CONTINUAR" LINE LINHA
           POSITION 1.
           ACCEPT OMITTED AT LINE LINHA POSITION 40.

       LISTAR-POR-MARCA.
           DISPLAY CLS.
           DISPLAY "LISTAGEM POR MARCA"                   AT 0101.
           DISPLAY "DIGITE A MARCA:"                      AT 0301.
           ACCEPT MARCA-PESQUISA                          AT 0315.
           MOVE 5 TO LINHA.
           DISPLAY LISTAGEM.
           OPEN INPUT FISH.
           PERFORM UNTIL REGISTO=HIGH-VALUES
               READ FISH
                   AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF(NOT REGISTO=HIGH-VALUES AND
                  MARCA OF REGISTO = MARCA-PESQUISA) THEN
                   PERFORM MOSTRAR-VEICULO
               END-IF
           END-PERFORM.
           CLOSE FISH.
           ADD 2 TO LINHA.
           DISPLAY "PRESSIONE ENTER PARA CONTINUAR" LINE LINHA
           POSITION 1.
           ACCEPT OMITTED  LINE LINHA POSITION 40.

       LISTAR-COM-IVA.
           DISPLAY CLS.
           DISPLAY "LISTAGEM COM IVA (23%)"                 AT 0101.
           MOVE 5 TO LINHA.
           MOVE 0 TO TOTAL-GERAL.
           DISPLAY LISTAGEM.
           OPEN INPUT FISH.
           PERFORM UNTIL REGISTO = HIGH-VALUES
               READ FISH
                   AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF NOT REGISTO = HIGH-VALUES THEN
                   COMPUTE IVA = VALOR-VENDA OF REGISTO * 1.23
                   ADD IVA TO TOTAL-GERAL
                   PERFORM MOSTRAR-VEICULO
               END-IF
           END-PERFORM
           CLOSE FISH.
           ADD 2 TO LINHA.
           DISPLAY "TOTAL GERAL COM IVA: R$ " LINE LINHA POSITION 1.
           MOVE TOTAL-GERAL TO WS-VALOR-FORMATADO.
           DISPLAY WS-VALOR-FORMATADO LINE LINHA POSITION 25.
           ADD 2 TO LINHA.
           DISPLAY "PRESSIONE ENTER PARA CONTINUAR" LINE LINHA POSITION 1.
           ACCEPT OMITTED LINE LINHA POSITION 40.

       MOSTRAR-VEICULO.
           DISPLAY MATRICULA OF REGISTO LINE LINHA POSITION 1.
           DISPLAY MARCA OF REGISTO LINE LINHA POSITION 11.
           DISPLAY MODELO OF REGISTO LINE LINHA POSITION 22.
           DISPLAY ANO-FABRICACAO OF REGISTO LINE LINHA POSITION 32.
           MOVE VALOR-VENDA OF REGISTO TO WS-VALOR-FORMATADO.
           DISPLAY WS-VALOR-FORMATADO LINE LINHA POSITION 38.
           DISPLAY DATA-VENDA OF REGISTO LINE LINHA POSITION 55.
           ADD 1 TO LINHA.

       LISTAR-ANTES-2019.
           DISPLAY CLS.
           DISPLAY "LISTAGEM DE VEICULOS ANTES DE 2019"     AT 0101.
           MOVE 5 TO LINHA.
           DISPLAY LISTAGEM.
           OPEN INPUT FISH.
           PERFORM UNTIL REGISTO=HIGH-VALUES
               READ FISH
                   AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF(NOT REGISTO=HIGH-VALUES AND
                  ANO-FABRICACAO OF REGISTO < 2019) THEN
                   PERFORM MOSTRAR-VEICULO
               END-IF
           END-PERFORM.
           CLOSE FISH.
           ADD 2 TO LINHA.
           DISPLAY "PRESSIONE ENTER PARA CONTINUAR" LINE LINHA
           POSITION 1.
           ACCEPT OMITTED LINE LINHA POSITION 40.

       CONTAGEM-POR-MARCA.
           DISPLAY CLS.
           DISPLAY "CONTAGEM DE VEICULOS POR MARCA"         AT 0101.
           DISPLAY "DIGITE A MARCA:"                        AT 0301.
           ACCEPT MARCA-PESQUISA                            AT 0315.
           MOVE 0 TO CONTADOR-MARCA.
           OPEN INPUT FISH.
           PERFORM UNTIL REGISTO=HIGH-VALUES
               READ FISH
                   AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF(NOT REGISTO=HIGH-VALUES AND
                  MARCA OF REGISTO = MARCA-PESQUISA) THEN
                   ADD 1 TO CONTADOR-MARCA
               END-IF
           END-PERFORM.
           CLOSE FISH.
           DISPLAY "TOTAL DE VEICULOS DA MARCA " LINE 5 POSITION 1.
           DISPLAY MARCA-PESQUISA LINE 5 POSITION 25.
           DISPLAY ": " LINE 5 POSITION 45.
           DISPLAY CONTADOR-MARCA LINE 5 POSITION 48.
           DISPLAY "PRESSIONE ENTER PARA CONTINUAR" LINE 7 POSITION 1.
           ACCEPT OMITTED LINE 7 POSITION 40.

       TOTAIS-POR-MARCA.
           DISPLAY CLS.
           DISPLAY "TOTAL DE VENDAS POR MARCA"              AT 0101.
           DISPLAY "DIGITE A MARCA:"                        AT 0301.
           ACCEPT MARCA-PESQUISA                            AT 0315.
           MOVE 0 TO TOTAL-MARCA.
           OPEN INPUT FISH.
           PERFORM UNTIL REGISTO=HIGH-VALUES
               READ FISH
                   AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF(NOT REGISTO=HIGH-VALUES AND
                  MARCA OF REGISTO = MARCA-PESQUISA) THEN
                   ADD VALOR-VENDA OF REGISTO TO TOTAL-MARCA
               END-IF
           END-PERFORM.
           CLOSE FISH.
           DISPLAY "TOTAL DE VENDAS DA MARCA " LINE 5 POSITION 1.
           DISPLAY MARCA-PESQUISA LINE 5 POSITION 23.
           DISPLAY ": R$ " LINE 5 POSITION 43.
           MOVE TOTAL-MARCA TO WS-VALOR-FORMATADO.
           DISPLAY WS-VALOR-FORMATADO LINE 5 POSITION 48.
           DISPLAY "PRESSIONE ENTER PARA CONTINUAR" LINE 7 POSITION 1.
           ACCEPT OMITTED LINE 7 POSITION 40.

       MAIOR-VENDA.
           DISPLAY CLS.
           DISPLAY "VEICULO COM MAIOR VALOR DE VENDA"       AT 0101.
           OPEN INPUT FISH.
           PERFORM UNTIL REGISTO=HIGH-VALUES
               READ FISH
                   AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF(NOT REGISTO=HIGH-VALUES AND
                  VALOR-VENDA OF REGISTO > MAIOR-VENDA) THEN
                   MOVE VALOR-VENDA OF REGISTO TO MAIOR-VENDA
                   MOVE MATRICULA OF REGISTO TO MATRICULA-MAIOR
               END-IF
           END-PERFORM.
           CLOSE FISH.
           MOVE 5 TO LINHA.
           DISPLAY LISTAGEM.
           OPEN INPUT FISH.
           PERFORM UNTIL REGISTO=HIGH-VALUES
               READ FISH
                   AT END MOVE HIGH-VALUES TO REGISTO
               END-READ
               IF(NOT REGISTO=HIGH-VALUES AND
                  MATRICULA OF REGISTO = MATRICULA-MAIOR) THEN
                   PERFORM MOSTRAR-VEICULO
               END-IF
           END-PERFORM.
           CLOSE FISH.
           ADD 2 TO LINHA.
           DISPLAY "PRESSIONE ENTER PARA CONTINUAR" LINE LINHA
           POSITION 1.
           ACCEPT OMITTED LINE LINHA POSITION 40.

       END PROGRAM AGUIAR.
