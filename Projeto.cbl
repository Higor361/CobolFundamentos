      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. Projeto.
       AUTHOR. Sr. Ramalho.
       DATE-WRITTEN. 2024.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.

      *PEDIDO.
       01 PEDIDO.
          05 PEDIDO-NUMERO        PIC 9(6).
          05 PEDIDO-CLIENTE       PIC X(30).
          05 PEDIDO-CONTATO       PIC X(9).
          05 PEDIDO-DATA          PIC 9(8).
          05 PEDIDO-HORA          PIC 9(6).
          05 PEDIDO-TIPO          PIC 9.

      *INGREDIENTES DO PEDIDO
       01 PEDIDO-INGREDIENTES.
          05 ING-ITEM OCCURS 5 TIMES.
             10 ING-CODIGO        PIC 9.
             10 ING-PRECO         PIC 9V99.

      *VALORES
       01 VALORES.
          05 PEDIDO-TOTAL         PIC 9(4)V99.
          05 PEDIDO-IVA           PIC 9(4)V99.
          05 PEDIDO-FINAL         PIC 9(4)V99.

      *STATUS
       01 FILE-STATUS             PIC XX.

      *DATA E HORA
       01 CURRENT-DATE.
          05 YEAR                 PIC 9(4).
          05 MONTH                PIC 99.
          05 DAY                  PIC 99.

       01 CURRENT-TIME.
          05 HOUR                 PIC 99.
          05 MINUTE               PIC 99.
          05 SECOND               PIC 99.

      *CONTADORES
       01 CONTADORES.
          05 ING-COUNT            PIC 9 VALUE 0.
          05 LAST-PEDIDO          PIC 9(6) VALUE 0.
          05 NUM-ING              PIC 9 VALUE 0.

      *PREÇOS
       01 TABELA-PRECOS.
          05 PRECO-PIZZA OCCURS 3 TIMES.
             10 PIZZA-PRECO       PIC 9V99.

       01 TABELA-INGREDIENTES.
          05 INGREDIENTE OCCURS 10 TIMES.
             10 ING-NOME          PIC X(15).
             10 ING-VALOR         PIC 9V99.

      *TOTAIS
       01 TOTAIS.
          05 TOTAL-ING            PIC 9(4)V99 VALUE 0.
          05 TOTAL-PIZZA          PIC 9(4)V99 VALUE 0.
          05 TOTAL-IVA            PIC 9(4)V99 VALUE 0.
          05 TOTAL-FINAL          PIC 9(4)V99 VALUE 0.

       01 INGREDIENTES-SELECIONADOS.
          05 ING-SELECIONADO OCCURS 5 TIMES.
             10 SEL-CODIGO        PIC 9.
             10 SEL-PRECO         PIC 9V99.

       01 DATE-STRING             PIC X(10).

       PROCEDURE DIVISION.
       MAIN-PARA.
           PERFORM INITIALIZE-PROGRAM
           PERFORM GET-SYSTEM-DATE-TIME
           PERFORM DISPLAY-MENU
           PERFORM PROCESS-PEDIDO
           STOP RUN.

       INITIALIZE-PROGRAM.
           MOVE 3,00 TO PIZZA-PRECO(1)
           MOVE 4,00 TO PIZZA-PRECO(2)
           MOVE 5,00 TO PIZZA-PRECO(3)

           MOVE "Fiambre"    TO ING-NOME(1)
           MOVE 0,50         TO ING-VALOR(1)
           MOVE "Atum"       TO ING-NOME(2)
           MOVE 0,70         TO ING-VALOR(2)
           MOVE "Anchovas"   TO ING-NOME(3)
           MOVE 0,40         TO ING-VALOR(3)
           MOVE "Camarao"    TO ING-NOME(4)
           MOVE 0,80         TO ING-VALOR(4)
           MOVE "Bacon"      TO ING-NOME(5)
           MOVE 0,90         TO ING-VALOR(5)
           MOVE "Banana"     TO ING-NOME(6)
           MOVE 0,30         TO ING-VALOR(6)
           MOVE "Ananas"     TO ING-NOME(7)
           MOVE 0,40         TO ING-VALOR(7)
           MOVE "Azeitonas"  TO ING-NOME(8)
           MOVE 0,30         TO ING-VALOR(8)
           MOVE "Cogumelos"  TO ING-NOME(9)
           MOVE 0,60         TO ING-VALOR(9)
           MOVE "Milho"      TO ING-NOME(10)
           MOVE 0,50         TO ING-VALOR(10).

       GET-SYSTEM-DATE-TIME.
           ACCEPT CURRENT-DATE FROM DATE YYYYMMDD
           ACCEPT CURRENT-TIME FROM TIME
           STRING DAY DELIMITED BY SIZE
                  "/" DELIMITED BY SIZE
                  MONTH DELIMITED BY SIZE
                  "/" DELIMITED BY SIZE
                  YEAR DELIMITED BY SIZE
                  INTO DATE-STRING.

       DISPLAY-MENU.
           DISPLAY "Pizzaria Ramalho, GestPedidosBeta-1"
           DISPLAY "Pizzas e Derivados, Lda."
           DISPLAY "----------------------------------------"
           ADD 1 TO LAST-PEDIDO
           MOVE LAST-PEDIDO TO PEDIDO-NUMERO
           DISPLAY "No. Pedido: " PEDIDO-NUMERO
           DISPLAY "Cliente: "
           ACCEPT PEDIDO-CLIENTE
           DISPLAY "Contato: "
           ACCEPT PEDIDO-CONTATO
           DISPLAY "Data: " DATE-STRING
           DISPLAY "Hora: " HOUR ":" MINUTE ":" SECOND
           DISPLAY "----------------------------------------"
           DISPLAY "[1] Pequena (3,00 EUR)"
           DISPLAY "[2] Media (4,00 EUR)"
           DISPLAY "[3] Grande (5,00 EUR)"
           DISPLAY "Tipo de Pizza Pretendido: "
           ACCEPT PEDIDO-TIPO
           IF PEDIDO-TIPO < 1 OR PEDIDO-TIPO > 3
               DISPLAY "Erro: Tipo de pizza invalido!"
               STOP RUN
           END-IF
           DISPLAY "----------------------------------------"
           DISPLAY "Ingredientes disponiveis:"
           DISPLAY "1. Fiambre (0,50 EUR)"
           DISPLAY "2. Atum (0,70 EUR)"
           DISPLAY "3. Anchovas (0,40 EUR)"
           DISPLAY "4. Camarao (0,80 EUR)"
           DISPLAY "5. Bacon (0,90 EUR)"
           DISPLAY "6. Banana (0,30 EUR)"
           DISPLAY "7. Ananas (0,40 EUR)"
           DISPLAY "8. Azeitonas (0,30 EUR)"
           DISPLAY "9. Cogumelos (0,60 EUR)"
           DISPLAY "10. Milho (0,50 EUR)"
           DISPLAY "----------------------------------------"
           DISPLAY "Numero de ingredientes (maximo 5): "
           ACCEPT NUM-ING
           IF NUM-ING > 5
               DISPLAY "Erro: Maximo de 5 ingredientes!"
               STOP RUN
           END-IF
           IF NUM-ING > 0
               PERFORM GET-INGREDIENTES
           END-IF.

       GET-INGREDIENTES.
           MOVE 1 TO ING-COUNT
           PERFORM UNTIL ING-COUNT > NUM-ING
               DISPLAY "----------------------------------------"
               DISPLAY "Selecione o ingrediente " ING-COUNT
               DISPLAY "Digite o codigo (1-10): "
               ACCEPT SEL-CODIGO(ING-COUNT)
               IF SEL-CODIGO(ING-COUNT) >= 1 AND
                  SEL-CODIGO(ING-COUNT) <= 10
                   MOVE ING-VALOR(SEL-CODIGO(ING-COUNT))
                        TO SEL-PRECO(ING-COUNT)
                   DISPLAY "Selecionado: "
                           ING-NOME(SEL-CODIGO(ING-COUNT))
                   DISPLAY "Preco: " SEL-PRECO(ING-COUNT) " EUR"
               ELSE
                   DISPLAY "Erro: Codigo invalido!"
                   STOP RUN
               END-IF
               ADD 1 TO ING-COUNT
           END-PERFORM
           DISPLAY "----------------------------------------"
           DISPLAY "Ingredientes selecionados:"
           MOVE 1 TO ING-COUNT
           PERFORM UNTIL ING-COUNT > NUM-ING
               DISPLAY ING-COUNT ". "
                       ING-NOME(SEL-CODIGO(ING-COUNT))
                       " - " SEL-PRECO(ING-COUNT) " EUR"
               ADD 1 TO ING-COUNT
           END-PERFORM
           DISPLAY "----------------------------------------".

       PROCESS-PEDIDO.
           MOVE PIZZA-PRECO(PEDIDO-TIPO) TO TOTAL-PIZZA
           PERFORM CALCULATE-TOTALS
           DISPLAY "----------------------------------------"
           DISPLAY "Total Ingredientes: " TOTAL-ING " EUR"
           DISPLAY "Tipo de Pizza: " TOTAL-PIZZA " EUR"
           DISPLAY "I.V.A (23%): " TOTAL-IVA " EUR"
           DISPLAY "Total a Pagar: " TOTAL-FINAL " EUR"
           DISPLAY "Muito obrigado!"
           DISPLAY "----------------------------------------".

       CALCULATE-TOTALS.
           MOVE 0 TO TOTAL-ING
           PERFORM VARYING ING-COUNT FROM 1 BY 1
                   UNTIL ING-COUNT > NUM-ING
               ADD SEL-PRECO(ING-COUNT) TO TOTAL-ING
           END-PERFORM
           COMPUTE TOTAL-FINAL = TOTAL-PIZZA + TOTAL-ING
           COMPUTE TOTAL-IVA = TOTAL-FINAL * 0,23
           COMPUTE TOTAL-FINAL = TOTAL-FINAL + TOTAL-IVA.

       END PROGRAM Projeto.
