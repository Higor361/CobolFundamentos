      ******************************************************************
      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. PROJETO_2.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       77  INDICE               PIC 99 VALUE 0.
       77  LINHA                PIC 99 VALUE 11.
       77  COLUNA               PIC 99 VALUE 32.
       77  CLIENTE-NOME         PIC X(30).
       77  TIPO-PIZZA           PIC 9.
       77  NUM-INGREDIENTES     PIC 9 VALUE ZERO.
       77  TOTAL-PRECO          PIC 9V99 VALUE 0.00.
       01  PRECO-EDITADO        PIC ZZ9.99.
       77  PEQUENA              PIC 9V99 VALUE 3.00.
       77  MEDIA                PIC 9V99 VALUE 4.00.
       77  GRANDE               PIC 9V99 VALUE 5.00.

       01  TABELA-INGREDIENTES.
           05  INGREDIENTE OCCURS 10 TIMES.
               10  QTDE-INGRED  PIC 9(1).
               10  NOME         PIC X(15).
               10  PRECO        PIC 9V99.

       PROCEDURE DIVISION.
       INICIALIZA-INGREDIENTES.
           MOVE 1 TO INDICE
           MOVE "Fiambre" TO NOME(INDICE)   MOVE 0.5 TO PRECO(INDICE)
           ADD 1 TO INDICE
           MOVE "Atum" TO NOME(INDICE)      MOVE 0.7 TO PRECO(INDICE)
           ADD 1 TO INDICE
           MOVE "Anchovas" TO NOME(INDICE)  MOVE 0.4 TO PRECO(INDICE)
           ADD 1 TO INDICE
           MOVE "Camarao" TO NOME(INDICE)   MOVE 0.8 TO PRECO(INDICE)
           ADD 1 TO INDICE
           MOVE "Bacon" TO NOME(INDICE)     MOVE 0.9 TO PRECO(INDICE)
           ADD 1 TO INDICE
           MOVE "Banana" TO NOME(INDICE)    MOVE 0.3 TO PRECO(INDICE)
           ADD 1 TO INDICE
           MOVE "Ananas" TO NOME(INDICE)    MOVE 0.4 TO PRECO(INDICE)
           ADD 1 TO INDICE
           MOVE "Azeitonas" TO NOME(INDICE) MOVE 0.3 TO PRECO(INDICE)
           ADD 1 TO INDICE
           MOVE "Cogumelos" TO NOME(INDICE) MOVE 0.6 TO PRECO(INDICE)
           ADD 1 TO INDICE
           MOVE "Milho" TO NOME(INDICE)     MOVE 0.5 TO PRECO(INDICE).

       CABEÇALHO.
           DISPLAY "Pizzaria Ramalho - GestPedidosSimples" AT 0101.
           DISPLAY "Bem vindo! " AT 0201.
           DISPLAY "Informe o nome do cliente: " AT 0401.
           DISPLAY "Escolha o tipo de pizza " AT 0601.
           DISPLAY "(1-Pequena, 2-Média, 3-Grande): " AT 0625.

           DISPLAY "Ingredientes extras (máximo 5)" AT 1001.
           MOVE 11 TO LINHA.
           MOVE 1 TO COLUNA.

           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               DISPLAY NOME(INDICE) AT LINE LINHA COLUMN COLUNA
               ADD 1 TO LINHA
           END-PERFORM.

       PEDIDO.
           PERFORM INICIALIZA-INGREDIENTES
           PERFORM CABEÇALHO

           ACCEPT CLIENTE-NOME AT 0428.
           ACCEPT TIPO-PIZZA AT 0657.

           EVALUATE TIPO-PIZZA
               WHEN 1
                   MOVE PEQUENA TO TOTAL-PRECO
               WHEN 2
                   MOVE MEDIA TO TOTAL-PRECO
               WHEN 3
                   MOVE GRANDE TO TOTAL-PRECO
               WHEN OTHER
                   DISPLAY "Tipo de pizza inválido!"
                   STOP RUN
           END-EVALUATE.

           MOVE 11 TO LINHA
           MOVE 20 TO COLUNA
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               ACCEPT QTDE-INGRED(INDICE) AT LINE LINHA COLUMN COLUNA
               ADD QTDE-INGRED(INDICE) TO NUM-INGREDIENTES
               IF NUM-INGREDIENTES > 5 THEN
                   DISPLAY "Máximo 5 ingredientes!" AT 2201
                   SUBTRACT QTDE-INGRED(INDICE) FROM NUM-INGREDIENTES
                   MOVE 0 TO QTDE-INGRED(INDICE)
               ELSE
                   ADD 1 TO LINHA
               END-IF
           END-PERFORM.
           PERFORM CALCULOS.

       CALCULOS.
           PERFORM VARYING INDICE FROM 1 BY 1 UNTIL INDICE > 10
               COMPUTE TOTAL-PRECO = TOTAL-PRECO +
                   (QTDE-INGRED(INDICE) * PRECO(INDICE))
           END-PERFORM.
           MOVE TOTAL-PRECO TO PRECO-EDITADO
           DISPLAY "Pedido para: "                              AT 2501.
           DISPLAY CLIENTE-NOME                                 AT 2514.
           DISPLAY "Preco total: EUR "                          AT 2601.
           DISPLAY PRECO-EDITADO                                AT 2617.
           ACCEPT OMITTED AT 2701.
           STOP RUN.
