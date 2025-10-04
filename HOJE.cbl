      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
        IDENTIFICATION DIVISION.
       PROGRAM-ID. GEST-PEDIDOS-PIZZARIA.
       AUTHOR. PIZZARIA-RAMALHO.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT PEDIDOS-FILE ASSIGN TO "PEDIDOS.DAT"
           ORGANIZATION IS SEQUENTIAL
           ACCESS MODE IS SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD PEDIDOS-FILE.
       01 PEDIDO-REG.
           05 PEDIDO-NUM           PIC 9(5).
           05 PEDIDO-DATA.
               10 PEDIDO-DIA       PIC 99.
               10 PEDIDO-MES       PIC 99.
               10 PEDIDO-ANO       PIC 9999.
           05 PEDIDO-HORA.
               10 PEDIDO-HH        PIC 99.
               10 PEDIDO-MM        PIC 99.
               10 PEDIDO-SS        PIC 99.
           05 CLIENTE-NOME         PIC X(30).
           05 CLIENTE-CONTATO      PIC X(15).
           05 TIPO-PIZZA           PIC 9.
               88 PIZZA-PEQUENA    VALUE 1.
               88 PIZZA-MEDIA      VALUE 2.
               88 PIZZA-GRANDE     VALUE 3.
           05 QTDE-INGREDIENTES    PIC 9.
               88 MAX-INGREDIENTES VALUE 0 THRU 5.
           05 INGREDIENTES OCCURS 5 TIMES.
               10 COD-INGREDIENTE  PIC 99.
           05 VALOR-TOTAL         PIC 9(3)V99.
           05 VALOR-IVA            PIC 9(3)V99.
           05 VALOR-FINAL          PIC 9(3)V99.

       WORKING-STORAGE SECTION.
       77 WS-FIM-ARQUIVO           PIC X VALUE 'N'.
       77 WS-PROXIMO-NUMERO        PIC 9(5) VALUE 0.
       77 WS-OPCAO                 PIC X.
       77 WS-INDICE                PIC 99.
       77 WS-VALOR-PIZZA           PIC 9V99.
       77 WS-VALOR-INGREDIENTES    PIC 9(2)V99 VALUE 0.

       01 WS-DATA-SISTEMA.
           05 WS-ANO              PIC 9999.
           05 WS-MES              PIC 99.
           05 WS-DIA              PIC 99.

       01 WS-HORA-SISTEMA.
           05 WS-HH               PIC 99.
           05 WS-MM               PIC 99.
           05 WS-SS               PIC 99.

       01 WS-CABECALHO.
           05 FILLER              PIC X(20) VALUE "Pizzaria Ramalho, ".
           05 FILLER              PIC X(17) VALUE "GestPedidosBeta-1".
           05 FILLER              PIC X(43) VALUE SPACES.

       01 WS-RODAPE.
           05 FILLER              PIC X(80) VALUE ALL "-".

       01 WS-TELA-PEDIDO.
           05 FILLER              PIC X(10) VALUE "Nº Pedido:".
           05 PEDIDO-NUM-DISPLAY  PIC ZZZZ9.
           05 FILLER              PIC X(10) VALUE "Data:".
           05 PEDIDO-DATA-DISPLAY PIC 99/99/9999.
           05 FILLER              PIC X(10) VALUE "Hora:".
           05 PEDIDO-HORA-DISPLAY PIC 99:99:99.
           05 FILLER              PIC X(30) VALUE SPACES.

       01 WS-TELA-INGREDIENTES.
           05 FILLER              PIC X(20) VALUE "Cód. Ingrediente".
           05 FILLER              PIC X(20) VALUE "Ingrediente".
           05 FILLER              PIC X(10) VALUE "Preço".
           05 FILLER              PIC X(30) VALUE SPACES.

       01 WS-DETALHE-INGREDIENTE.
           05 WS-CODIGO           PIC Z9.
           05 FILLER              PIC X(18) VALUE SPACES.
           05 WS-NOME-INGREDIENTE PIC X(20).
           05 FILLER              PIC X(5) VALUE SPACES.
           05 WS-PRECO-INGREDIENTE PIC Z,99.
           05 FILLER              PIC X(30) VALUE SPACES.

       01 WS-TELA-TOTAIS.
           05 FILLER              PIC X(20) VALUE "Total Ingredientes:".
           05 WS-TOTAL-INGREDIENTES PIC ZZ,99.
           05 FILLER              PIC X(10) VALUE "Tipo de Piza:".
           05 WS-TIPO-PIZZA-DISPLAY PIC X(10).
           05 FILLER              PIC X(10) VALUE "A Pagar:".
           05 WS-VALOR-PIZZA-DISPLAY PIC ZZ,99.
           05 FILLER              PIC X(10) VALUE "I.V.A(23%)".
           05 WS-IVA-DISPLAY      PIC ZZ,99.
           05 FILLER              PIC X(10) VALUE "Final".
           05 WS-VALOR-FINAL-DISPLAY PIC ZZ,99.
           05 FILLER              PIC X(30) VALUE SPACES.

       01 WS-TABELA-INGREDIENTES.
           05 FILLER PIC X(30) VALUE "01Fiambre           0,50".
           05 FILLER PIC X(30) VALUE "02Atum              0,70".
           05 FILLER PIC X(30) VALUE "03Anchovas          0,40".
           05 FILLER PIC X(30) VALUE "04Camarao           0,80".
           05 FILLER PIC X(30) VALUE "05Bacon             0,90".
           05 FILLER PIC X(30) VALUE "06Banana            0,30".
           05 FILLER PIC X(30) VALUE "07Ananas            0,40".
           05 FILLER PIC X(30) VALUE "08Azeitonas         0,30".
           05 FILLER PIC X(30) VALUE "09Cogumelos         0,60".
           05 FILLER PIC X(30) VALUE "10Milho             0,50".

       01 WS-INGREDIENTES-TAB REDEFINES WS-TABELA-INGREDIENTES.
           05 WS-INGREDIENTE OCCURS 10 TIMES.
               10 WS-ING-CODIGO    PIC 99.
               10 WS-ING-NOME      PIC X(18).
               10 WS-ING-PRECO     PIC 99V99.

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           PERFORM INICIALIZAR-PROGRAMA.
           PERFORM PROCESSAR-PEDIDOS UNTIL WS-OPCAO = 'N' OR 'n'.
           PERFORM FINALIZAR-PROGRAMA.
           STOP RUN.

       INICIALIZAR-PROGRAMA.
           OPEN EXTEND PEDIDOS-FILE.
           IF FILE-STATUS NOT = '00' AND '05'
              OPEN OUTPUT PEDIDOS-FILE
           END-IF.

           PERFORM LER-ULTIMO-PEDIDO.
           DISPLAY WS-CABECALHO.
           DISPLAY "Pizzas e Derivados, Lda.".
           DISPLAY WS-RODAPE.

       LER-ULTIMO-PEDIDO.
           MOVE 0 TO WS-PROXIMO-NUMERO.
           PERFORM UNTIL WS-FIM-ARQUIVO = 'S'
               READ PEDIDOS-FILE NEXT RECORD
                   AT END MOVE 'S' TO WS-FIM-ARQUIVO
                   NOT AT END
                       MOVE PEDIDO-NUM TO WS-PROXIMO-NUMERO
               END-READ
           END-PERFORM.
           ADD 1 TO WS-PROXIMO-NUMERO.
           CLOSE PEDIDOS-FILE.
           OPEN EXTEND PEDIDOS-FILE.
           MOVE 'N' TO WS-FIM-ARQUIVO.

       PROCESSAR-PEDIDOS.
           PERFORM OBTER-DATA-HORA.
           PERFORM OBTER-DADOS-CLIENTE.
           PERFORM SELECIONAR-PIZZA.
           PERFORM SELECIONAR-INGREDIENTES.
           PERFORM CALCULAR-TOTAIS.
           PERFORM EXIBIR-RESUMO.
           PERFORM GRAVAR-PEDIDO.
           PERFORM PERGUNTAR-CONTINUAR.

       OBTER-DATA-HORA.
           ACCEPT WS-DATA-SISTEMA FROM DATE YYYYMMDD.
           ACCEPT WS-HORA-SISTEMA FROM TIME.
           MOVE WS-PROXIMO-NUMERO TO PEDIDO-NUM-DISPLAY.
           MOVE WS-DIA TO PEDIDO-DIA.
           MOVE WS-MES TO PEDIDO-MES.
           MOVE WS-ANO TO PEDIDO-ANO.
           MOVE WS-HH TO PEDIDO-HH.
           MOVE WS-MM TO PEDIDO-MM.
           MOVE WS-SS TO PEDIDO-SS.

           MOVE PEDIDO-NUM TO PEDIDO-NUM-DISPLAY.
           MOVE PEDIDO-DIA TO PEDIDO-DATA-DISPLAY(1:2).
           MOVE PEDIDO-MES TO PEDIDO-DATA-DISPLAY(4:2).
           MOVE PEDIDO-ANO TO PEDIDO-DATA-DISPLAY(7:4).
           MOVE PEDIDO-HH TO PEDIDO-HORA-DISPLAY(1:2).
           MOVE PEDIDO-MM TO PEDIDO-HORA-DISPLAY(4:2).
           MOVE PEDIDO-SS TO PEDIDO-HORA-DISPLAY(7:2).

           DISPLAY WS-TELA-PEDIDO.

       OBTER-DADOS-CLIENTE.
           DISPLAY "Cliente: " WITH NO ADVANCING.
           ACCEPT CLIENTE-NOME.
           DISPLAY "Contato: " WITH NO ADVANCING.
           ACCEPT CLIENTE-CONTATO.

       SELECIONAR-PIZZA.
           DISPLAY "[1] Pequena [2] Média [3] Grande".
           DISPLAY "Tipo de Pizza Pretendido: (1) " WITH NO ADVANCING.
           ACCEPT TIPO-PIZZA.

           PERFORM UNTIL PIZZA-PEQUENA OR PIZZA-MEDIA OR PIZZA-GRANDE
               DISPLAY "Opção inválida! Digite 1, 2 ou 3: " WITH NO ADVANCING
               ACCEPT TIPO-PIZZA
           END-PERFORM.

           EVALUATE TRUE
               WHEN PIZZA-PEQUENA
                   MOVE 3,00 TO WS-VALOR-PIZZA
                   MOVE "Pequena" TO WS-TIPO-PIZZA-DISPLAY
               WHEN PIZZA-MEDIA
                   MOVE 4,00 TO WS-VALOR-PIZZA
                   MOVE "Média" TO WS-TIPO-PIZZA-DISPLAY
               WHEN PIZZA-GRANDE
                   MOVE 5,00 TO WS-VALOR-PIZZA
                   MOVE "Grande" TO WS-TIPO-PIZZA-DISPLAY
           END-EVALUATE.

       SELECIONAR-INGREDIENTES.
           DISPLAY "Nº Ingredientes: (0) " WITH NO ADVANCING.
           ACCEPT QTDE-INGREDIENTES.

           PERFORM UNTIL MAX-INGREDIENTES
               DISPLAY "Número inválido! Máximo 5 ingredientes: " WITH NO ADVANCING
               ACCEPT QTDE-INGREDIENTES
           END-PERFORM.

           IF QTDE-INGREDIENTES > 0
               DISPLAY WS-TELA-INGREDIENTES
               PERFORM VARYING WS-INDICE FROM 1 BY 1
                   UNTIL WS-INDICE > QTDE-INGREDIENTES
                   DISPLAY "Código do Ingrediente " WS-INDICE ": " WITH NO ADVANCING
                   ACCEPT COD-INGREDIENTE(WS-INDICE)

                   PERFORM UNTIL COD-INGREDIENTE(WS-INDICE) >= 1 AND <= 10
                       DISPLAY "Código inválido! Digite de 1 a 10: " WITH NO ADVANCING
                       ACCEPT COD-INGREDIENTE(WS-INDICE)
                   END-PERFORM

                   MOVE COD-INGREDIENTE(WS-INDICE) TO WS-CODIGO
                   MOVE WS-ING-NOME(COD-INGREDIENTE(WS-INDICE)) TO WS-NOME-INGREDIENTE
                   MOVE WS-ING-PRECO(COD-INGREDIENTE(WS-INDICE)) TO WS-PRECO-INGREDIENTE
                   DISPLAY WS-DETALHE-INGREDIENTE
                   ADD WS-ING-PRECO(COD-INGREDIENTE(WS-INDICE)) TO WS-VALOR-INGREDIENTES
               END-PERFORM
           END-IF.

       CALCULAR-TOTAIS.
           COMPUTE VALOR-TOTAL = WS-VALOR-PIZZA + WS-VALOR-INGREDIENTES.
           COMPUTE VALOR-IVA = VALOR-TOTAL * 0,23.
           COMPUTE VALOR-FINAL = VALOR-TOTAL + VALOR-IVA.

           MOVE WS-VALOR-INGREDIENTES TO WS-TOTAL-INGREDIENTES.
           MOVE WS-VALOR-PIZZA TO WS-VALOR-PIZZA-DISPLAY.
           MOVE VALOR-IVA TO WS-IVA-DISPLAY.
           MOVE VALOR-FINAL TO WS-VALOR-FINAL-DISPLAY.

       EXIBIR-RESUMO.
           DISPLAY WS-RODAPE.
           DISPLAY WS-TELA-TOTAIS.
           DISPLAY WS-RODAPE.

       GRAVAR-PEDIDO.
           WRITE PEDIDO-REG.
           ADD 1 TO WS-PROXIMO-NUMERO.

       PERGUNTAR-CONTINUAR.
           DISPLAY "Deseja registrar outro pedido? (S/N) " WITH NO ADVANCING.
           ACCEPT WS-OPCAO.
           PERFORM UNTIL WS-OPCAO = 'S' OR 's' OR 'N' OR 'n'
               DISPLAY "Opção inválida! Digite S ou N: " WITH NO ADVANCING
               ACCEPT WS-OPCAO
           END-PERFORM.

       FINALIZAR-PROGRAMA.
           CLOSE PEDIDOS-FILE.
           DISPLAY "Programa encerrado. Obrigado!".
