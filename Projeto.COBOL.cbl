      ******************************************************************
      * Author:Igor Cardoso
      * Date:02/04/2025.
      * Purpose:
      * Tectonics:
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. Projeto_Cobol.
       DATA DIVISION.
       FILE SECTION.
       IDENTIFICATION DIVISION.

       WORKING-STORAGE SECTION.


       PIZZA.
       77 PIZZA-CODIGO PIC 9 VALUE ZEROS OCCURS 3 TIMES INDEXED BY I-PIZZA.
       77 PIZZA-NOME PIC X(10) OCCURS 3 TIMES INDEXED BY I-NOME.
       77 PIZZA-PRECO PIC 9.99 OCCURS 3 TIMES INDEXED BY I-PRECO.

       INGREDIENTES.
       77 ING-CODIGO PIC 9 VALUE ZEROS OCCURS 10 TIMES INDEXED BY I-ING.
       77 ING-NOME PIC X(15) OCCURS 10 TIMES INDEXED BY I-NOMEING.
       77 ING-PRECO PIC 9.99 OCCURS 10 TIMES INDEXED BY I-PRECOING.

       PEDIDO.
       77 PEDIDO-NUMERO PIC 9(5) VALUE ZERO.
       77 PEDIDO-DATA PIC X(10).
       77 PEDIDO-HORA PIC X(8).
       77 CLIENTE-NOME PIC X(30).
       77 CLIENTE-CONTATO PIC X(15).
       77 TIPO-PIZZA PIC 9.
       77 ING-SELECIONADOS PIC 9 OCCURS 5 TIMES INDEXED BY I-SELEC.

       CALCULOS.
       05 TOTAL-PRECO PIC 9.99 VALUE ZERO.
       05 TOTAL-IVA PIC 9.99 VALUE ZERO.
       05 PRECO-FINAL PIC 9.99 VALUE ZERO.

       PROCEDURE DIVISION.
       START-PROGRAM.
       DISPLAY "Pizzaria Ramalho - GestPedidosBeta-1".
       PERFORM OBTER-DADOS.
        PERFORM VALIDAR-DADOS.
        PERFORM CALCULAR-PRECO.
        PERFORM GERAR-SAIDA.
       STOP RUN.

        OBTER-DADOS.
       DISPLAY "Informe nome do cliente: ".
       ACCEPT CLIENTE-NOME.
       DISPLAY "Informe contato: ".
       ACCEPT CLIENTE-CONTATO.
        DISPLAY "Escolha pizza [1-Pequena, 2-Média, 3-Grande]: ".
        ACCEPT TIPO-PIZZA.
        DISPLAY "Informe até 5 códigos de ingredientes extras: ".
        ACCEPT ING-SELECIONADOS.

       VALIDAR-DADOS.
         IF TIPO-PIZZA < 1 OR TIPO-PIZZA > 3 THEN
         DISPLAY "Tipo de pizza inválido!" STOP RUN.

       CALCULAR-PRECO.
        PERFORM SOMAR-PRECO-PIZZA.
        PERFORM SOMAR-PRECO-INGREDIENTES.
        COMPUTE TOTAL-IVA = TOTAL-PRECO * 0.23.
        COMPUTE PRECO-FINAL = TOTAL-PRECO + TOTAL-IVA.

       GERAR-SAIDA.
        DISPLAY "Pizzaria Ramalho - Pedido Nº ", PEDIDO-NUMERO.
        DISPLAY "Data: ", PEDIDO-DATA, " Hora: ", PEDIDO-HORA.
        DISPLAY "Cliente: ", CLIENTE-NOME, " Contato: ", CLIENTE-CONTATO.
        DISPLAY "Pizza: ", TIPO-PIZZA, " Ingredientes: ", ING-SELECIONADOS.
        DISPLAY "Total: ", TOTAL-PRECO, " IVA: ", TOTAL-IVA, " Final: ",
        PRECO-FINAL.

       MAIN-PROCEDURE.
            DISPLAY "Hello world"
            STOP RUN.
       END PROGRAM Projeto_Cobol.
