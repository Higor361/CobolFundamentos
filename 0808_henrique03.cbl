      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. Faturas.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT OPTIONAL FicHTML ASSIGN "FATURAS.HTML"
             ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OPTIONAL FATURAS ASSIGN TO "FATURAS.DAT"
             ORGANIZATION IS INDEXED
             ACCESS MODE IS DYNAMIC
             RECORD KEY IS Numero-Fatura
             FILE STATUS IS FS.

       DATA DIVISION.
       FILE SECTION.

       FD FATURAS.
       01 Fatura-Registo.
           05 Numero-Fatura              PIC X(10).
           05 Data-Fatura                PIC 9(8).
           05 Prazo-Pagamento            PIC 99.
           05 Valor-Fatura               PIC 9(6)V99.
           05 Pago                       PIC X.
           05 NIF-Cliente                PIC 9(9).

       FD FATURASHTML.
       01 REGISTOHTML.
           05 DETALHE                    PIC X(200).

       WORKING-STORAGE SECTION.
       77 FS                             PIC X(2).
       77 OPCAO                          PIC 9.
           88 VALIDAR-OPCAO VALUES 0 THRU 6.
       77 EXISTE                         PIC X.
       77 LINHA                          PIC 9(2).
       77 DATA-FORMATADA                 PIC X(10).
       01 DATA-SISTEMA.
           05 ANO                        PIC 9999.
           05 MES                        PIC 99.
           05 DIA                        PIC 99.
       SCREEN SECTION.
       01 CLS BLANK SCREEN.
       01 MENU.
           05 COL 1 VALUE "0808_Cobol"                      LINE 1.
           05 COL 1 VALUE "Tarefa_03"                       LINE 2.
           05 COL 1 VALUE "Sablimpa, Lda."                  LINE 3.
           05 COL 1 VALUE "Gestao de Faturas"               LINE 5.
           05 COL 1 VALUE "1 - Registar Fatura"             LINE 7.
           05 COL 1 VALUE "2 - Consultar Fatura"            LINE 8.
           05 COL 1 VALUE "3 - Alterar Fatura"              LINE 9.
           05 COL 1 VALUE "4 - Eliminar Fatura"             LINE 10.
           05 COL 1 VALUE "5 - Listagem Faturas"            LINE 11.
           05 COL 1 VALUE "6 - Exportar para HTML"          LINE 12.
           05 COL 1 VALUE "0 - Sair "                       LINE 13.
           05 COL 1 VALUE "[ ]Digite sua opcao"             LINE 15.

       01 LISTAGEM.
           05 COL 1 VALUE "LISTAGEM DE FATURAS"             LINE 1.
           05 COL 1 VALUE "NUMERO DATA VALOR PAGO NIF"      LINE 3.
           05 COL 1 VALUE "------------------------------"  LINE 4.

       PROCEDURE DIVISION.
       ENTRADA.
           ACCEPT DATA-SISTEMA FROM DATE.
           MOVE FUNCTION CONCATENATE(DIA, '/', MES, '/', ANO)
              TO DATA-FORMATADA.
           OPEN I-O FATURAS.
           PERFORM INICIO THRU FIM UNTIL OPCAO=0.

       INICIO.
           DISPLAY CLS.
           DISPLAY MENU.
           PERFORM WITH TEST AFTER UNTIL VALIDAR-OPCAO
                ACCEPT OPCAO AT 1502
                IF (NOT VALIDAR-OPCAO) THEN
                    DISPLAY "OPCAO INVALIDA !" AT 1701
                        FOREGROUND-COLOR 4 HIGHLIGHT
                ELSE
                    DISPLAY "  " ERASE EOL AT 1701
                        END-IF
           END-PERFORM.
           EVALUATE OPCAO
               WHEN 1 PERFORM ADICIONAR
               WHEN 2 PERFORM CONSULTAR
               WHEN 3 PERFORM ALTERAR
               WHEN 4 PERFORM ELIMINAR
               WHEN 5 PERFORM LISTAR
               WHEN 6 PERFORM EXPORTAR-HTML
               WHEN 0
                   CLOSE FATURAS
                   STOP RUN
           END-EVALUATE.
       FIM.
           EXIT.

       ADICIONAR.
           DISPLAY CLS.
           DISPLAY "Fatura-Registro" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0101.
           DISPLAY "Numero-Fatura" AT 0301.
           ACCEPT Numero-Fatura AT 0316.
           DISPLAY "DATA (AAAAMMDD):" AT 0501.
           ACCEPT Data-Fatura AT 0516.
           DISPLAY "Prazo-Pagamento" AT 0701.
           ACCEPT Prazo-Pagamento AT 0716.
           DISPLAY "Valor-Fatura" AT 0901.
           ACCEPT Valor-Fatura AT 0916.
           DISPLAY "Pago (S/N)" AT 1101.
           ACCEPT Pago AT 1116.
           DISPLAY "NIF-Cliente" AT 1301.
           ACCEPT NIF-Cliente AT 1316.

           MOVE "N" TO EXISTE.
           WRITE Fatura-Registo
              INVALID KEY MOVE "S" TO EXISTE
           END-WRITE.
           IF (EXISTE="S") THEN
               DISPLAY "NUMERO DA FATURA JA EXISTE !" FOREGROUND-COLOR 4
               HIGHLIGHT AT 1501
           ELSE
               DISPLAY "FATURA REGISTADA !" FOREGROUND-COLOR 2
               HIGHLIGHT AT 1501
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR !" AT 1701.
               ACCEPT OMITTED AT 1721.

       CONSULTAR.
           DISPLAY CLS.
           DISPLAY "Consultar Fatura" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0101.
           DISPLAY "Numero-Fatura" AT 0301.
           ACCEPT Numero-Fatura AT 0316.

       MOVE "S" TO EXISTE.
       READ FIC
           INVALID KEY MOVE "N" TO EXISTE.
           END-READ.
           IF (EXISTE= "N") THEN
               DISPLAY "FATURA NAO ENCONTRADA" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0501
           ELSE
               DISPLAY "DATA: " AT 0501.
               DISPLAY FUNCTION CONCATENATE (Data-Fatura(7:2), '/',
                 Data-Fatura(5:2), '/', Data-Fatura(1:4))
                 AT 0507
               DISPLAY "VALOR: " Valor-Fatura AT 0701.
               DISPLAY "PAGO: " Pago AT 0901.
               DISPLAY "NIF: " NIF-Cliente AT 1101.
               END-IF.
           DISPLAY "ENTER PARA CONTINUAR" AT 1301.
           ACCEPT OMITTED AT 1321.

       ALTERAR.
           DISPLAY CLS.
           DISPLAY "Alterar Fatura" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0101.
           DISPLAY "Numero-Fatura:" AT 0301.
           ACCEPT Numero-Fatura AT 0316.

           MOVE "S" TO EXISTE.
           READ FIC
              INVALID KEY MOVE "N" TO EXISTE
           END-READ.
           IF (EXISTE="N") THEN
               DISPLAY "FATURA NAO ENCONTRADA" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0501
           ELSE
               DISPLAY "DATA ATUAL: " AT 1501.
               DISPLAY FUNCTION CONCATENATE(Data-Fatura(5:2), '/',
                  Data-Fatura(5:2), '/', Data-Fatura(1:4))
                  AT 0513.
                DISPLAY "VALOR ATUAL: " Valor-Fatura AT 0901.
                DISPLAY "NOVO VALOR: " AT 1101.
                ACCEPT Valor-Fatura AT 0721.

                DISPLAY "PAGO ATUAL: " Pago AT 1301.
                DISPLAY "NOVO PAGO (S/N):" AT 1501.
                ACCEPT Pago AT 1518.

                REWRITE REGISTO
                  INVALID KEY DISPLAY "ERRO AO ALTERAR !" AT 1701.
                END-REWRITE
                DISPLAY "FATURA ALTERADA COM SUCESSO!" AT 1901.
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR" AT 2101.
           ACCEPT OMITTED AT 2121.

       ELIMINAR.
           DISPLAY CLS.
           DISPLAY "Eliminar Fatura" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0101.
           DISPLAY "NUMERO FATURA:" AT 0301
           ACCEPT Numero-Fatura AT 0317

           MOVE "S" TO EXISTE.
           DELETE FIC
              INVALID KEY MOVE "N" TO EXISTE
           END-DELETE.
              IF EXISTE= "N" THEN
              DISPLAY "FATURA NAO ENCONTRADA" FOREGROUND-COLOR  4
              HIGHLIGHT AT 0501
              ELSE
                  DISPLAY "FATURA ELIMINADA COM SUCESSO! "AT 0501
              END-IF.
              DISPLAY "ENTER PARA CONTINUAR !" AT 0701.
              ACCEPT OMITTED AT 0721.

       LISTAR.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           MOVE 5 TO LINHA.
           MOVE SPACES TO Numero-Fatura.
           MOVE "S" TO EXISTE.
           START FIC KEY >= Numero-Fatura
                INVALID KEY MOVE "N" TO EXISTE
           END-START.
               IF (EXISTE="N") THEN
                   DISPLAY "NAO EXISTEM FATURAS!" FOREGROUND-COLOR 4
                   HIGHLIGHT AT LINE LINHA COL 1
              ELSE
                  PERFORM UNTIL FS="10"
                   READ FIC NEXT RECORD
                   AT END
                   CONTINUE
                   NOT AT END
                   DISPLAY Numero-Fatura LINE LINHA COL 1
                   DISPLAY FUNCTION CONCATENATE (Data-Fatura(7:2), '/',
                     Data-Fatura(5:2), '/', Data-Fatura(1:4))
                     LINE LINHA COL 12
                   DISPLAY Valor-Fatura LINE LINHA COL 23
                   DISPLAY Pago LINE LINHA COL 32
                   DISPLAY NIF-Cliente LINE LINHA COL 37
                   ADD 1 TO LINHA
                 END-READ
              END-PERFORM
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR !" LINE LINHA COL 1.
           ACCEPT OMITTED LINE LINHA COL 21.

       EXPORTAR-HTML.
           DISPLAY CLS.
           DISPLAY "EXPORTAR PAR HTML" FOREGROUND-COLOR COMP-2
           HIGHLIGHT AT 0101.
           OPEN OUTPUT FATURASHTML

           STRING "<HTML><HEAD><TITLE>FATURAS SABLIMPAL</TITLE></HEAD</"
              DELIMITED BY SIZE
              "<BODY><H1>LISTA DE FATURAS<HR>"
              DELIMITED BY SIZE
              "<TABLE BORDER=1">
              DELIMITED BY SIZE
              "<TR><TH>NUMERO</TH><TH>VALOR</TH>"
              DELIMITED BY SIZE
              "<TH>PAGO</TH><TH>NIF</TH></TR>"
              DELIMITED BY SIZE
              INTO REGISTOHTML.
           WRITE REGISTOHTML.
           MOVE 0 TO Numero-Fatura.
           MOVE "S" TO EXISTE.
           START FIC KEY >= Numero-Fatura
                INVALID KEY MOVE "N" TO EXISTE
           END-START.
               IF (EXISTE="N") THEN
                   DISPLAY "NAO EXISTEM FATURAS!" FOREGROUND-COLOR 4
                   HIGHLIGHT AT 0301.
              ELSE
                  PERFORM UNTIL FS="10"
                   READ FIC NEXT RECORD
                   AT END
                   CONTINUE
                   NOT AT END
                   STRING "<TR><TD>" Numero-Fatura "</TD>"
                   DELIMITED BY SIZE
                   "<TD>" Data-Fatura(7:2) "/" Data-Fatura(5:2) "/"
                   Data-Fatura (1:4) "</TD>"
                   DELIMITED BY SIZE
                   "<TD>" Valor-Fatura "</TD>"
                    DELIMITED BY SIZE
                   "<TD>" Pago "</TD>"
                    DELIMITED BY SIZE
                   "<TD>" NIF-Cliente "</TD></TR>"
                   DELIMITED BY SIZE
                   INTO REGISTOHTML
                 WRITE REGISTOHTML
               END-READ
               END-PERFORM
           END-IF.

           MOVE "</TABLE></BODY>" TO REGISTOHTML.
           WRITE REGISTOHTML.
           CLOSE FATURASHTML.
           DISPLAY "HTML GERADO COM SUCESSO!" AT 0301.
           DISPLAY "ENTER PARA CONTINUAR" AT 0501.
           ACCEPT OMITTED AT 0521.
       END PROGRAM Faturas.
