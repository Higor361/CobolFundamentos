      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0808_FATURAS.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT OPTIONAL FICHTML ASSIGN "FATURAS.HTML"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OPTIONAL FIC ASSIGN TO "FATURAS.DAT"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS NUMERO-FATURA
               FILE STATUS IS FS.

       DATA DIVISION.
       FILE SECTION.
       FD FIC.
       01 REGISTO.
           05 NUMERO-FATURA        PIC X(10).
           05 DATA-FATURA          PIC 9(8).
           05 PRAZO-PAGAMENTO      PIC 99.
           05 VALOR-FATURA         PIC 9(6)V99.
           05 PAGO                 PIC X.
               88 PAGO-SIM        VALUE 'S'.
               88 PAGO-NAO        VALUE 'N'.
           05 NIF-CLIENTE          PIC 9(9).

       FD FICHTML.
       01 REGISTOHTML.
           05 DETALHE              PIC X(200).

       WORKING-STORAGE SECTION.
       77 FS                       PIC X(2).
       77 OPCAO                    PIC 9.
           88 VALIDAR-OPCAO        VALUES 0 THRU 6.
       77 EXISTE                   PIC X.
       77 LINHA                    PIC 9(2).
       77 DATA-FORMATADA           PIC X(10).
       01 DATA-SISTEMA.
           05 ANO                  PIC 9999.
           05 MES                  PIC 99.
           05 DIA                  PIC 99.

       SCREEN SECTION.
       01 CLS                      BLANK SCREEN.
       01 MENU.
           05 COL 1 VALUE "0808_Cobol"                        LINE 1.
           05 COL 1 VALUE "Tarefa_03"                         LINE 2.
           05 COL 1 VALUE "Sablimpa, Lda."                    LINE 3.
           05 COL 1 VALUE "Gestao de Faturas"                 LINE 5.
           05 COL 1 VALUE "1 - Registar Fatura"               LINE 7.
           05 COL 1 VALUE "2 - Consultar Fatura"              LINE 8.
           05 COL 1 VALUE "3 - Alterar Fatura"                LINE 9.
           05 COL 1 VALUE "4 - Eliminar Fatura"               LINE 10.
           05 COL 1 VALUE "5 - Listagem de Faturas"           LINE 11.
           05 COL 1 VALUE "6 - Exportar para HTML"            LINE 12.
           05 COL 1 VALUE "0 - Sair"                          LINE 13.
           05 COL 1 VALUE "[ ] Digite sua opcao"              LINE 15.

       01 LISTAGEM.
           05 COL 1 VALUE "LISTAGEM DE FATURAS"                LINE 1.
           05 COL 1 VALUE "NUMERO DATA VALOR PAGO NIF"         LINE 3.
           05 COL 1 VALUE "----------------------------------" LINE 4.

       PROCEDURE DIVISION.
       ENTRADA.
           ACCEPT DATA-SISTEMA FROM DATE.
           MOVE FUNCTION CONCATENATE(DIA, '/', MES, '/', ANO)
               TO DATA-FORMATADA.
           OPEN I-O FIC.
           PERFORM INICIO THRU FIM UNTIL OPCAO = 0.

       INICIO.
           DISPLAY CLS.
           DISPLAY MENU.
           PERFORM WITH TEST AFTER UNTIL VALIDAR-OPCAO
               ACCEPT OPCAO AT 1502
               IF (NOT VALIDAR-OPCAO) THEN
                   DISPLAY "OPCAO INVALIDA !" AT 1701
                       FOREGROUND-COLOR 4 HIGHLIGHT
               ELSE
                   DISPLAY " " ERASE EOL AT 1701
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
                   CLOSE FIC
                   STOP RUN
           END-EVALUATE.
       FIM.
           EXIT.

       ADICIONAR.
           DISPLAY CLS.
           DISPLAY "REGISTAR FATURA" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0101.
           DISPLAY "NUMERO FATURA:" AT 0301.
           ACCEPT NUMERO-FATURA AT 0316.
           DISPLAY "DATA (AAAAMMDD):" AT 0501.
           ACCEPT DATA-FATURA AT 0516.
           DISPLAY "PRAZO PAGAMENTO:" AT 0701.
           ACCEPT PRAZO-PAGAMENTO AT 0716.
           DISPLAY "VALOR FATURA:" AT 0901.
           ACCEPT VALOR-FATURA AT 0916.
           DISPLAY "PAGO (S/N):" AT 1101.
           ACCEPT PAGO AT 1116.
           DISPLAY "NIF CLIENTE:" AT 1301.
           ACCEPT NIF-CLIENTE AT 1316.

           MOVE "N" TO EXISTE.
           WRITE REGISTO
               INVALID KEY MOVE "S" TO EXISTE
           END-WRITE.
           IF (EXISTE = "S") THEN
               DISPLAY "NUMERO FATURA JA EXISTE !" FOREGROUND-COLOR 4
                   HIGHLIGHT AT 1501
           ELSE
               DISPLAY "FATURA REGISTADA !" FOREGROUND-COLOR 2
                   HIGHLIGHT AT 1501
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR !" AT 1701.
           ACCEPT OMITTED AT 1721.

       CONSULTAR.
           DISPLAY CLS.
           DISPLAY "CONSULTAR FATURA" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0101.
           DISPLAY "NUMERO FATURA:" AT 0301.
           ACCEPT NUMERO-FATURA AT 0316.

           MOVE "S" TO EXISTE.
           READ FIC
               INVALID KEY MOVE "N" TO EXISTE
           END-READ.
           IF (EXISTE = "N") THEN
               DISPLAY "FATURA NAO ENCONTRADA" FOREGROUND-COLOR 4
                   HIGHLIGHT AT 0501
           ELSE
               DISPLAY "DATA: " AT 0501
               DISPLAY FUNCTION CONCATENATE(
                   DATA-FATURA(7:2), '/', DATA-FATURA(5:2), '/',
                   DATA-FATURA(1:4)) AT 0507
               DISPLAY "VALOR: " VALOR-FATURA AT 0701
               DISPLAY "PAGO: " PAGO AT 0901
               DISPLAY "NIF: " NIF-CLIENTE AT 1101
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR" AT 1301.
           ACCEPT OMITTED AT 1321.

       ALTERAR.
           DISPLAY CLS.
           DISPLAY "ALTERAR FATURA" FOREGROUND-COLOR 3 HIGHLIGHT AT 0101.
           DISPLAY "NUMERO FATURA:" AT 0301.
           ACCEPT NUMERO-FATURA AT 0316.

           MOVE "S" TO EXISTE.
           READ FIC
               INVALID KEY MOVE "N" TO EXISTE
           END-READ.
           IF (EXISTE = "N") THEN
               DISPLAY "FATURA NAO ENCONTRADA" FOREGROUND-COLOR 4
                   HIGHLIGHT AT 0501
           ELSE
               DISPLAY "DATA ATUAL: " AT 0501
               DISPLAY FUNCTION CONCATENATE(
                   DATA-FATURA(7:2), '/', DATA-FATURA(5:2), '/',
                   DATA-FATURA(1:4)) AT 0513
               DISPLAY "NOVA DATA (AAAAMMDD):" AT 0701
               ACCEPT DATA-FATURA AT 0721

               DISPLAY "VALOR ATUAL: " VALOR-FATURA AT 0901
               DISPLAY "NOVO VALOR:" AT 1101
               ACCEPT VALOR-FATURA AT 1113

               DISPLAY "PAGO ATUAL: " PAGO AT 1301
               DISPLAY "NOVO PAGO (S/N):" AT 1501
               ACCEPT PAGO AT 1518

               REWRITE REGISTO
                   INVALID KEY DISPLAY "ERRO AO ALTERAR !" AT 1701
               END-REWRITE
               DISPLAY "FATURA ALTERADA COM SUCESSO!" AT 1901
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR" AT 2101.
           ACCEPT OMITTED AT 2121.

       ELIMINAR.
           DISPLAY CLS.
           DISPLAY "ELIMINAR FATURA" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0101.
           DISPLAY "NUMERO FATURA:" AT 0301.
           ACCEPT NUMERO-FATURA AT 0316.

           MOVE "S" TO EXISTE.
           DELETE FIC
               INVALID KEY MOVE "N" TO EXISTE
           END-DELETE.
           IF EXISTE = "N" THEN
               DISPLAY "FATURA NAO ENCONTRADA" FOREGROUND-COLOR 4
                   HIGHLIGHT AT 0501
           ELSE
               DISPLAY "FATURA ELIMINADA COM SUCESSO!" AT 0501
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR !" AT 0701.
           ACCEPT OMITTED AT 0721.

       LISTAR.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           MOVE 5 TO LINHA.
           MOVE SPACES TO NUMERO-FATURA.
           MOVE "S" TO EXISTE.
           START FIC KEY >= NUMERO-FATURA
               INVALID KEY MOVE "N" TO EXISTE
           END-START.
           IF (EXISTE = "N") THEN
               DISPLAY "NAO EXISTEM FATURAS!" FOREGROUND-COLOR 4
                   HIGHLIGHT AT LINE LINHA COL 1
           ELSE
               PERFORM UNTIL FS = "10"
                   READ FIC NEXT RECORD
                       AT END
                           CONTINUE
                       NOT AT END
                           DISPLAY NUMERO-FATURA LINE LINHA COL 1
                           DISPLAY FUNCTION CONCATENATE(
                               DATA-FATURA(7:2), '/', DATA-FATURA(5:2),
                               '/', DATA-FATURA(1:4))
                               LINE LINHA COL 12
                           DISPLAY VALOR-FATURA LINE LINHA COL 23
                           DISPLAY PAGO LINE LINHA COL 32
                           DISPLAY NIF-CLIENTE LINE LINHA COL 37
                           ADD 1 TO LINHA
                   END-READ
               END-PERFORM
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR !" LINE LINHA COL 1.
           ACCEPT OMITTED LINE LINHA COL 21.

       EXPORTAR-HTML.
           DISPLAY CLS.
           DISPLAY "EXPORTAR PARA HTML" FOREGROUND-COLOR 2 HIGHLIGHT
           AT 0101.
           OPEN OUTPUT FICHTML.

           STRING "<HTML><HEAD><TITLE>FATURAS SABLIMPAL</TITLE></HEAD>"
               DELIMITED BY SIZE
               "<BODY><H1>LISTA DE FATURAS<HR>"
               DELIMITED BY SIZE
               "<TABLE BORDER=1>"
               DELIMITED BY SIZE
               "<TR><TH>NUMERO</TH><TH>DATA</TH><TH>VALOR</TH>"
               DELIMITED BY SIZE
               "<TH>PAGO</TH><TH>NIF</TH></TR>"
               DELIMITED BY SIZE
               INTO REGISTOHTML.
           WRITE REGISTOHTML.

           MOVE SPACES TO NUMERO-FATURA.
           MOVE "S" TO EXISTE.
           START FIC KEY >= NUMERO-FATURA
               INVALID KEY MOVE "N" TO EXISTE
           END-START.
           IF (EXISTE = "N") THEN
               DISPLAY "NAO EXISTEM FATURAS!" FOREGROUND-COLOR 4
                   HIGHLIGHT AT 0301
           ELSE
               PERFORM UNTIL FS = "10"
                   READ FIC NEXT RECORD
                       AT END
                           CONTINUE
                       NOT AT END
                           STRING "<TR><TD>" NUMERO-FATURA "</TD>"
                               DELIMITED BY SIZE
                               "<TD>" DATA-FATURA(7:2) "/"
                               DATA-FATURA(5:2) "/"
                               DATA-FATURA(1:4) "</TD>"
                               DELIMITED BY SIZE
                               "<TD>" VALOR-FATURA "</TD>"
                               DELIMITED BY SIZE
                               "<TD>" PAGO "</TD>"
                               DELIMITED BY SIZE
                               "<TD>" NIF-CLIENTE "</TD></TR>"
                               DELIMITED BY SIZE
                               INTO REGISTOHTML
                           WRITE REGISTOHTML
                   END-READ
               END-PERFORM
           END-IF.

           MOVE "</TABLE></BODY></HTML>" TO REGISTOHTML.
           WRITE REGISTOHTML.
           CLOSE FICHTML.
           DISPLAY "HTML GERADO COM SUCESSO!" AT 0301.
           DISPLAY "ENTER PARA CONTINUAR" AT 0501.
           ACCEPT OMITTED AT 0521.

       END PROGRAM 0808_FATURAS.
