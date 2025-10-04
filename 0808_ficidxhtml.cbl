      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0808_FICIDX.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT OPTIONAL FIC ASSIGN TO "FATURA.DAT"
           ORGANISATION IS INDEXED
           ACCESS MODE IS DYNAMIC
           RECORD KEY IS NUMERO-FATURA
           FILE STATUS IS FS.


           SELECT OPTIONAL FICHTML ASSIGN "FATURA.HTML"
           ORGANIZATION IS LINE SEQUENTIAL.


       DATA DIVISION.
       FILE SECTION.
       FD FIC.
       01 REGISTO.
           05 NUMERO-FATURA            PIC 9(2).
           05 DATA-FATURA.
              10 DIA                   PIC 99.
              10 MES                   PIC 99.
              10 ANO                   PIC 9999.
           05 PRAZO-DE-PAGAMENTO       PIC 99.
           05 VALOR-DA-FATURA          PIC ZZz,z9.
           05 PAGO                     PIC X.
              88 ESTA-PAGO            VALUE "S".
              88 NAO-ESTA-PAGO        VALUE "N".
           05 NIF-DO-CLIENTE           PIC 9(9).

       FD FICHTML.
       01 REGISTOHTML.
           05 DETALHE                  PIC X(200).

       WORKING-STORAGE SECTION.
       77 FS                          PIC X(02).
       77 OPCAO                       PIC 9.
           88 VALIDAR-OPCAO  VALUES 1 THRU 7.
       77 EXISTE                      PIC X.
       77 LINHA                       PIC 9(02).
       77 WS-DATA                     PIC X(10).
       77 WS-VALOR-FORMATADO         PIC ZZZ.ZZ9,99.
       77 WS-MASCARA                 PIC X(03) VALUE "R$ ".

       SCREEN SECTION.
       01 CLS BLANK SCREEN.
       01 MENU.
           05 COL 1 VALUES "------------------------------"     LINE 1.
           05 COL 1 VALUES "       GESTAO DE FATURAS"          LINE 2.
           05 COL 1 VALUES "------------------------------"    LINE 3.
           05 COL 1 VALUES " 1 Registar fatura "               LINE 4.
           05 COL 1 VALUES " 2 Consultar fatura "              line 5.
           05 COL 1 VALUES " 3 Alterar fatura "                LINE 6.
           05 COL 1 VALUES " 4 Eliminar fatura"                line 7.
           05 col 1 values " 5 Listagem de faturas "           line 8.
           05 col 1 values " 6 Exportar para HTML"             LINE 9.
           05 COL 1 VALUES " 7 SAIR"                           LINE 10.
           05 COL 1 VALUES "[ ] DIGITE A SUA OPCAO"            LINE 11.
       01 LISTAGEM.
           05 COL 1 VALUES "-------------------------------"   LINE 1.
           05 COL 1 VALUES "CONSULTAR FATURA"                  LINE 2.
           05 COL 1 VALUES "LISTAGEM  "                        LINE 3.
           05 COL 1 VALUES "ALTERAR FATURA       "             LINE 4.
           05 COL 1 VALUES "ELIMINAR FATURA      "             LINE 5.
           05 COL 1 VALUES "LISTAGEM DE FATURAS  "             LINE 6.
           05 COL 1 VALUES "-------------------------------"   LINE 7.
       PROCEDURE DIVISION.
       ENTRADA.
           OPEN I-O FIC.
           PERFORM INICIO THRU FIM UNTIL OPCAO=7.
       INICIO.
           DISPLAY CLS.
           DISPLAY MENU.
           PERFORM WITH TEST AFTER UNTIL VALIDAR-OPCAO
               ACCEPT OPCAO AT 1102
               IF(NOT VALIDAR-OPCAO) THEN
                   DISPLAY "OPCAO INVALIDA !" AT 1501
                   FOREGROUND-COLOR 4 HIGHLIGHT
               ELSE
                   DISPLAY " " ERASE EOL AT 1501
               END-IF
           END-PERFORM.
           EVALUATE OPCAO
               WHEN 1 PERFORM ADICIONAR
               WHEN 2 PERFORM CONSULTAR
               WHEN 3 PERFORM ALTERAR
               WHEN 4 PERFORM ELIMINAR
               WHEN 5 PERFORM LISTAR
               WHEN 6 PERFORM EXPORTAR-HTML
               WHEN 7
                   CLOSE FIC
                   STOP RUN
           END-EVALUATE.
       FIM.
           EXIT.
       ADICIONAR.
           DISPLAY CLS.
           DISPLAY "(C)REATE - NOVA FATURA" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0101.
           DISPLAY "NUMERO FATURA:"   AT 0301.
           ACCEPT NUMERO-FATURA       AT 0317.
           DISPLAY "DATA:" AT 0501.
           DISPLAY "DIA (DD):" AT 0601.
           ACCEPT DIA AT 0610.
           DISPLAY "MES (MM):" AT 0701.
           ACCEPT MES AT 0710.
           DISPLAY "ANO (AAAA):" AT 0801.
           ACCEPT ANO AT 0812.
           DISPLAY "PRAZO PAGAMENTO (DIAS):" AT 0901.
           ACCEPT PRAZO-DE-PAGAMENTO  AT 0924.
           DISPLAY "VALOR DA FATURA:" AT 1001.
           ACCEPT VALOR-DA-FATURA     AT 1018.
           DISPLAY "PAGO (S/N):"      AT 1101.
           ACCEPT PAGO                AT 1112.
           DISPLAY "NIF DO CLIENTE:"  AT 1201.
           ACCEPT NIF-DO-CLIENTE      AT 1217.
      *VER SE A FATURA JA EXISTE.
           MOVE "N" TO EXISTE.
           WRITE REGISTO
               INVALID KEY MOVE "S" TO EXISTE
           END-WRITE.
           IF (EXISTE="S") THEN
               DISPLAY "NUMERO DA FATURA EXISTE !" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0701
           ELSE
              DISPLAY "REGISTO INSERIDO !" FOREGROUND-COLOR 2
              HIGHLIGHT AT 1401
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR" AT 1601.
           ACCEPT OMITTED AT 1621.
       CONSULTAR.
           DISPLAY CLS.
           DISPLAY "(R)EAD - CONSULTAR FATURA" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0101.
           DISPLAY "NUMERO DA FATURA:" AT 0301.
           ACCEPT NUMERO-FATURA       AT 0320.
      * VER SE A FATURA EXISTE
           MOVE "S" TO EXISTE.
           READ FIC
               INVALID KEY MOVE "N" TO EXISTE
           END-READ.
           IF (EXISTE="N") THEN
               DISPLAY "NUMERO DA FATURA NAO EXISTE" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0501
           ELSE
               DISPLAY "DADOS DA FATURA:" AT 0501
               DISPLAY FUNCTION CONCATENATE("Numero: ", NUMERO-FATURA)
               AT 0701
               STRING DIA DELIMITED BY SIZE
                      "/" DELIMITED BY SIZE
                      MES DELIMITED BY SIZE
                      "/" DELIMITED BY SIZE
                      ANO DELIMITED BY SIZE
                      INTO WS-DATA
               DISPLAY FUNCTION CONCATENATE("Data: ", WS-DATA)
               AT 0801
               DISPLAY FUNCTION CONCATENATE("Prazo de Pagamento: ",
               PRAZO-DE-PAGAMENTO, " dias")
               AT 0901
            DISPLAY FUNCTION CONCATENATE("Valor: R$ ", VALOR-DA-FATURA)
               AT 1001
               DISPLAY FUNCTION CONCATENATE("Pago: ", PAGO)
               AT 1101
           DISPLAY FUNCTION CONCATENATE("NIF do Cliente: ",
            NIF-DO-CLIENTE)
               AT 1201
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR" AT 1401.
           ACCEPT OMITTED AT 1421.
       ALTERAR.
           DISPLAY CLS.
           DISPLAY "(U)PDATE - ALTERAR ALUNO" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0101.
           DISPLAY "NUMERO DA FATURA:" AT 0301.
           ACCEPT NUMERO-FATURA       AT 0317.
      * VER SE O NUMERO DE ALUNO EXISTE
           MOVE "S" TO EXISTE.
           READ FIC
               INVALID KEY MOVE "N" TO EXISTE
           END-READ.
           IF (EXISTE="N") THEN
               DISPLAY "FATURA NAO EXISTE" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0501
           ELSE
               DISPLAY FUNCTION CONCATENATE("NUMERO:", DATA-FATURA)
               AT 0501
               DISPLAY "DIGITE NOVO NOME:" AT 0701
               ACCEPT NUMERO-FATURA            AT 0718
               REWRITE REGISTO
                   INVALID KEY DISPLAY "ERRO !!!" AT 0901
               END-REWRITE
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR" AT 1101.
           ACCEPT OMITTED AT 1121.
       ELIMINAR.
           DISPLAY CLS.
           DISPLAY "(D)ELETE - ELIMINAR FATURA" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0101.
           DISPLAY "NUMERO FATURA:" AT 0301.
           ACCEPT NUMERO-FATURA        AT 0317.
      * VER SE A FATURA EXISTE
           MOVE "S" TO EXISTE.
           DELETE FIC
               INVALID KEY MOVE "N" TO EXISTE
           END-DELETE.
           IF EXISTE="N" THEN
               DISPLAY "NUMERO FATURA NAO EXISTE" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0501
           ELSE
              DISPLAY "REGISTO ELIMINADO!" AT 0501
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR" AT 1401.
           ACCEPT OMITTED AT 1421.
       LISTAR.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           DISPLAY "Num   Data       Valor R$     Pago   NIF" LINE 4.
           DISPLAY "----------------------------------------" LINE 5.
           MOVE 6 TO LINHA.
           MOVE 0 TO NUMERO-FATURA.
           MOVE "S" TO EXISTE.
           START FIC KEY >= NUMERO-FATURA
               INVALID KEY MOVE "N" TO EXISTE
           END-START.
           IF (EXISTE="N") THEN
               DISPLAY "NAO EXISTEM REGISTOS !!!" FOREGROUND-COLOR 4
               HIGHLIGHT AT LINE LINHA COL 1
           ELSE
               PERFORM UNTIL FS="10"
                   READ FIC NEXT RECORD
                   AT END
                   CONTINUE
                   NOT AT END
                   STRING DIA DELIMITED BY SIZE
                          "/" DELIMITED BY SIZE
                          MES DELIMITED BY SIZE
                          "/" DELIMITED BY SIZE
                          ANO DELIMITED BY SIZE
                          INTO WS-DATA
                   MOVE VALOR-DA-FATURA TO WS-VALOR-FORMATADO
                   DISPLAY NUMERO-FATURA    LINE LINHA COL 1
                   DISPLAY WS-DATA          LINE LINHA COL 7
                   DISPLAY WS-MASCARA       LINE LINHA COL 18
                   DISPLAY WS-VALOR-FORMATADO LINE LINHA COL 21
                   DISPLAY PAGO             LINE LINHA COL 33
                   DISPLAY NIF-DO-CLIENTE   LINE LINHA COL 40
                   ADD 1 TO LINHA
               END-PERFORM
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR" LINE LINHA COL 1.
           ACCEPT OMITTED LINE LINHA COL 21.
       EXPORTAR-HTML.
           DISPLAY CLS.
           DISPLAY "EXPORTAR PARA HTML" FOREGROUND-COLOR 2 HIGHLIGHT
           AT 0101.
           OPEN OUTPUT FICHTML.
           STRING "<BODY><H1>LISTA DE FATURA </H1><HR>"
                   DELIMITED BY SIZE
                   "<TABLE BORDER=1>" DELIMITED BY SIZE
                   "<TR><TH>DATA</TH>" DELIMITED BY SIZE
                   "<TH>NOME</TH></TR>" DELIMITED BY SIZE
                   INTO REGISTOHTML.
           WRITE REGISTOHTML.
           MOVE LOW-VALUES TO REGISTOHTML
           MOVE "S" TO EXISTE.
           START FIC KEY IS NOT LESS THAN NUMERO-FATURA
               INVALID KEY MOVE "N" TO EXISTE
           END-START.
           IF (EXISTE="N") THEN
               DISPLAY "NAO EXISTEM REGISTOS !!!" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0301
           ELSE

               PERFORM UNTIL FS="10"
                   READ FIC NEXT RECORD
                   AT END
                   CONTINUE
                   NOT AT END
                   STRING "<TR><TD>" DELIMITED BY SIZE
                   DATA-FATURA "</TD>" DELIMITED BY SIZE
                   "<TD>" DELIMITED BY SIZE
                   NUMERO-FATURA"</TD></TR>" DELIMITED BY SIZE
                   INTO REGISTOHTML
                   WRITE REGISTOHTML
                END-PERFORM
                MOVE "</TABLE></BODY>" TO REGISTOHTML
           END-IF.
           CLOSE FICHTML.
           DISPLAY "ENTER PARA CONTINUAR" AT 0301.
           ACCEPT OMITTED AT 0321

            STOP RUN.
       END PROGRAM 0808_FICIDX.
