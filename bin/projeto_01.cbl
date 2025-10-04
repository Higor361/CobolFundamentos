      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID.projeto_01.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CLIENTES ASSIGN TO 'CLIENTES.DAT'
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS CLI-NIF

               FILE STATUS IS FS.
           SELECT FATURAS ASSIGN TO 'FATURAS.DAT'
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS FAT-NUMERO
               OPTIONAL
               FILE STATUS IS FS2.
           SELECT CLIENTES-EXPORT ASSIGN TO "CLIENTES.TXT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT FATURAS-EXPORT ASSIGN TO "FATURAS.TXT"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD CLIENTES.
       01 CLIENTE-REGISTRO.
           05 CLI-NIF              PIC 9(9).
           05 CLI-NOME             PIC X(50).
           05 CLI-DATA-ADMISSAO    PIC 9(8).
           05 CLI-EMAIL            PIC X(50).

       FD FATURAS.
       01 FATURA-REGISTRO.
           05 FAT-NUMERO           PIC 9(6).
           05 FAT-DATA             PIC 9(8).
           05 FAT-PRAZO            PIC 9(8).
           05 FAT-VALOR            PIC 9(8)V99.
           05 FAT-PAGO             PIC X.
               88 PAGO             VALUE "S".
               88 NAO-PAGO         VALUE "N".
           05 FAT-CLI-NIF          PIC 9(9).

       FD CLIENTES-EXPORT.
       01 CLIENTE-EXPORT-REG       PIC X(117).

       FD FATURAS-EXPORT.
       01 FATURA-EXPORT-REG        PIC X(117).

       WORKING-STORAGE SECTION.
       01 WS-MENU.
           05 FILLER PIC X(10) VALUE "91DIVOC - ".
           05 WS-OP PIC X(30) VALUE SPACES.
       77 WS-NUML                   PIC 9(3).
       77 WS-ESTADO                 PIC X(30).
       77 FS                        PIC 9(2).
           88 FS-OK                 VALUES ZEROS.
           88 FS-CANCEL             VALUE 99.
           88 FS-NAO-EXISTE         VALUE 35.
       77 FS2                       PIC 9(2).
           88 FS2-OK                VALUES ZEROS.
           88 FS2-CANCEL            VALUE 99.
           88 FS2-NAO-EXISTE        VALUE 35.
       77 WRK-OPCAO-INICIAL         PIC 9 VALUE 9.
           88 CLIENTES              VALUE IS 1.
           88 FATURAS               VALUE IS 2.
           88 SAIR                  VALUE IS 0.
       77 WRK-OPCAO-CLI             PIC 9 VALUE 9.
           88 NOVO                  VALUE IS 1.
           88 ALTERAR               VALUE IS 2.
           88 ELIMINAR              VALUE IS 3.
           88 LISTA                 VALUE IS 4.
           88 ANTIGUIDADE           VALUE IS 5.
           88 EXPORTCLIENTES        VALUE IS 6.
           88 VOLTA                 VALUE IS 0.
       77 WRK-OPCAO-FAT             PIC 9 VALUE 9.
           88 NOVA                  VALUE IS 1.
           88 ALTERAR-FAT           VALUE IS 2.
           88 ELIMINAR-FAT          VALUE IS 3.
           88 LISTA-FAT             VALUE IS 4.
           88 TOTAISMENSAIS         VALUE IS 5.
           88 FATURASPAGAS          VALUE IS 6.
           88 FATURASDIVIDAS        VALUE IS 7.
           88 EXPORTFATURAS         VALUE IS 8.
           88 VOLTA-FAT             VALUE IS 0.
       77 WRK-DIF                   PIC 9(3).
       77 WRK-MES                   PIC 9(2).
       77 WRK-NIF                   PIC 9(9).
       77 WRK-TOTAL                 PIC 9(8)V99.
       77 WRK-TOTAL-SAIDA           PIC Z(8).99.
       77 WRK-FLAG                  PIC 9 VALUE 0.
       77 WRK-CONFIRMA              PIC X.
           88 VALIDA-WRK-CONFIRMA   VALUE "S", "s","N", "n".
       77 DATA1                     PIC 9(8).
       77 DATA2                     PIC 9(8).
       77 MOSTRA-DATA               PIC XXXX/XX/XX.
       77 WS-REPETIR                PIC X.
           88 SIM                   VALUES ARE 'S','s'.
       77 NLINHA                    PIC 9(3).
       77 WRK-ENTER                 PIC X.
       77 WRK-EMAIL                 PIC X(50).
       77 WRK-PROXNUM-FAT           PIC 9(6) VALUE 1.

       COPY SCREENIO.

       SCREEN SECTION.
       01 LAYOUT-INICIAL.
           05 PARTE-1.
               10 BLANK SCREEN.
               10 LINE 01 COLUMN 01 ERASE EOL BACKGROUND-COLOR 1.
               10 LINE WS-NUML ERASE EOL BACKGROUND-COLOR 1.
           05 CABECALHO.
               10 LINE 01 COLUMN 01 PIC X(50) FROM WS-MENU
               HIGHLIGHT FOREGROUND-COLOR 6 BACKGROUND-COLOR 1.
           05 ESTADO.
               10 LINE WS-NUML COLUMN 2 ERASE EOL PIC X(30)
               FROM WS-ESTADO HIGHLIGHT FOREGROUND-COLOR 6
               BACKGROUND-COLOR 1.

       01 CLS BLANK SCREEN.

       01 LAYOUT-MENU FOREGROUND-COLOR 6.
           05 LINE 6 COLUMN 15 VALUE  "******GESTAO DE FATURAS*******".
           05 LINE 7 COLUMN 15 VALUE  "1- CLIENTES".
           05 LINE 8 COLUMN 15 VALUE  "2- FATURAS".
           05 LINE 9 COLUMN 15 VALUE  "0- SAIR".
           05 LINE 10 COLUMN 15 VALUE "DIGITE SUA ESCOLHA: ".
           05 LINE 10 COLUMN PLUS 1 USING WRK-OPCAO-INICIAL AUTO.

       01 LAYOUT-GESTAO-CLIENTES FOREGROUND-COLOR 6.
           05 LINE 6 COLUMN 15 VALUE  "******MENU DE CLIENTES*******".
           05 LINE 7 COLUMN 15 VALUE  "1- NOVO".
           05 LINE 8 COLUMN 15 VALUE  "2- ALTERAR".
           05 LINE 9 COLUMN 15 VALUE  "3- ELIMINAR".
           05 LINE 10 COLUMN 15 VALUE "4- LISTAGEM GERAL".
           05 LINE 11 COLUMN 15 VALUE "5- ANTIGUIDADE DE CLIENTE".
           05 LINE 12 COLUMN 15 VALUE "6- EXPORTAR DADOS".
           05 LINE 13 COLUMN 15 VALUE "0- VOLTAR MENU INICIAL".
           05 LINE 15 COLUMN 15 VALUE "DIGITE SUA ESCOLHA: ".
           05 LINE 15 COLUMN PLUS 1 USING WRK-OPCAO-CLI AUTO.

       01 LAYOUT-GESTAO-FATURAS FOREGROUND-COLOR 3.
           05 LINE 6 COLUMN 15 VALUE  "******MENU DE FATURAS*******".
           05 LINE 7 COLUMN 15 VALUE  "1- NOVA FATURA".
           05 LINE 8 COLUMN 15 VALUE  "2- ALTERAR FATURA".
           05 LINE 9 COLUMN 15 VALUE  "3- ELIMINAR FATURA".
           05 LINE 10 COLUMN 15 VALUE "4- LISTAGEM GERAL".
           05 LINE 11 COLUMN 15 VALUE "5- TOTAIS MENSAIS".
           05 LINE 12 COLUMN 15 VALUE "6- FATURAS PAGAS".
           05 LINE 13 COLUMN 15 VALUE "7- FATURAS EM DIVIDA".
           05 LINE 14 COLUMN 15 VALUE "8- EXPORTAR DADOS".
           05 LINE 15 COLUMN 15 VALUE "0- MENU INICIAL".
           05 LINE 17 COLUMN 15 VALUE "DIGITE SUA ESCOLHA: ".
           05 LINE 17 COLUMN PLUS 1 USING WRK-OPCAO-FAT AUTO.

       PROCEDURE DIVISION.
       INICIO-PROGRAMA.
           SET ENVIRONMENT 'COB_SCREEN_EXCEPTIONS' TO 'Y'.
           SET ENVIRONMENT 'COB_SCREEN_ESC' TO 'Y'.
           SET ENVIRONMENT 'ESCDELAY' TO '25'.
           PERFORM ABRIR-FICHEIRO.
           PERFORM ABRIR-FICHEIRO2.
           ACCEPT DATA1 FROM DATE YYYYMMDD.
           MOVE DATA1 TO MOSTRA-DATA.
           ACCEPT WS-NUML FROM LINES.
           DISPLAY CLS.
           PERFORM UNTIL SAIR
               MOVE 0 TO WRK-OPCAO-INICIAL
               MOVE 9 TO WRK-OPCAO-CLI
               MOVE 9 TO WRK-OPCAO-FAT
               MOVE "MENU INICIAL" TO WS-OP
               MOVE "SELECIONE A SUA OPCAO" TO WS-ESTADO
               DISPLAY LAYOUT-INICIAL
               DISPLAY MOSTRA-DATA AT 0270
               ACCEPT LAYOUT-MENU
               EVALUATE TRUE
                   WHEN CLIENTES
                       PERFORM INICIO-CLIENTE THRU FIM-CLIENTE
                   WHEN FATURAS
                       PERFORM INICIO-FATURA THRU FIM-FATURA
                   WHEN SAIR
                       STOP RUN
               END-EVALUATE
           END-PERFORM.

       INICIO-CLIENTE.
           PERFORM UNTIL VOLTA
               DISPLAY CLS
               MOVE 0 TO WRK-OPCAO-CLI
               MOVE "MENU CLIENTE" TO WS-OP
               MOVE "SELECIONE A SUA OPCAO" TO WS-ESTADO
               DISPLAY LAYOUT-INICIAL
               DISPLAY MOSTRA-DATA AT 0270
               ACCEPT LAYOUT-GESTAO-CLIENTES
               EVALUATE TRUE
                   WHEN NOVO
                       PERFORM INICIO-NOVO THRU FIM-NOVO
                   WHEN ALTERAR
                       PERFORM INICIO-ALTERAR THRU FIM-ALTERAR
                   WHEN ELIMINAR
                       PERFORM INICIO-ELIMINAR THRU FIM-ELIMINAR
                   WHEN LISTA
                       PERFORM INICIO-LISTAR-CLIENTE THRU FIM-LISTAR
                   WHEN ANTIGUIDADE
                       PERFORM CICLO-ANTIGUIDADE THRU FIM-ANTIGUIDADE
                   WHEN EXPORTCLIENTES
                       PERFORM HTML-CLIENTE
                   WHEN VOLTA
                       EXIT PERFORM
               END-EVALUATE
           END-PERFORM.

       FIM-CLIENTE.
           MOVE "MENU INICIAL" TO WS-OP.
           MOVE "SELECIONE A SUA OPCAO" TO WS-ESTADO.
           DISPLAY LAYOUT-INICIAL.
           DISPLAY CLS.

       INICIO-FATURA.
           PERFORM UNTIL VOLTA-FAT
               DISPLAY CLS
               MOVE 0 TO WRK-OPCAO-FAT
               MOVE "MENU FATURA" TO WS-OP
               MOVE "SELECIONE A SUA OPCAO" TO WS-ESTADO
               DISPLAY LAYOUT-INICIAL
               DISPLAY MOSTRA-DATA AT 0270
               ACCEPT LAYOUT-GESTAO-FATURAS
               EVALUATE TRUE
                   WHEN NOVA
                       PERFORM INICIO-NOVA-FAT THRU FIM-NOVA-FAT
                   WHEN ALTERAR-FAT
                       PERFORM INICIO-ALTERAR-FATURA
                           THRU FIM-ALTERAR-FATURA
                   WHEN ELIMINAR-FAT
                       PERFORM INICIO-ELIMINAR-FATURA
                           THRU FIM-ELIMINAR-FATURA
                   WHEN LISTA-FAT
                       PERFORM INICIO-LISTAR-FATURA
                           THRU FIM-LISTAR-FATURA
                   WHEN TOTAISMENSAIS
                       PERFORM INICIO-TOTAIS THRU FIM-TOTAIS
                   WHEN FATURASPAGAS
                       PERFORM INICIO-FATURAS-PAGAS
                           THRU FIM-FATURAS-PAGAS
                   WHEN FATURASDIVIDAS
                       PERFORM INICIO-FATURAS-DIV
                           THRU FIM-FATURAS-DIV
                   WHEN EXPORTFATURAS
                       PERFORM HTML-FATURA
                   WHEN VOLTA-FAT
                       EXIT PERFORM
               END-EVALUATE
           END-PERFORM.

       FIM-FATURA.
           MOVE "MENU INICIAL" TO WS-OP.
           MOVE "SELECIONE A SUA OPCAO" TO WS-ESTADO.
           DISPLAY LAYOUT-INICIAL.
           DISPLAY CLS.

       INICIO-NOVO.
           DISPLAY CLS.
           MOVE "INSERIR NOVO CLIENTE" TO WS-OP.
           MOVE "INTRODUZA OS DADOS" TO WS-ESTADO.
           DISPLAY LAYOUT-INICIAL.

           DISPLAY "Nome do cliente: " AT LINE 10 COLUMN 10.
           ACCEPT CLI-NOME.

           PERFORM UNTIL WRK-FLAG = 1
               DISPLAY "NIF (9 dígitos): " AT LINE 12 COLUMN 10
               ACCEPT CLI-NIF
               IF FUNCTION LENGTH(FUNCTION TRIM(CLI-NIF)) = 9
                   MOVE 1 TO WRK-FLAG
               ELSE
                   DISPLAY "ERRO: NIF deve ter exatamente 9 dígitos."
                       AT LINE 13 COLUMN 10
                   ACCEPT WRK-ENTER
                   DISPLAY "                                      "
                       AT LINE 13 COLUMN 10
               END-IF
           END-PERFORM.
           MOVE 0 TO WRK-FLAG.

           DISPLAY "Email: " AT LINE 14 COLUMN 10.
           ACCEPT CLI-EMAIL.

           ACCEPT DATA1 FROM DATE YYYYMMDD.
           MOVE DATA1 TO CLI-DATA-ADMISSAO.

           DISPLAY "Data de Admissão: " AT LINE 16 COLUMN 10.
           MOVE CLI-DATA-ADMISSAO TO MOSTRA-DATA.
           DISPLAY MOSTRA-DATA AT LINE 16 COLUMN 27.

           DISPLAY "Deseja gravar? (S/N): " AT LINE 18 COLUMN 10.
           ACCEPT WRK-CONFIRMA.

           IF WRK-CONFIRMA = "S" OR WRK-CONFIRMA = "s"
               WRITE CLIENTE-REGISTRO
                   INVALID KEY
                       DISPLAY "ERRO AO GRAVAR CLIENTE!"
                           AT LINE 20 COLUMN 10
                   NOT INVALID KEY
                       DISPLAY "Cliente gravado com sucesso!"
                           AT LINE 20 COLUMN 10
           ELSE
               DISPLAY "Operação cancelada pelo usuário."
                   AT LINE 20 COLUMN 10
           END-IF.
           ACCEPT WRK-ENTER.

       FIM-NOVO.
           EXIT.

       ABRIR-FICHEIRO.
           OPEN I-O CLIENTES
           IF FS-NAO-EXISTE
               OPEN OUTPUT CLIENTES
               CLOSE CLIENTES
               OPEN I-O CLIENTES
           END-IF.

       ABRIR-FICHEIRO2.
           OPEN I-O FATURAS
           IF FS2-NAO-EXISTE
               OPEN OUTPUT FATURAS
               CLOSE FATURAS
               OPEN I-O FATURAS
           END-IF.
