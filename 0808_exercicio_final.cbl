      ******************************************************************
      * Author: CRMV
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0808_FINAL.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.

       DATA DIVISION.
       FILE SECTION.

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
       77 WRK-TOTAL                 PIC 9(5).
       77 WRK-TOTAL-SAIDA           PIC Z(5).99.
       77 WRK-FLAG                  PIC 9 VALUE 0.
       77 WRK-CONFIRMA              PIC X.
           88 VALIDA-WRK-CONFIRMA VALUE "S", "s","N", "n".
       77 DATA1                     PIC 9(8).
       77 DATA2                     PIC 9(8).
       77 MOSTRA-DATA PIC XXXX/XX/XX.
       77 WS-REPETIR                PIC X.
           88 SIM                   VALUES ARE 'S','s'.
       77 NLINHA                    PIC 9(3).
       COPY SCREENIO.
       SCREEN SECTION.
       01 LAYOUT-INICIAL.
           05 PARTE-1.
               10 BLANK SCREEN.
               10 LINE 01 COLUMN 01 ERASE EOL BACKGROUND-COLOR 1.
               10 LINE WS-NUML ERASE EOL BACKGROUND-COLOR 1.
           05 CABECALHO.
               10 LINE  01 COLUMN 01 PIC X(50) FROM WS-MENU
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
      *----------------------------------------------------------------
           01 LAYOUT-GESTAO-CLIENTES.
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
      *----------------------------------------------------------------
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
      *----------------------------------------------------------------

      *----------------------------------------------------------------

       PROCEDURE DIVISION.
           INICIO-PROGRAMA.
           SET ENVIRONMENT 'COB_SCREEN_EXCEPTIONS' TO 'Y'.
           SET ENVIRONMENT 'COB_SCREEN_ESC' TO 'Y'.
           SET ENVIRONMENT 'ESCDELAY' TO '25'.
           PERFORM ABRIR-FICHEIRO
           PERFORM ABRIR-FICHEIRO2
           ACCEPT DATA1 FROM DATE YYYYMMDD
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
               DISPLAY MOSTRA-DATA FOREGROUND-COLOR 6 AT 0270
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
       FIM.
      *------------------------------CLIENTES---------------------------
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

                   WHEN EXPORTCLIENTES
                       PERFORM HTML-CLIENTE
                   WHEN VOLTA
                       PERFORM INICIO-PROGRAMA THRU FIM
               END-EVALUATE
           END-PERFORM.

       FIM-CLIENTE.
           MOVE "Fim da Gestão de Clientes.menu principal ..."
           TO WS-ESTADO.
           DISPLAY WS-ESTADO.

           MOVE SPACES TO WS-OP.
           MOVE 0 TO WRK-OPCAO-CLI.

           CONTINUE.

       INICIO-NOVO.
           DISPLAY "Cadastro de Novo Cliente" UPON CONSOLE.
           DISPLAY "---------------------------" UPON CONSOLE.


           DISPLAY "Digite o NIF: " UPON CONSOLE.
           ACCEPT CLIENTE-NIF.


            START CLIENTES KEY IS EQUAL TO CLIENTE-NIF
            INVALID KEY
            DISPLAY "Cliente inexistente. Prosseguindo com a inclusão..."
              NOT INVALID KEY
             DISPLAY "Cliente já existe! Operação cancelada."
             PERFORM FIM-NOVO
             EXIT PARAGRAPH.
           END-START.

            * Solicita e capta os demais dados
           DISPLAY "Digite o Nome: " UPON CONSOLE.
            ACCEPT CLIENTE-NOME.

           DISPLAY "Digite a Data de Admissao (DD/MM/AAAA): " UPON CONSOLE.
             ACCEPT CLIENTE-DATA-ADM.

           DISPLAY "Digite o Email: " UPON CONSOLE.
           ACCEPT CLIENTE-EMAIL.


           WRITE CLIENTE-REGISTO.
           IF RETURN-CODE NOT = 0
            DISPLAY "Erro na gravação do cliente!"
                ELSE
            DISPLAY "Cliente inserido com sucesso!" UPON CONSOLE.

           PERFORM FIM-NOVO.

       CICLO-NOVO.
            MOVE "S" TO WS-REPETIR.
            PERFORM UNTIL WS-REPETIR NOT = "S"
        PERFORM INICIO-NOVO THRU FIM-NOVO
            DISPLAY "Deseja incluir outro cliente? (S/N): " UPON CONSOLE
        ACCEPT WS-REPETIR
           END-PERFORM.


       FIM-NOVO.
           MOVE "Cadastro concluído. Voltando ao menu..." TO WS-ESTADO.
           DISPLAY WS-ESTADO UPON CONSOLE.

            * Reinicializa os campos para uma nova entrada;
             MOVE SPACES TO CLIENTE-NIF.
             MOVE SPACES TO CLIENTE-NOME.
             MOVE SPACES TO CLIENTE-DATA-ADM.
             MOVE SPACES TO CLIENTE-EMAIL.

           CONTINUE.

       INICIO-ALTERAR.

       CICLO-ALTERAR.

       FIM-ALTERAR.
       INICIO-ELIMINAR.

       FIM-ELIMINAR.

       CICLO-ANTIGUIDADE.

       FIM-ANTIGUIDADE.

       INICIO-LISTAR-CLIENTE.

       FIM-LISTAR.
       ABRIR-FICHEIRO.

       HTML-CLIENTE.

      *--------------------------FATURAS-------------------------------
       INICIO-FATURA.
           PERFORM UNTIL VOLTA-FAT
               DISPLAY CLS
               MOVE 0 TO WRK-OPCAO-FAT
               MOVE "MENU FATURA" TO WS-OP
               MOVE "SELECIONE A SUA OPCAO" TO WS-ESTADO
               DISPLAY LAYOUT-INICIAL
               DISPLAY MOSTRA-DATA FOREGROUND-COLOR 3 AT 0270
               ACCEPT LAYOUT-GESTAO-FATURAS
               EVALUATE TRUE
                   WHEN NOVA
                       PERFORM INICIO-NOVA-FAT THRU FIM-NOVA-FAT
                   WHEN ALTERAR-FAT
                  PERFORM INICIO-ALTERAR-FATURA THRU FIM-ALTERAR-FATURA
                   WHEN ELIMINAR-FAT
                 PERFORM INICIO-ELIMINAR-FATURA THRU FIM-ELIMINAR-FATURA
                   WHEN LISTA-FAT
                     PERFORM INICIO-LISTAR-FATURA THRU FIM-LISTAR-FATURA
                   WHEN TOTAISMENSAIS
                     PERFORM INICIO-TOTAIS THRU FIM-TOTAIS
                   WHEN FATURASPAGAS
                     PERFORM INICIO-FATURAS-PAGAS THRU FIM-FATURAS-PAGAS
                   WHEN EXPORTFATURAS

                   WHEN VOLTA-FAT
                       PERFORM INICIO-PROGRAMA THRU FIM
               END-EVALUATE
           END-PERFORM.
       FIM-FATURA.
       INICIO-NOVA-FAT.

       CICLO-NOVA.

       FIM-NOVA-FAT.
       INICIO-ALTERAR-FATURA.

       CICLO-ALTERAR-FATURA.

       FIM-ALTERAR-FATURA.
       INICIO-ELIMINAR-FATURA.

       FIM-ELIMINAR-FATURA.
       INICIO-LISTAR-FATURA.

       FIM-LISTAR-FATURA.
       INICIO-TOTAIS.

       FIM-TOTAIS.
       INICIO-FATURAS-PAGAS.

       FIM-FATURAS-PAGAS.
       INICIO-FATURAS-DIV.

       ABRIR-FICHEIRO2.


       END PROGRAM 0808_FINAL.
