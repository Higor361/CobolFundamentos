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
           SELECT FICHEIRO-CLIENTES ASSIGN TO "CLIENTES.DAT"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS NIF-CLIENTE
               FILE STATUS IS FS.
           SELECT CLIENTES-TEMP ASSIGN TO "CLIENTES.TMP"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS TMP-NIF
               FILE STATUS IS FS2.

       DATA DIVISION.
       FILE SECTION.
       FD FICHEIRO-CLIENTES.
       01 CLIENTE-REGISTO.
           05 NIF-CLIENTE        PIC 9(9).
           05 NOME-CLIENTE       PIC X(50).
           05 DATA-CLIENTE       PIC 9(8).

       FD CLIENTES-TEMP.
       01 CLIENTE-TEMP-REGISTO.
           05 TMP-NIF            PIC 9(9).
           05 TMP-NOME           PIC X(50).
           05 TMP-DATA           PIC 9(8).

       WORKING-STORAGE SECTION.
       77  IDX              PIC 9(3).
       77  IDX2             PIC 9(3).

       77  WRK-NOME         PIC X(50).

       77  WRK-DATA         PIC 9(8).
       01 WS-MENU.
           05 FILLER            PIC X(10) VALUE "91DIVOC - ".
           05 WS-OP             PIC X(30) VALUE SPACES.
       77 WS-NUML               PIC 9(3).
       77 WS-ESTADO             PIC X(30).
       77 FS                    PIC 9(2).
           88 FS-OK             VALUES ZEROS.
           88 FS-CANCEL         VALUE 99.
           88 FS-NAO-EXISTE     VALUE 35.
       77 FS2                   PIC 9(2).
       77 WS-REPETIR            PIC X.
           88 SIM               VALUES ARE "S", "s".
       77 WS-TECLA              PIC X.
       77 WS-FIM                PIC X VALUE "N".
       77 WS-CONTADOR           PIC 9(3) VALUE ZEROS.
       77 WS-LINHA              PIC 9(3).
       77 WS-CONFIRMA           PIC X.
       77 WS-ENCONTRADO         PIC X.
       77 WS-PROXIMA-ACAO         PIC X.
       77 WS-FIM-DO-PROGRAMA     PIC X.

       77 WRK-ENTER            PIC X.
       77 WRK-CONFIRMA PIC X(1).
       77 WRK-OPCAO-INICIAL     PIC 9 VALUE ZERO.
           88 SAIR              VALUE 0.
           88 CLIENTES          VALUE 1.
           88 FATURAS           VALUE 2.

       77 WRK-OPCAO-CLI         PIC 9 VALUE ZERO.
           88 VOLTA             VALUE 0.
           88 NOVO              VALUE 1.
           88 ALTERAR           VALUE 2.
           88 ELIMINAR          VALUE 3.
           88 LISTA             VALUE 4.
           88 ANTIGUIDADE        VALUE 5.
           88 EXPORTCLIENTES     VALUE 6.
       77 WRK-OPCAO-FAT         PIC 9 VALUE ZERO.
       77 DATA1                 PIC 9(8).
       77 MOSTRA-DATA           PIC 9(8).
       77 CLI-NIF               PIC 9(9).
       77 CLI-NOME              PIC X(50).
       77 CLI-DATA-CRIACAO      PIC 9(8).
       77 WRK-NIF               PIC 9(9).
       77 WRK-FLAG              PIC 9 VALUE ZERO.
       77 LINHA-HTML            PIC X(200).
       77 REGISTRO-HTML         PIC X(200).
       77  IDX              PIC 9(3).
       77  NLINHA           PIC 9(3).
       77  WRK-TOTAL        PIC 9(3) VALUE 0.
       01  TABELA-CLIENTES.
           05  TAB-NOME     OCCURS 100 TIMES PIC X(50).
           05  TAB-NIF      OCCURS 100 TIMES PIC 9(9).
           05  TAB-DATA     OCCURS 100 TIMES PIC 9(8).  *> ou X(10) se você preferir com "/"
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
           05 LINE 6 COLUMN 15 VALUE "****** GESTAO DE FATURAS *******".
           05 LINE 7 COLUMN 15 VALUE "1- CLIENTES".
           05 LINE 8 COLUMN 15 VALUE "2- FATURAS".
           05 LINE 9 COLUMN 15 VALUE "0- SAIR".
           05 LINE 10 COLUMN 15 VALUE"DIGITE SUA ESCOLHA: ".
           05 LINE 10 COLUMN PLUS 1 USING WRK-OPCAO-INICIAL AUTO.
      *----------------------------------------------------------------
           01 LAYOUT-GESTAO-CLIENTES.
           05 LINE 6 COLUMN 15 VALUE  "****** MENU DE CLIENTES *******".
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
           05 LINE 6 COLUMN 15 VALUE  "****** MENU DE FATURAS *******".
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
                       PERFORM CICLO-ANTIGUIDADE THRU FIM-ANTIGUIDADE
                   WHEN EXPORTCLIENTES
                       PERFORM EXPORTAR-CLIENTES-HTML
               END-EVALUATE
           END-PERFORM

           PERFORM FECHAR-FICHEIRO-CLIENTES
           MOVE 0 TO WRK-OPCAO-CLI
           MOVE SPACES TO WS-ESTADO WS-OP


      *INICIO-NOVO.

       DISPLAY CLS
       MOVE "INSERIR NOVO CLIENTE" TO WS-OP
       MOVE "INTRODUZA OS DADOS" TO WS-ESTADO
       DISPLAY LAYOUT-INICIAL

       DISPLAY "Nome do cliente: " AT LINE 10 COLUMN 10
       ACCEPT CLI-NOME

       DISPLAY "NIF (9 dígitos): " AT LINE 12 COLUMN 10
       ACCEPT CLI-NIF

       DISPLAY "Data de criação (YYYYMMDD): " AT LINE 14 COLUMN 10
       ACCEPT CLI-DATA-CRIACAO

        WRITE CLIENTE-REGISTO
        INVALID KEY
            DISPLAY "ERRO AO GRAVAR O CLIENTE!" AT LINE 16 COLUMN 10
        NOT INVALID KEY
            DISPLAY "Cliente gravado com sucesso!" AT LINE 16 COLUMN 10
      *CICLO-NOVO.

       DISPLAY CLS
       MOVE "INSERIR NOVO CLIENTE" TO WS-OP
       MOVE "INTRODUZA OS DADOS" TO WS-ESTADO
       DISPLAY LAYOUT-INICIAL

       DISPLAY "Nome do cliente: " AT LINE 10 COLUMN 10
       ACCEPT CLI-NOME

      *NIF-LOOP.
           DISPLAY "NIF (9 dígitos): " AT LINE 12 COLUMN 10
            ACCEPT CLI-NIF

            IF LENGTH OF CLI-NIF NOT = 9
            DISPLAY "ERRO: NIF deve ter exatamente 9 dígitos."
            AT LINE 13 COLUMN 10
            GO TO NIF-LOOP
           END-IF

           DISPLAY "Data de criação (YYYYMMDD): " AT LINE 14 COLUMN 10
           ACCEPT CLI-DATA-CRIACAO

      *CONFIRMAR-GRAVACAO.
           DISPLAY "Deseja gravar? (S/N): " AT LINE 16 COLUMN 10
            ACCEPT WS-CONFIRMA

           IF WS-CONFIRMA = "S" OR WS-CONFIRMA = "s"
           WRITE CLIENTE-REGISTO
           DISPLAY "Cliente gravado com sucesso!"
            AT LINE 18 COLUMN 10
           ELSE
              DISPLAY "Operação cancelada pelo usuário."
            AT LINE 18 COLUMN 10
           END-IF
      *FIM-NOVO.
      *CICLO-PRINCIPAL.
              EVALUATE WS-PROXIMA-ACAO
                WHEN "INICIO"
                  PERFORM BLOCO-INICIO
                WHEN "NOVO"
                  PERFORM BLOCO-NOVO
                WHEN "FIM-NOVO"
                PERFORM FIM-NOVO
               WHEN "SAIR"
                SET FIM-PROGRAMA TO TRUE
               WHEN OTHER
              DISPLAY "Ação desconhecida."
           END-EVALUATE.

       INICIO-ALTERAR.
            DISPLAY CLS
            MOVE "ALTERAR CLIENTE" TO WS-OP
            MOVE "INTRODUZA O NIF A ALTERAR" TO WS-ESTADO
            DISPLAY LAYOUT-INICIAL

            DISPLAY "Digite o NIF do cliente a alterar: "
            AT LINE 10 COLUMN 10
            ACCEPT WRK-NIF

            MOVE 0 TO WRK-FLAG

            OPEN I-O CLIENTES-FILE
            PERFORM UNTIL WRK-FLAG = 1
            READ CLIENTES-FILE AT END
            DISPLAY "Cliente não encontrado." AT LINE 12 COLUMN 10
            EXIT PERFORM
           NOT AT END
            IF CLI-NIF = WRK-NIF
                DISPLAY "Nome atual: " CLI-NOME AT LINE 13 COLUMN 10
                DISPLAY "Data atual: " CLI-DATA-CRIACAO
                AT LINE 14 COLUMN 10

                DISPLAY "Novo nome: " AT LINE 16 COLUMN 10
                ACCEPT NOME-CLIENTE
                DISPLAY "Nova data (YYYYMMDD): " AT LINE 17 COLUMN 10
                ACCEPT DATA-CLIENTE

                DISPLAY "Confirmar alteração (S/N): "
                AT LINE 19 COLUMN 10
                ACCEPT WS-CONFIRMA

                IF WS-CONFIRMA = "S" OR WS-CONFIRMA = "s"
                    REWRITE CLIENTE-REGISTO
                    DISPLAY "Cliente alterado com sucesso!"
                    AT LINE 20 COLUMN 10
                ELSE
                    DISPLAY "Alteração cancelada."
                    AT LINE 20 COLUMN 10
                END-IF
                MOVE 1 TO WRK-FLAG
            END-IF
           END-PERFORM
           CLOSE CLIENTES-FILE

       FIM-ALTERAR.

            OPEN EXTEND CLIENTES-FILE
            WRITE CLIENTE-REGISTO
            CLOSE CLIENTES-FILE

                DISPLAY "Cliente alterado com sucesso!"
                 ACCEPT WRK-ENTER

                MOVE "INICIO" TO WRK-PROXIMA-ACAO.




       CICLO-ALTERAR.
            MOVE SPACE TO WRK-ENCONTRADO
            SET EOF-FILE TO FALSE

            OPEN INPUT CLIENTES-FILE

            PERFORM UNTIL EOF-FILE OR WRK-ENCONTRADO = "S"
           READ CLIENTES-FILE
            AT END
                SET EOF-FILE TO TRUE
            NOT AT END
                IF NIF-CLIENTE = WRK-NIF-EDITAR
                    MOVE REGISTO-CLIENTE TO WRK-CLIENTE
                    MOVE "S" TO WRK-ENCONTRADO
                END-IF
             END-READ
            END-PERFORM

           CLOSE CLIENTES-FILE

           IF WRK-ENCONTRADO = "S"
           PERFORM EDITAR-CAMPOS
           PERFORM GRAVAR-ALTERACAO
            MOVE "FIM-ALTERAR" TO WRK-PROXIMA-ACAO
            ELSE
        DISPLAY "Cliente não encontrado." AT LINE 20 COLUMN 10
        ACCEPT WRK-ENTER

        OPEN I-O CLIENTES-TEMP

        IF FS2 = "00"
            MOVE "INICIO" TO WRK-PROXIMA-ACAO
        ELSE
            DISPLAY "ERRO AO ABRIR O FICHEIRO TEMPORÁRIO: " FS2
                AT LINE 22 COLUMN 10
            DISPLAY "Prima ENTER para terminar..." AT LINE 23 COLUMN 10
            ACCEPT WRK-ENTER
            MOVE "FIM" TO WRK-PROXIMA-ACAO
           END-IF

       EDITAR-CAMPOS.
                   DISPLAY "Nome atual: " WRK-CLI-NOME
                   DISPLAY "Novo nome: "
                   ACCEPT WRK-CLI-NOME
                   DISPLAY "Data atual: " WRK-CLI-DATA
                   DISPLAY "Nova data: "
                   ACCEPT WRK-CLI-DATA.

       GRAVAR-ALTERACAO.
           OPEN INPUT CLIENTES-FILE
           OPEN OUTPUT CLIENTES-TEMP

           PERFORM UNTIL EOF-FILE
           READ CLIENTES-FILE
            AT END
                SET EOF-FILE TO TRUE
            NOT AT END
                IF NIF-CLIENTE = WRK-NIF-EDITAR
                    WRITE REGISTO-CLIENTE FROM WRK-CLIENTE
                ELSE
                    WRITE REGISTO-CLIENTE
                END-IF
        END-READ
            END-PERFORM

           CLOSE CLIENTES-FILE
           CLOSE CLIENTES-TEMP

       *> Substituir ficheiro original pelo temporário
            CALL "CBL_DELETE_FILE" USING "clientes.dat"
            CALL "CBL_RENAME_FILE" USING "clientes-temp.dat" "clientes.dat"

           DISPLAY "Cliente alterado com sucesso!" AT LINE 20 COLUMN 10
           ACCEPT WRK-ENTER

           MOVE "INICIO" TO WRK-PROXIMA-ACAO

       BLOCO-INICIO.
                   MOVE "MENU INICIAL" TO WS-OP
                   MOVE "SELECIONE A SUA OPCAO" TO WS-ESTADO
                   DISPLAY LAYOUT-INICIAL.

       BLOCO-NOVO.
                   MOVE "NOVO CLIENTE" TO WS-OP
                   MOVE "INTRODUZA OS DADOS" TO WS-ESTADO
                   DISPLAY LAYOUT-INICIAL.

       FECHAR-FICHEIRO-CLIENTES.
                   CLOSE CLIENTES-FILE.

               CLOSE CLIENTES-FILE
               DISPLAY "Fim da listagem." AT LINE NLINHA + 2 COLUMN 5
               ACCEPT WS-REPETIR


       FIM-LISTAR.
                  DISPLAY "Listagem de clientes concluída."
                  DISPLAY "Prima ENTER para continuar..."
                  ACCEPT WRK-ENTER
                  MOVE "INICIO" TO WRK-PROXIMA-ACAO.

       INICIO-ELIMINAR.
              DISPLAY CLS
             MOVE "ELIMINAR CLIENTE" TO WS-OP
             MOVE "INTRODUZA O NIF DO CLIENTE A ELIMINAR" TO WS-ESTADO
             DISPLAY LAYOUT-INICIAL

            DISPLAY "NIF do cliente a eliminar: " AT LINE 10 COLUMN 10
            ACCEPT WRK-NIF

            MOVE 0 TO WRK-FLAG

             OPEN INPUT CLIENTES-FILE
             OPEN OUTPUT CLIENTES-TEMP

             PERFORM UNTIL FS = 1
             READ CLIENTES-FILE AT END
            MOVE 1 TO FS
            NOT AT END
            IF CLI-NIF NOT = WRK-NIF
                MOVE CLI-NOME         TO TMP-NOME
                MOVE CLI-NIF          TO TMP-NIF
                MOVE CLI-DATA-CRIACAO TO TMP-DATA
                WRITE CLIENTE-TEMP-REGISTO
            ELSE
            DISPLAY "Cliente encontrado: " CLI-NOME AT LINE 12 COLUMN 10
            DISPLAY "Deseja realmente eliminar este cliente? (S/N)"
             AT LINE 13 COLUMN 10
             ACCEPT WRK-CONFIRMA

            IF WRK-CONFIRMA = "S" OR WRK-CONFIRMA = "s"
            MOVE 1 TO WRK-FLAG  *> eliminar
            ELSE
              DISPLAY "Eliminação cancelada pelo usuário."
              AT LINE 15 COLUMN 10
              MOVE 2 TO WRK-FLAG  *> não elimina, mas evita mensagem de erro


            END-IF
           END-PERFORM

            CLOSE CLIENTES-FILE
            CLOSE CLIENTES-TEMP

           IF WRK-FLAG = 1
           IF WRK-FLAG = 1
               DISPLAY "Cliente eliminado com sucesso."
                      AT LINE 15 COLUMN 10
           ELSE
               IF WRK-FLAG NOT = 2
              DISPLAY "Cliente com o NIF informado não foi encontrado."
                          AT LINE 15 COLUMN 10
               END-IF
           END-IF
       VALIDAR-NIF.
            IF FUNCTION LENGTH(STRING TRIM(WRK-NIF)) NOT = 9
             DISPLAY "ERRO: NIF deve ter 9 dígitos." AT LINE 11 COLUMN 10
            GO TO INICIO-ELIMINAR
            END-IF



       FIM-ELIMINAR.
              DISPLAY "Cliente eliminado com sucesso."
              DISPLAY "Prima ENTER para continuar..."
              ACCEPT WRK-ENTER
              MOVE "INICIO" TO WRK-PROXIMA-ACAO.

       CICLO-ANTIGUIDADE.
              PERFORM CARREGAR-TABELA
              PERFORM ORDENAR-POR-DATA
              PERFORM MOSTRAR-ANTIGUIDADE

       MOSTRAR-ANTIGUIDADE.
           DISPLAY CLS
           MOVE "CLIENTES POR ANTIGUIDADE" TO WS-OP
           DISPLAY LAYOUT-INICIAL

            MOVE 5 TO NLINHA
           PERFORM VARYING IDX FROM 1 BY 1 UNTIL IDX > WRK-TOTAL
           DISPLAY TAB-NOME(IDX) AT LINE NLINHA COLUMN 5
           DISPLAY TAB-NIF(IDX)  AT LINE NLINHA COLUMN 40
           DISPLAY TAB-DATA(IDX) AT LINE NLINHA COLUMN 55
           ADD 1 TO NLINHA
           END-PERFORM

            ADD 2 TO NLINHA GIVING WS-LINHA
            DISPLAY "Pressione ENTER para voltar" AT LINE WS-LINHA COLUMN 5
            ACCEPT WS-REPETIR

       CARREGAR-TABELA.
           MOVE 1 TO WRK-TOTAL
           OPEN INPUT CLIENTES-FILE
           PERFORM UNTIL FS = 1
               READ CLIENTES-FILE
                   AT END
                       MOVE 1 TO FS
                   NOT AT END
                       MOVE CLI-NOME         TO TAB-NOME(WRK-TOTAL)
                       MOVE CLI-NIF          TO TAB-NIF(WRK-TOTAL)
                       MOVE CLI-DATA-CRIACAO TO TAB-DATA(WRK-TOTAL)
                       ADD 1 TO WRK-TOTAL
               END-READ
           END-PERFORM
           SUBTRACT 1 FROM WRK-TOTAL
             CLOSE CLIENTES-FILE
       ORDENAR-POR-DATA.
           PERFORM VARYING IDX FROM 1 BY 1 UNTIL IDX > WRK-TOTAL - 1
        PERFORM VARYING IDX2 FROM IDX + 1 BY 1 UNTIL IDX2 > WRK-TOTAL
            IF TAB-DATA(IDX2) < TAB-DATA(IDX)
                MOVE TAB-NOME(IDX) TO WRK-NOME
                MOVE TAB-NIF(IDX) TO WRK-NIF
                MOVE TAB-DATA(IDX) TO WRK-DATA

                MOVE TAB-NOME(IDX2) TO TAB-NOME(IDX)
                MOVE TAB-NIF(IDX2) TO TAB-NIF(IDX)
                MOVE TAB-DATA(IDX2) TO TAB-DATA(IDX)

                MOVE WRK-NOME TO TAB-NOME(IDX2)
                MOVE WRK-NIF TO TAB-NIF(IDX2)
                MOVE WRK-DATA TO TAB-DATA(IDX2)
            END-IF
             END-PERFORM


       FIM-ANTIGUIDADE.

              DISPLAY "Listagem por antiguidade concluída."
              DISPLAY "Prima ENTER para continuar..."
              ACCEPT WRK-ENTER
              MOVE "INICIO" TO WRK-PROXIMA-ACAO.




       INICIO-LISTAR-CLIENTE.
             DISPLAY CLS
             MOVE "LISTAGEM DE CLIENTES" TO WS-OP
                MOVE "TODOS OS REGISTOS" TO WS-ESTADO
              DISPLAY LAYOUT-INICIAL

               OPEN INPUT CLIENTES-FILE
            MOVE 5 TO NLINHA

              PERFORM UNTIL FS = 1
             READ CLIENTES-FILE AT END
            MOVE 1 TO FS
            NOT AT END
            DISPLAY CLI-NOME AT LINE NLINHA COLUMN 5
            DISPLAY CLI-NIF AT LINE NLINHA COLUMN 40
            DISPLAY CLI-DATA-CRIACAO AT LINE NLINHA COLUMN 55
            ADD 1 TO NLINHA
            END-PERFORM

            CLOSE CLIENTES-FILE
            DISPLAY "Fim da listagem." AT LINE NLINHA + 2 COLUMN 5
            ACCEPT WS-REPETIR


       FIM-LISTAR.
              DISPLAY "Listagem de clientes concluída."
              DISPLAY "Prima ENTER para continuar..."
              ACCEPT WRK-ENTER
              MOVE "INICIO" TO WRK-PROXIMA-ACAO.
       ABRIR-FICHEIRO.
                OPEN I-O CLIENTES-FILE
                IF FILE-STATUS-CLIENTES = "00"
                 MOVE "INICIO" TO WRK-PROXIMA-ACAO
               ELSE
               DISPLAY "ERRO AO ABRIR O FICHEIRO: " FILE-STATUS-CLIENTES
               DISPLAY "Prima ENTER para terminar..."
                ACCEPT WRK-ENTER
               MOVE "FIM" TO WRK-PROXIMA-ACAO.

       HTML-CLIENTE.
            STRING
              "    <tr>"                          DELIMITED SIZE
              "<td>" NIF           "</td>"       DELIMITED SIZE
              "<td>" NOME          "</td>"       DELIMITED SIZE
              "<td>" TELEFONE      "</td>"       DELIMITED SIZE
              "<td>" EMAIL         "</td>"       DELIMITED SIZE
              "<td>" DATA-CRIACAO  "</td>"       DELIMITED SIZE
              "</tr>"                            DELIMITED SIZE
             INTO LINHA-HTML
    .
             WRITE LINHA-HTML-OUT.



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

              CLOSE FICH-FATURA.
              DISPLAY "Ficheiro de faturas fechado com sucesso.".


       INICIO-NOVA-FAT.
               PERFORM ABRIR-FICH-FATURA
               PERFORM LER-DADOS-CLIENTE
               PERFORM GERAR-DADOS-FATURA
               PERFORM ESCREVER-FATURA
               PERFORM FIM-FATURA.




       CICLO-NOVA.
              MOVE SPACES TO DADOS-FATURA
              DISPLAY "===============================".
              DISPLAY "     CRIAÇÃO DE NOVA FATURA    ".
              DISPLAY "===============================".
              DISPLAY "NIF do Cliente: " WITH NO ADVANCING
           ACCEPT NIF-FATURA

              PERFORM PROCURAR-CLIENTE
               IF CLIENTE-ENCONTRADO
               DISPLAY "Número da Fatura: " WITH NO ADVANCING
              ACCEPT NUMERO-FATURA
              DISPLAY "Data da Fatura (AAAAMMDD): " WITH NO ADVANCING
               ACCEPT DATA-FATURA
            DISPLAY "Valor Total da Fatura: " WITH NO ADVANCING
            ACCEPT VALOR-FATURA

              MOVE NIF-FATURA       TO REG-FATURA-NIF
              MOVE NUMERO-FATURA    TO REG-FATURA-NUM
              MOVE DATA-FATURA      TO REG-FATURA-DATA
              MOVE VALOR-FATURA     TO REG-FATURA-VALOR

              MOVE "S" TO CONFIRMACAO
            DISPLAY "Confirmar gravação (S/N)? " WITH NO ADVANCING
             ACCEPT CONFIRMACAO

               IF CONFIRMACAO = "S"
            WRITE REG-FATURA
            DISPLAY "Fatura gravada com sucesso."
              ELSE
            DISPLAY "Gravação cancelada pelo utilizador."
            END-IF
            ELSE
            DISPLAY "Cliente com NIF indicado não encontrado."
            END-IF.


       FIM-NOVA-FAT.
             CLOSE FICHEIRO-FATURAS
             DISPLAY "Registo de fatura concluído."
             PERFORM MENU.



       INICIO-ALTERAR-FATURA.

             OPEN I-O FICHEIRO-FATURAS
              IF FILE-STATUS = '35'  *> ficheiro não existe
             DISPLAY "Ficheiro de faturas não encontrado."
             PERFORM MENU
              ELSE
               DISPLAY "Introduza o número da fatura a alterar: "
             ACCEPT WS-NUMERO-FATURA
             PERFORM CICLO-ALTERAR-FATURA
           END-IF.

       CICLO-ALTERAR-FATURA.
            READ FICHEIRO-FATURAS
             INVALID KEY
            DISPLAY "Fatura não encontrada."
            CLOSE FICHEIRO-FATURAS
            PERFORM MENU
             NOT INVALID KEY
            IF WS-NUMERO-FATURA = FATURA-NUMERO
                DISPLAY "Fatura encontrada."
                DISPLAY "Dados atuais:"
                DISPLAY "Número: " FATURA-NUMERO
                DISPLAY "Data: " FATURA-DATA
                DISPLAY "Valor: " FATURA-VALOR

                DISPLAY "Introduza a nova data: "
                ACCEPT FATURA-DATA

                DISPLAY "Introduza o novo valor: "
                ACCEPT FATURA-VALOR

                REWRITE FICHEIRO-FATURAS
                    INVALID KEY
                        DISPLAY "Erro ao gravar a alteração."
                    NOT INVALID KEY
                        DISPLAY "Fatura alterada com sucesso."
                END-READ

                CLOSE FICHEIRO-FATURAS
                PERFORM MENU
            ELSE
                PERFORM CICLO-ALTERAR-FATURA
            END-IF
        END-READ.

       FIM-ALTERAR-FATURA.
               CLOSE FICHEIRO-FATURAS
               DISPLAY "Alteração da fatura concluída."
            PERFORM MENU.


       INICIO-ELIMINAR-FATURA.
              OPEN I-O FICHEIRO-FATURAS
              DISPLAY "Introduza o código da fatura a eliminar: "
              ACCEPT CODIGO-FATURA
              PERFORM CICLO-ELIMINAR-FATURA

       FIM-ELIMINAR-FATURA.
             CLOSE FICHEIRO-FATURAS
             DISPLAY "Eliminação da fatura concluída."


       INICIO-LISTAR-FATURA.
              OPEN INPUT FICHEIRO-FATURAS
              DISPLAY "Listagem de faturas iniciada."
    .

       FIM-LISTAR-FATURA.
             CLOSE FICHEIRO-FATURAS
             DISPLAY "Listagem de faturas concluída."


       INICIO-TOTAIS.
            MOVE 0 TO TOTAL-VALOR-FATURAS
            MOVE 0 TO CONTADOR-FATURAS
            OPEN INPUT FICHEIRO-FATURAS

       FIM-TOTAIS.
            CLOSE FICHEIRO-FATURAS
            DISPLAY "Número total de faturas: " CONTADOR-FATURAS
            DISPLAY "Valor total das faturas: " TOTAL-VALOR-FATURAS
    .


       INICIO-FATURAS-PAGAS.
           OPEN INPUT FICHEIRO-FATURAS
           MOVE 0 TO CONTADOR-FATURAS-PAGAS
           MOVE 0 TO TOTAL-VALOR-FATURAS-PAGAS
           PERFORM CICLO-FATURAS-PAGAS
    .



       FIM-FATURAS-PAGAS.
            CLOSE FICHEIRO-FATURAS
           DISPLAY "Total de faturas pagas: " CONTADOR-FATURAS-PAGAS
           DISPLAY "Valor total das faturas pagas: " TOTAL-VALOR-FATURAS-PAGAS
    .




       INICIO-FATURAS-DIV.
            OPEN INPUT FICHEIRO-FATURAS
            MOVE 0 TO CONTADOR-FATURAS-DIV
            MOVE 0 TO TOTAL-VALOR-FATURAS-DIV
            DISPLAY "Iniciando listagem de faturas em dívida..."
    .



       ABRIR-FICHEIRO2.
            OPEN I-O CLIENTES-FILE
            IF FILE-STATUS NOT = "00"
            DISPLAY "Erro ao abrir ficheiro de faturas."
            PERFORM FIM-PROGRAMA
             END-IF
    .




       END PROGRAM 0808_FINAL.
