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
           SELECT OPTIONAL FICTXT ASSIGN "ALUNOS.TXT"
           ORGANISATION IS LINE SEQUENTIAL.

           SELECT OPTIONAL FICCSV ASSIGN "ALUNOS.CSV"
           ORGANISATION IS LINE SEQUENTIAL.

           SELECT OPTIONAL FICHTML ASSIGN "ALUNOS.HTML"
           ORGANISATION IS LINE SEQUENTIAL.



           SELECT OPTIONAL FIC  ASSIGN TO "ALUNOS.DATA"
           ORGANISATION IS INDEXED
           ACCESS MODE IS DYNAMIC
           RECORD KEY IS NUMERO-ALUNO
           FILE STATUS IS FS.
       DATA DIVISION.
       FILE SECTION.
       FD FIC.
       01 REGISTO.
           05 NUMERO-ALUNO      PIC 99.
           05 NOME-ALUNO       PIC X(30).
       FD FICTXT.
       01 REGISTOTXT.
           05 NUMERO-ALUNO-TXT   PIC 99.
           05 NOME-ALUNO-TXT    PIC X(30).

        FD FICCSV.
        01 REGISTOCSV.
           05 NUMERO-ALUNO-CSV    PIC 99.
           05 SEPARADOR           PIC X.
           05 NOME-ALUNO-CSV      PIC X(30).
        FD FICHTML.
       01 REGISTOHTML.
           05 DETALHE             PIC X(100).




       WORKING-STORAGE SECTION.
       77 FS                     PIC X(2).
       77 OPCAO                  PIC 9.
           88 VALIDAR-OPCAO VALUES 1 THRU 9.
       77 EXISTE                  PIC X.
       77 LINHA                   PIC 9(2).
       SCREEN SECTION.
       01 CLS BLANK SCREEN.
       01 MENU.
           05 COL 1 VALUES "GESTAO DE ALUNOS"                  LINE 1.
           05 COL 1 VALUES "1-(C) REATE (NOVO ALUNO)"          LINE 3.
           05 COL 1 VALUES "2-(R) EAD(CONSULTAR ALUNO)"        LINE 4.
           05 COL 1 VALUES "3-(U) UPDATE (ALTERAR ALUNO) "     LINE 5.
           05 COL 1 VALUES "4-(D) DELETE (ELIMINAR ALUNOS)"    LINE 6.
           05 COL 1 VALUES "5-(L) ISTAGEM (LISTAGEM ALUNOS)"   LINE 7.
           05 COL 1 VALUES "6 EXPORTAR PARA TXT "              LINE 8.
           05 COL 1 VALUES "7 EXPORTAR PARA CSV "              LINE 9.
           05 COL 1 VALUES "8 EXPORTAR PARA HTML"              LINE 10.
           05 COL 1 VALUES "9 TERMINAR "                       LINE 11.
           05 COL 1 VALUES "[ ]DIGITE SUA OPCAO"               LINE 13.
       01 LISTAGEM.
           05 COL 1 VALUES "LISTAGEM DE ALUNOS"                LINE 1.
           05 COL 1 VALUES "NUMERO NOME       "                LINE 3.
           05 COL 1 VALUES "---------------------------------" LINE 4.

       PROCEDURE DIVISION.
       ENTRADA.
           OPEN I-O FIC.
           PERFORM INICIO THRU FIM UNTIL OPCAO=6.

       INICIO.
           DISPLAY CLS.
           DISPLAY MENU.
           PERFORM WITH TEST AFTER UNTIL VALIDAR-OPCAO
                ACCEPT OPCAO AT 1302
                IF (NOT VALIDAR-OPCAO) THEN
                    DISPLAY "OPACAO INVALIDA !" AT 1501
                    FOREGROUND-COLOR 4 HIGHLIGHT
                    ELSE
                        DISPLAY "  " ERASE EOL AT 1501
                        END-IF
           END-PERFORM.
           EVALUATE OPCAO
               WHEN 1 PERFORM ADICIONAR
               WHEN 2 PERFORM CONSULTAR
               WHEN 3 PERFORM ALTERAR
               WHEN 4 PERFORM ELIMINAR
               WHEN 5 PERFORM LISTAR
               WHEN 6 PERFORM EXPORTAR-TXT
               WHEN 7 PERFORM EXPORTAR-CSV
               WHEN 9

                   CLOSE FIC
                   STOP RUN
           END-EVALUATE.
       FIM.
           EXIT.
       ADICIONAR.
           DISPLAY CLS.
           DISPLAY "(C)REAT - NOVO ALUNO" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0101.
           DISPLAY "NUMERO DO ALUNO:"  AT 0301
           ACCEPT NUMERO-ALUNO         AT 0317
           DISPLAY "  NOME DO ALUNO:"  AT 0501
           ACCEPT NOME-ALUNO           AT 0517
      *VER SE O NUMERO DO ALUNO JA EXISTE
           MOVE "N" TO EXISTE.
           WRITE REGISTO
              INVALID KEY MOVE "S" TO EXISTE
           END-WRITE.
           IF (EXISTE="S") THEN
               DISPLAY "NUMERO DE LAUNO JA EXISTE !" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0701
           ELSE
               DISPLAY "REGISTRO INSERIDO !" FOREGROUND-COLOR 2
               HIGHLIGHT AT 0701
           END-IF.
           DISPLAY "ENTER PARA CONTINUAR !" AT 0901.
               ACCEPT OMITTED AT 0921.
       CONSULTAR.
           DISPLAY CLS.
           DISPLAY "(R) - CONSULTAR ALUNO" FOREGROUND-COLOR 3 HIGHLIGHT
           AT 0101.
           DISPLAY "NUMERO DO ALUNO:"  AT 0301
           ACCEPT NUMERO-ALUNO         AT 0317
      *VER SE O NUMERO DO ALUNO EXISTE.
       MOVE "S" TO EXISTE.
       READ FIC
           INVALID KEY MOVE "N" TO EXISTE
           END-READ.
           IF (EXISTE= "N") THEN
               DISPLAY "NUMERO DO ALUNO INEXISTENTE" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0501
           ELSE
                DISPLAY FUNCTION CONCATENATE ("NOME:" ,NOME-ALUNO)
                AT 0501
                END-IF.
           DISPLAY "ENTER PARA CONTINUAR" AT 0701.
           ACCEPT OMITTED AT 0721.
       ALTERAR.
            DISPLAY CLS.
           DISPLAY "(U)PDATE -ALTERAR ALUNO" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0101.
           DISPLAY "NUMERO DO ALUNO:"  AT 0301
           ACCEPT NUMERO-ALUNO         AT 0317
      *VER SE O NUMERO EXISTE
            MOVE "S" TO EXISTE.
            READ FIC
            INVALID KEY MOVE "N" TO EXISTE
            END-READ.
                IF (EXISTE="N") THEN
              DISPLAY "NUMERO DO ALUNO NAO EXISTE" FOREGROUND-COLOR 4
              HIGHLIGHT AT 0501
           ELSE
                  DISPLAY FUNCTION CONCATENATE("NOME:", NOME-ALUNO)
                  AT 0501
                  DISPLAY "DIGITE NOVO NOME:" AT 0701
                  ACCEPT NOME-ALUNO           AT 0717
                  REWRITE REGISTO
                  INVALID KEY DISPLAY "ERRO !!" AT 0901
                  END-REWRITE
                END-IF.
                      DISPLAY "ENTER PARA CONTINUAR" AT 1101.
           ACCEPT OMITTED AT 1121.
       ELIMINAR.
           DISPLAY CLS.
           DISPLAY "(D)ELETE ELIMINAR  ALUNO" FOREGROUND-COLOR 3
           HIGHLIGHT AT 0101.
           DISPLAY "NUMERO DO ALUNO:"  AT 0301
           ACCEPT NUMERO-ALUNO         AT 0317
      *VER SE O NUMERO DO ALUNO EXISTE
           MOVE "S" TO EXISTE.
           DELETE FIC
           INVALID KEY MOVE "N" TO EXISTE
           END-DELETE.
               IF EXISTE= "N" THEN
              DISPLAY "NUMERO DE ALUNO NAO EXISTE" FOREGROUND-COLOR  4
              HIGHLIGHT AT 0501
              ELSE
                  DISPLAY "REGISTO ELIMINADO! "AT 0501
                  END-IF.
                      DISPLAY "ENTER PARA CONTINUAR !" AT 0701.
                      ACCEPT OMITTED AT 0721.
       LISTAR.
           DISPLAY CLS.
           DISPLAY LISTAGEM.
           MOVE 5 TO LINHA.
           MOVE 0 TO NUMERO-ALUNO.
           MOVE "S" TO EXISTE.
           START FIC KEY >= NUMERO-ALUNO
                INVALID KEY MOVE "N" TO EXISTE
           END-START.
               IF (EXISTE="N") THEN
                   DISPLAY "NAO EXISTEM REGISTOS!!!" FOREGROUND-COLOR 4
                   HIGHLIGHT AT LINE LINHA COL 1
              ELSE
                  PERFORM UNTIL FS="10"
                   READ FIC NEXT RECORD
                   AT END
                   CONTINUE
                   NOT AT END
                   DISPLAY NUMERO-ALUNO LINE LINHA COL 3
                   DISPLAY NOME-ALUNO LINE LINHA COL 7
                   ADD 1 TO LINHA
                   END-PERFORM

           END-IF.
                DISPLAY "ENTER PARA CONTINUAR !" LINE LINHA COL 1.
                      ACCEPT OMITTED LINE LINHA COL 21.

       EXPORTAR-TXT.
           DISPLAY CLS.
           DISPLAY "EXPORTAR-TXT" AT 0101.

           MOVE 0 TO NUMERO-ALUNO.
           MOVE "S" TO EXISTE.
           START FIC KEY >= NUMERO-ALUNO
                INVALID KEY MOVE "N" TO EXISTE
           END-START.
               IF (EXISTE="N") THEN
                   DISPLAY "NAO EXISTEM REGISTOS!!!" FOREGROUND-COLOR 4
                   HIGHLIGHT AT LINE LINHA COL 1
              ELSE
                  OPEN OUTPUT FICTXT
                  PERFORM UNTIL FS="10"
                   READ FIC NEXT RECORD
                   AT END
                   CONTINUE
                   NOT AT END
                  MOVE NUMERO-ALUNO TO NUMERO-ALUNO-TXT
                  MOVE NOME-ALUNO TO NOME-ALUNO-TXT
                  WRITE REGISTOTXT

                   END-PERFORM
                   CLOSE FICTXT
           END-IF.
                DISPLAY "ENTER PARA CONTINUAR !" AT 0301.
                      ACCEPT OMITTED AT 0321.
       EXPORTAR-CSV.
            DISPLAY CLS.
           DISPLAY "EXPORTAR-CSV" AT 0101.

           MOVE 0 TO NUMERO-ALUNO.
           MOVE "S" TO EXISTE.
           START FIC KEY >= NUMERO-ALUNO
                INVALID KEY MOVE "N" TO EXISTE
           END-START.
               IF (EXISTE="N") THEN
                   DISPLAY "NAO EXISTEM REGISTOS!!!" FOREGROUND-COLOR 4
                   HIGHLIGHT AT LINE LINHA COL 1
              ELSE
                  OPEN OUTPUT FICCSV
                  PERFORM UNTIL FS="10"
                   READ FIC NEXT RECORD
                   AT END
                   CONTINUE
                   NOT AT END
                  MOVE NUMERO-ALUNO TO NUMERO-ALUNO-CSV
                  MOVE ";" TO SEPARADOR
                  MOVE NOME-ALUNO TO NOME-ALUNO-CSV
                  WRITE REGISTOCSV

                   END-PERFORM
                   CLOSE FICCSV
           END-IF.
                DISPLAY "ENTER PARA CONTINUAR !" AT 0301.
                      ACCEPT OMITTED AT 0321.
       END PROGRAM 0808_FICIDX.
