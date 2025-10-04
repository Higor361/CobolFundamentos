      ******************************************************************
      * Uma empresa pretende calcular o salário de um dado vendedor em função da
      * comissão e do salário base. O salário base é obtido em função dos anos de casa. Para
      * uma antiguidade inferior a 5 anos o vencimento base é 800 €, entre 5 e 10, 1000 € e
      * superior a 10, 1200 €. Para o cálculo da comissão é levado em conta o volume de
      *vendas sabendo que:
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T05.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 ANTIGUIDADE              PIC 9(02).
           88 VALIDAR-ANTIGUIDADE  VALUES 0 THRU 47.
       77 VENDAS                   PIC 9(06)V99.
       77 SALARIO-BASE             PIC 9(06)V99.
       77 COMISSAO                 PIC 9(06)V99.
       77 SEGURANCA-SOCIAL         PIC 9(06)V99.
       77 IRS                      PIC 9(06)V99.
       77 SALARIO-FINAL            PIC 9(06)V99.
       77 SALARIO-LIQUIDO          PIC 9(06)V99.
       77 TOTAL-DESCONTOS          PIC 9(06)V99.
       77 TEMP                     PIC X(02).
       77 TEMP-1                   PIC X(09).
       77 MES                      PIC 9(02).
           88 VALIDAR-MES          VALUES 1 THRU 12.
       77 REPETIR                  PIC A.
           88 VALIDAR-REPETIR      VALUES "s","S","n","N".
       77 SAIDA                    PIC ZZZ,ZZ9.99.
       SCREEN SECTION.
       01 LIMPAR-ECRAN             BLANK SCREEN.

       01 LAYOUT.
           05 COL 5 VALUES "      ANOS DE CASA:" LINE 1.
           05 COL 5 VALUES "               MES:" LINE 2.
           05 COL 5 VALUES "  VOLUME DE VENDAS:" LINE 3.
           05 COL 5 VALUES "   VENCIMENTO BASE:" LINE 4.
           05 COL 5 VALUES "    VALOR COMISSAO:" LINE 5.
           05 COL 5 VALUES "             TOTAL:" LINE 6.
           05 COL 5 VALUES "  SEGURANCA SOCIAL:" LINE 7.
           05 COL 5 VALUES "               IRS:" LINE 8.
           05 COL 5 VALUES "         DESCONTOS:" LINE 9.
           05 COL 5 VALUES "   SALARIO LIQUIDO:" LINE 10.
       PROCEDURE DIVISION.
       INICIO.
           DISPLAY LIMPAR-ECRAN.
           DISPLAY LAYOUT.
       LER-ANTIGUIDADE.
           ACCEPT TEMP AT 0124.
           MOVE FUNCTION NUMVAL(TEMP) TO ANTIGUIDADE.
           IF(NOT VALIDAR-ANTIGUIDADE) THEN
               DISPLAY "ANTIGUIDADE INVALIDA" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0126
               GO LER-ANTIGUIDADE
           ELSE
               DISPLAY " " ERASE EOL AT 0126
           END-IF.
       LER-MES.
           ACCEPT TEMP AT 0224.
           MOVE FUNCTION NUMVAL(TEMP) TO MES.
           IF(NOT VALIDAR-MES) THEN
               DISPLAY "MES INVALIDO" FOREGROUND-COLOR 4
               HIGHLIGHT AT 0226
               GO LER-MES
           ELSE
               DISPLAY " " ERASE EOL AT 0226
           END-IF.
      * APRESENTAR NOME DO MES
           EVALUATE MES
               WHEN 1
                   DISPLAY "JANEIRO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 2
                   DISPLAY "FEVEREIRO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 3
                   DISPLAY "MARCO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 4
                   DISPLAY "ABRIL" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 5
                   DISPLAY "MAIO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 6
                   DISPLAY "JUNHO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 7
                   DISPLAY "JULHO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 8
                   DISPLAY "AGOSTO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 9
                   DISPLAY "SETEMBRO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 10
                   DISPLAY "OUTUBRO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 11
                   DISPLAY "NOVEMBRO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
               WHEN 12
                   DISPLAY "DEZEMBRO" AT 0226 FOREGROUND-COLOR 2
                   HIGHLIGHT
           END-EVALUATE.
      * SOLICITAR AS VENDAS
           ACCEPT TEMP-1 AT 0324
           MOVE FUNCTION NUMVAL(TEMP-1) TO VENDAS.
           MOVE VENDAS TO SAIDA.
           DISPLAY SAIDA AT 0324.
      * AFERIR O SALARIO BASE
           IF(ANTIGUIDADE<5) THEN
               MOVE 800 TO SALARIO-BASE
           ELSE
               IF(ANTIGUIDADE>=5 AND ANTIGUIDADE<=10) THEN
                   MOVE 1000 TO SALARIO-BASE
               ELSE
                   MOVE 1200 TO SALARIO-BASE
               END-IF
           END-IF.
           IF(MES=6 OR MES=12) THEN
               COMPUTE SALARIO-BASE=SALARIO-BASE*2
           END-IF.
           MOVE SALARIO-BASE TO SAIDA.
           DISPLAY SAIDA AT 0424.
      * CALCULAR O VALOR DA COMISSAO
           IF(VENDAS<10000) THEN
               COMPUTE COMISSAO=VENDAS*0.05
           ELSE
               IF(VENDAS >=10000 AND VENDAS<=20000)
                   COMPUTE COMISSAO=VENDAS*0.1
               ELSE
                   COMPUTE COMISSAO=VENDAS*0.15
               END-IF
           END-IF.
           MOVE COMISSAO TO SAIDA.
           DISPLAY SAIDA AT 0524.
      * CALCULAR SALARIO TOTAL
           COMPUTE SALARIO-FINAL=SALARIO-BASE+COMISSAO.
           MOVE SALARIO-FINAL TO SAIDA
           DISPLAY SAIDA AT 0624.
      * CALCULAR O VALOR DA SEGURANCA SOCIAL
           COMPUTE SEGURANCA-SOCIAL=SALARIO-FINAL*0.115.
           MOVE SEGURANCA-SOCIAL TO SAIDA.
           DISPLAY SAIDA AT 0724.
      * CALCULAR O VALOR DO IRS
           COMPUTE IRS=SALARIO-FINAL*0.25.
           MOVE IRS TO SAIDA.
           DISPLAY SAIDA AT 0824.
      * CALCULAR DESCONTOS
           COMPUTE TOTAL-DESCONTOS=SEGURANCA-SOCIAL+IRS.
           MOVE TOTAL-DESCONTOS TO SAIDA.
           DISPLAY SAIDA AT 0924.
      * CALCULAR O SALARIO LIQUIDO
           COMPUTE SALARIO-LIQUIDO=SALARIO-FINAL - TOTAL-DESCONTOS.
           MOVE SALARIO-LIQUIDO TO SAIDA.
           DISPLAY SAIDA AT 1024.
       LER-REPETIR.
           DISPLAY "DIGITE S PARA CONTINUAR OU N PARA SAIR:"
           FOREGROUND-COLOR 2 HIGHLIGHT AT 1205.
           ACCEPT REPETIR AT 1244.
           IF(NOT VALIDAR-REPETIR) THEN
               DISPLAY "DIGITE S OU N!" FOREGROUND-COLOR 4 HIGHLIGHT
               AT 1246
               GO LER-REPETIR
           ELSE
               IF(REPETIR="s" OR REPETIR="S") THEN
                   GO INICIO
               ELSE
                   DISPLAY "FIM DO PROGRAMA!" FOREGROUND-COLOR 2
                   HIGHLIGHT AT 1405
                   ACCEPT OMITTED AT 1505
               END-IF
           END-IF.
           STOP RUN.
       END PROGRAM 0807_T05.
