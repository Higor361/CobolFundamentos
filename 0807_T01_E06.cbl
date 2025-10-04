      ******************************************************************
      * A conta da água de uma residência é o resultado da soma da tarifa da mesma com a
      *tarifa de esgoto.Crie um programa que leia a tarifa de água, calcule a
      *tarifa de esgoto (80% da tarifa de água) e escreva o valor da conta a ser paga.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T01_E06.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 TEMP            PIC X(06).
       77 TARIFA-AGUA     PIC 9(03)V99.
       77 TOTAL           PIC ZZ9.99.
       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
            DISPLAY "DIGITE O VALOR DA TARIFA DE AGUA" AT 0101
            FOREGROUND-COLOR 3 HIGHLIGHT.
            ACCEPT TEMP                                AT 0134.
            MOVE FUNCTION NUMVAL (TEMP) TO TARIFA-AGUA.
       CALCULO.
           COMPUTE TOTAL=(TARIFA-AGUA*1.8).
       FIM.
           DISPLAY FUNCTION CONCATENATE ("TOTAL A PAGAR:",TOTAL) AT 0301.
           ACCEPT OMITTED AT 0501.
            STOP RUN.
       END PROGRAM 0807_T01_E06.
