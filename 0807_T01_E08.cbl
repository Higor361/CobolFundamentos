      ******************************************************************
      * Numa casa existe uma caixa no exterior que serve como reservatório de água
      *Considerando a caixa retangular, crie um programa que leia as dimensões
      *(comprimento, altura e largura), calcule e escreva o volume de água que pode ser armazenado.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T01_E08.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 TEMP           PIC X(03).
       77 COMPRIMENTO    PIC 9(03).
       77 ALTURA         PIC 9(04).
       77 LARGURA        PIC 9(03).
       77 VOLUME        PIC Z(04).
       PROCEDURE DIVISION.
       INICIO.
           DISPLAY "VALORES EM METROS" AT 0101 FOREGROUND-COLOR 2
           HIGHLIGHT.
           DISPLAY "COMPRIMENTO:" AT 0501.
           DISPLAY "ALTURA:" AT 0701.
           DISPLAY "LARGURA:" AT 0901.
           DISPLAY TEMP  AT 0514.
           MOVE FUNCTION NUMVAL(TEMP) TO COMPRIMENTO.
           ACCEPT TEMP                       AT 0714.
           MOVE FUNCTION NUMVAL(TEMP) TO ALTURA.
           ACCEPT TEMP                       AT 0914.
           MOVE FUNCTION NUMVAL(TEMP) TO LARGURA.
       CALCULO.
           COMPUTE VOLUME = COMPRIMENTO * LARGURA * ALTURA.
       FIM.
           DISPLAY FUNCTION CONCATENATE ("O VOLUME E " volume,
           "M3.") AT 1101.
           ACCEPT OMITTED  AT 1301.
       MAIN-PROCEDURE.
            STOP RUN.
       END PROGRAM 0807_T01_E08.
