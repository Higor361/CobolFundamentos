      ******************************************************************
      * Author:Implemente um programa que leia quantos minutos por dia um aluno pode estudar. Calcule e escreva
      * ao final de 90 dias quanto tempo em horas ele estudou.
      *
      *
      *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T01_E01.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 WRK-TEMP        PIC X(04).
       77 MINUTOS-DIARIOS PIC 9(04).
       77 HORAS-APOS-90DIAS PIC 9(04)V99.
       77 SAIDA               PIC ZZZ9.99.

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           DISPLAY "QUANTOS MINUTOS POR DIA:" AT 0101.
           ACCEPT WRK-TEMP                    AT 0132.
           COMPUTE HORAS-APOS-90DIAS=((MINUTOS-DIARIOS /60)*90).
           MOVE HORAS-APOS-90DIAS TO SAIDA.
           DISPLAY FUNCTION CONCATENATE ("AO FIM DE 90 DIAS O ALUNO ",
           "ESTUDA ",SAIDA," HORAS.") AT 0301.
           ACCEPT OMITTED AT 0501.
            STOP RUN.
       END PROGRAM 0807_T01_E01.
