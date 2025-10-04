      ******************************************************************
      * Uma instituição de ensino realizou uma pesquisa sobre os eleitores
      * de um município que participaram numa dada eleição. Crie um programa
      *que leia o total de votos brancos, nulos e válidos. Calcule eescreva
      * a percentagem que cada um representa em relação ao total de eleitores.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T01_E02.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 TEMP                         PIC X(04).
       77 BRANCOS                      PIC 9(04).
       77 NULOS                        PIC 9(04).
       77 VALIDOS                      PIC 9(04).
       77 TOTAL-ELEITORES              PIC 9(05).
       77 PB                           PIC ZZ9.99.
       77 PN                           PIC ZZ9.99.
       77 PV                           PIC ZZ9.99.
       PROCEDURE DIVISION.
       LEITURA.
           DISPLAY "DIGITE O NUMERO DE VOTOS BRANCOS" AT 0101.
           ACCEPT TEMP                                AT 0134.
           MOVE FUNCTION NUMVAL (TEMP)TO BRANCOS.
           DISPLAY "DIGITE O NUMERO DE VOTOS NULOS:"      AT 0301.
           ACCEPT TEMP                               AT 0334.
           MOVE FUNCTION NUMVAL (TEMP) TO NULOS.
           DISPLAY "DIGITE OS VOTOS VALIDOS"        AT 0501.
           ACCEPT TEMP                               AT 0534.
           MOVE FUNCTION NUMVAL (TEMP)TO VALIDOS.
       PROCESSAMENTO.
           COMPUTE TOTAL-ELEITORES = (BRANCOS + NULOS + VALIDOS).
           COMPUTE PB = (BRANCOS / TOTAL-ELEITORES) * 100.
           COMPUTE PN = (NULOS / TOTAL-ELEITORES) * 100.
           COMPUTE PV = (VALIDOS / TOTAL-ELEITORES) *100.
       SAIDA.
           DISPLAY FUNCTION CONCATENATE("BRANCOS:",PB, "%") AT 0701.
           DISPLAY FUNCTION CONCATENATE("NULOS:",PN, "%") AT 0901.
           DISPLAY FUNCTION CONCATENATE("BRANCOS:",PV, "%") AT 1101.
           STOP RUN.
       END PROGRAM 0807_T01_E02.
