      ******************************************************************
      * Elabore um programa que leia a velocidade máxima numa localidade
      * e a velocidade com que o condutor conduzia e calcule o valor da
      * multa, considerando que são pagos 5 Euros por cada km/h que
      * estiver acima da velocidade permitida.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T01_E04.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 TEMP                     PIC X(03).
       77 VELOCIDADE-LOCAL         PIC 9(03).
       77 VELOCIDADE-VEICULO       PIC 9(03).
       77 MULTA                    PIC Z,ZZ9.

       PROCEDURE DIVISION.
       LEITURA.
           DISPLAY "QUAL A VELOCIDADE PERMITIDA?" AT 0101.
           ACCEPT TEMP PROMPT                     AT 0130.
           MOVE FUNCTION NUMVAL(TEMP) TO VELOCIDADE-LOCAL.
           DISPLAY "QUAL A VELOCIDADE DO VEICULO?" AT 0301.
           ACCEPT TEMP PROMPT                      AT 0332.
           MOVE FUNCTION NUMVAL(TEMP) TO VELOCIDADE-VEICULO.
       PROCESSAMENTO.
           IF (VELOCIDADE-VEICULO > VELOCIDADE-LOCAL) THEN
               COMPUTE MULTA = (VELOCIDADE-VEICULO -
               VELOCIDADE-LOCAL) * 5
               DISPLAY FUNCTION CONCATENATE("A MULTA E ",MULTA," EUR.")
               AT 0501
           ELSE
               DISPLAY "DENTRO DOS LIMITES DE VELOCIDADE." AT 0501
           END-IF.
           ACCEPT OMITTED AT 0701.
           STOP RUN.
       END PROGRAM 0807_T01_E04.
