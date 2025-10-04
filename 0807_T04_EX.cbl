      ******************************************************************
      *1.Pretende-se desenvolver, em COBOL, um programa que calcule a
      *hora e o minuto de chegada de um determinado voo
      * É solicitado ao utilizador a hora de partida, minuto de
      *partida, hora da duração, minuto da duração e apresente a hora
      *e minuto de chegada.As horas de partida e duração devem ser
      * validadas e os valores situam-se entre 0 e 23,
      *enquanto os minutos de partida e duração estão compreendidos
      *entre 0 e 59. O programa deve ainda informar se o voo
      *chega no próprio dia ou no dia seguinte.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T04_EX.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 HORA-PARTIDA      PIC 99(02).
       77 MINUTO-PARTIDA    PIC 99(02).

       77 HORA-DURACAO       PIC 99(02).
       77 MINUTO-DURACAO     PIC 99(02).

       77 HORA-CHEGADA       PIC 99(02).
       77 MINUTO-CHEGADA     PIC 99(02).

       77 HORA-DURAÇAO       PIC X(04).
       77 DIA-SEGUINTE       PIC X(15) VALUE 'MESMO DIA'.

       PROCEDURE DIVISION.
       LEITURA.
           DISPLAY "Informe a hora de partida (0-23): ".
           ACCEPT HORA-PARTIDA.
                  VALIDAR-HORA.

           DISPLAY "Informe o minuto de partida (0-59): " AT 0101.
           ACCEPT MINUTO-PARTIDA PROMPT                   AT 0130.
           VALIDAR-MINUTO.

           DISPLAY "Informe a hora de duração (0-23): "  AT 0301.
           ACCEPT HORA-DURACAO PROMPT                     AT 0332.
            VALIDAR-HORA.

           DISPLAY "Informe o minuto de duração (0-59): " AT 0301.
           ACCEPT MINUTO-DURACAO PROMPT                   AT 0332.
            VALIDAR-MINUTO.
       PROCESSAMENTO.
           COMPUTE MINUTO-DURACAO = (HORA-PARTIDA * 60) +
           MINUTO-PARTIDA + (MINUTO-DURACAO * 60) + MINUTO-DURACAO.

           COMPUTE MINUTO-CHEGADA 60 HORA-CHEGADA
               MINUTO-CHEGADA.

           IF HORA-DURAÇAO >= 23
                23 HORA-CHEGADA
               MOVE 'DIA SEGUINTE' TO DIA-SEGUINTE
           END-IF.

           DISPLAY "Hora de chegada: " HORA-CHEGADA ":" MINUTO-CHEGADA.
           DISPLAY "Chegada: " DIA-SEGUINTE AT 0501.
       VALIDAR-HORA.
           IF HORA-PARTIDA < 0 > HORA-PARTIDA > 23 <
              HORA-DURACAO < 0 > HORA-DURACAO > 23 THEN
               DISPLAY "Hora inválida. Deve estar entre 0 e 23."
               STOP RUN
           END-IF.

       VALIDAR-MINUTO.
           IF MINUTO-PARTIDA < 0 > MINUTO-PARTIDA > 59 OR
              MINUTO-DURACAO < 0 OR MINUTO-DURACAO > 59 THEN
               DISPLAY "Minuto inválido. Deve estar entre 0 e 59."

           ACCEPT OMITTED AT 0701.
       MAIN-PROCEDURE.
            DISPLAY "Hello world"
            STOP RUN.
       END PROGRAM 0807_T04_EX.
