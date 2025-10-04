      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CICLOS5.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 ITEM-MENU            PIC 9(01) VALUES 9.
       77 TOTAL                PIC 9(03)V99.
       77 SAIDA                PIC ZZ9.99.
       77 LINHA                PIC 9(02) VALUES 5.
       SCREEN SECTION.
       01 EMENTA.
           05 COL 1 VALUES "RESTAURANTE PAGA POUCO" LINE 1.
           05 COL 1 VALUES "1-PREGADO      15,00"   LINE 3.
           05 COL 1 VALUES "2-SARDINHAS     3,00"   LINE 4.
           05 COL 1 VALUES "3-SANGRIA      15,00"   LINE 5.
           05 COL 1 VALUES "0-FINALIZAR O PEDIDO"   LINE 7.
           05 COL 1 VALUES "DIGITE O ITEM MENU:"    LINE 10.
       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           DISPLAY EMENTA.
           PERFORM UNTIL ITEM-MENU=0
               ACCEPT ITEM-MENU AT 1020
               EVALUATE ITEM-MENU
                   WHEN 1
                       DISPLAY "PREGADO         15,00" LINE LINHA
                       POSITION 30
                       ADD 15 TO TOTAL
                   WHEN 2
                       DISPLAY "SARDINHA         3,00" LINE LINHA
                       POSITION 30
                       ADD 3 TO TOTAL
                   WHEN 3
                       DISPLAY "SANGRIA         15,00" LINE LINHA
                       POSITION 30
                       ADD 15 TO TOTAL
               END-EVALUATE
               ADD 1 TO LINHA
           END-PERFORM.
           MOVE TOTAL TO SAIDA.
           DISPLAY FUNCTION CONCATENATE("TOTAL:",SAIDA) LINE LINHA
           POSITION 39.
           ACCEPT OMITTED AT LINE LINHA POSITION 50.
           STOP RUN.
       END PROGRAM CICLOS5.
