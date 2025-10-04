      ******************************************************************
      * Elabore um programa que leia a idade do pai e a idade do filho.
      *  Calcular e escrever a diferença de idade entre ambos.
      *
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T01_E07.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 IDADE-PAI            PIC 9(02).
       77 IDADE-FILHO         PIC 9(02).
       77 DIFERENCA           PIC Z9.

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
            DISPLAY "DIGITE A IDADE DO PAI:"      AT 0101.
            ACCEPT IDADE-PAI                      AT 0123
            FOREGROUND-COLOR 2.
              DISPLAY "DIGITE A IDADE DO FILHO:"      AT 0301.
            ACCEPT IDADE-FILHO                       AT 0325
            FOREGROUND-COLOR 2.
      * VERIFICAR SE A IDADE DO FILHO E MAIOR QUE A DO PACKED-DECIMAL
        IF (IDADE-FILHO > IDADE-PAI) THEN
            DISPLAY "IDADE DO FILHO NAO PODE SER MAIOR QUE A DO PAI"
            FOREGROUND-COLOR 4 HIGHLIGHT AT 0501
            ELSE
            COMPUTE DIFERENCA=(IDADE-PAI - IDADE-FILHO)
            DISPLAY FUNCTION CONCATENATE("A DIFERENCA DE IDADES E ",
            DIFERENCA, " ANOS")FOREGROUND-COLOR 2 HIGHLIGHT AT 0501
            END-IF.
                ACCEPT OMITTED AT 0701.
            STOP RUN.
       END PROGRAM 0807_T01_E07.
