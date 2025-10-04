      ******************************************************************
      * Author:
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T03.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 TIPO-DE-CARRO                PIC 9.
           88 VALIDAR-TIPO-DE-CARRO    VALUES 1 THRU 3.
       77 KMS-PERCORRIDOS              PIC 9(05).
       77 NUMERO-DIAS                  PIC 9(03).
           88 VALIDAR-NUMERO-DIAS      VALUES 1 THRU 365.
       77 TOTAL-ILIQUIDO               PIC 9(05)V9(02).
       77 TOTAL-IVA                    PIC 9(05)V9(02).
       77 TOTAL-FINAL                  PIC 9(06)V9(02).
       77 SAIDA-VALORES                PIC ZZZ,ZZ9.99.
       77 REPETIR                     PIC X.
           88 VALIDAR-REPETIR          VALUES "s","S","n","N".
       77 TEMP                         PIC X(05).
       SCREEN SECTION.
       01 LIMPAR-ECRAN                 BLANK SCREEN.
       PROCEDURE DIVISION.
       INICIO.
           DISPLAY LIMPAR-ECRAN.
           DISPLAY "RENT A CAR, ALUGUER DE AUTOMOVEIS, LDA."
           FOREGROUND-COLOR 3 HIGHLIGHT.
       LER-TIPO-DE-CARRO.
           DISPLAY "DIGITE TIPO DE CARRO (1)VOLKSWAGEN " &
           "(2) TOYOTA (3) MERCEDES:" AT 0301 FOREGROUND-COLOR 2
           HIGHLIGHT.
           ACCEPT TIPO-DE-CARRO AT 0360.
           IF (NOT VALIDAR-TIPO-DE-CARRO) THEN
               DISPLAY "CARRO INEXISTENTE" AT 0362 FOREGROUND-COLOR 4
               HIGHLIGHT
               GO LER-TIPO-DE-CARRO
           ELSE
               DISPLAY " " ERASE EOL AT 0362
           END-IF.
           EVALUATE TIPO-DE-CARRO
               WHEN 1
                   DISPLAY " - VOLKSWAGEN" AT 0362 FOREGROUND-COLOR 1
                   HIGHLIGHT
               WHEN 2
                   DISPLAY " - TOYOTA" AT 0362 FOREGROUND-COLOR 1
                   HIGHLIGHT
               WHEN 3
                   DISPLAY " - MERCEDES" AT 0362 FOREGROUND-COLOR 1
                   HIGHLIGHT
           END-EVALUATE.
       LER-KMS.
           DISPLAY "KMS PERCORRIDOS:" AT 0501 FOREGROUND-COLOR 2
           HIGHLIGHT.
           ACCEPT TEMP AT 0517.
           MOVE FUNCTION NUMVAL(TEMP) TO KMS-PERCORRIDOS.
       LER-DIAS-ALUGUER.
           DISPLAY "DIAS ALUGUER:" AT 0701 FOREGROUND-COLOR 2
           HIGHLIGHT.
           ACCEPT TEMP AT 0714.
           MOVE FUNCTION NUMVAL(TEMP) TO NUMERO-DIAS.
           IF(NOT VALIDAR-NUMERO-DIAS) THEN
               DISPLAY "N.DIAS INVALIDO" AT 0720 FOREGROUND-COLOR 4
               HIGHLIGHT
               GO LER-DIAS-ALUGUER
           ELSE
               DISPLAY " " ERASE EOL AT 0720
           END-IF.
       CALCULO.
           IF (KMS-PERCORRIDOS > 75) THEN
               SUBTRACT 75 FROM KMS-PERCORRIDOS
           END-IF.
           EVALUATE TIPO-DE-CARRO
               WHEN 1
                   COMPUTE TOTAL-ILIQUIDO=(NUMERO-DIAS*30)+
                   (KMS-PERCORRIDOS*1.2)
               WHEN 2
                   COMPUTE TOTAL-ILIQUIDO=(NUMERO-DIAS*35)+
                   (KMS-PERCORRIDOS*1.5)
               WHEN 3
                   COMPUTE TOTAL-ILIQUIDO=(NUMERO-DIAS*60)+
                   (KMS-PERCORRIDOS*2.5)
           END-EVALUATE.
      * CALCULAR O IVA
           COMPUTE TOTAL-IVA=TOTAL-ILIQUIDO*0.23.
      * CALCULAR O TOTAL FINAL
           COMPUTE TOTAL-FINAL=TOTAL-ILIQUIDO + TOTAL-IVA.
       MOSTRAR-DADOS.
           MOVE TOTAL-ILIQUIDO TO SAIDA-VALORES.
           DISPLAY FUNCTION CONCATENATE("TOTAL ILIQUIDO:",SAIDA-VALORES)
           FOREGROUND-COLOR 3 HIGHLIGHT AT 0901.
           MOVE TOTAL-IVA TO SAIDA-VALORES.
           DISPLAY FUNCTION CONCATENATE("     TOTAL IVA:",SAIDA-VALORES)
           FOREGROUND-COLOR 3 HIGHLIGHT AT 1001.
           MOVE TOTAL-FINAL TO SAIDA-VALORES.
           DISPLAY FUNCTION CONCATENATE("   TOTAL FINAL:",SAIDA-VALORES)
           FOREGROUND-COLOR 3 HIGHLIGHT AT 1101.
       LER-REPETIR.
           DISPLAY "DIGITE S PARA CONTINUAR OU N PARA SAIR:"
           AT 1301 FOREGROUND-COLOR 2 HIGHLIGHT.
           ACCEPT REPETIR AT 1340
           IF(NOT VALIDAR-REPETIR) THEN
               DISPLAY "DIGITE S OU N." AT 1342 FOREGROUND-COLOR 4
               HIGHLIGHT
               GO LER-REPETIR
           ELSE
               DISPLAY " " ERASE EOL AT 1342
               IF(REPETIR="s" OR REPETIR="S") THEN
                   GO INICIO
               ELSE
                   DISPLAY "FIM DO PROGRAMA. OBRIGADO E VOLTE SEMPRE!"
                   AT 1501
                   ACCEPT OMITTED AT 1601
               END-IF
           END-IF.
           STOP RUN.
       END PROGRAM 0807_T03.
