      ******************************************************************
      * Escreva um programa em Cobol para uma empresa de aluguer de
      * automóveis, que
      * imprima o montante devido por cada cliente. O montante devido
      *  depende dos
      * quilómetros efetuados, do número de dias que durou o aluguer e
      *  do tipo de carro
      * alugado. Os Volkswagen custam 30€ por dia e 1,20€ por quilómetro.
      *Os Toyota
      * custam 35€ por dia e 1,50€ por quilómetro. Os Mercedes custam
      *60€ por dia e 2,50€
      * por quilómetro. Os primeiros 75 quilómetros são gratuitos,
      *independentemente do
      *tipo de carro alugADO.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. YOUR-PROGRAM-NAME.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77 TIPO-CARRO           PIC 9.
          88 VALIDAR-TIPO-CARRO VALUES 1 THRU 3.
       77 KMS-PERCORRIDOS      PIC 9(05).
       77 DIAS-ALUGUEL        PIC 9(03).
          88 VALIDAR-DIAS-ALUGUEL VALUES 1 THRU 365.
       77 TOTAL-ILIQUIDO      PIC 9(05)V9(02).
       77 IVA                 PIC 9(05)V9(02).
       77 TOTAL-FINAL         PIC 9(06)V9(02).
       77 PRECO-DIA           PIC 9(03)V9(02).
       77 PRECO-KM            PIC 9(03)V9(02).
       77 KMS-GRATUITOS       PIC 9(03) VALUE 75.

       PROCEDURE DIVISION.
       LER-DADOS.
           DISPLAY "TIPO-CARRO (1=Volkswagen, 2=Toyota, 3=Mercedes): ".
           ACCEPT TIPO-CARRO.
           IF NOT VALIDAR-TIPO-CARRO
               DISPLAY "TIPO DE CARRO INVALIDO. TENTE NOVAMENTE."

           END-IF.

           DISPLAY "QUILOMETROS PERCORRIDOS: ".
           ACCEPT KMS-PERCORRIDOS.

           DISPLAY "NUMERO DE DIAS DE ALUGUEL: ".
           ACCEPT DIAS-ALUGUEL.
           IF NOT VALIDAR-DIAS-ALUGUEL
               DISPLAY "NUMERO DE DIAS INVALIDO. TENTE NOVAMENTE."

           END-IF.
           LER-DADOS.
           DISPLAY "TIPO CARRO (1=Volkswagen, 2=Toyota, 3=Mercedes): ".
           ACCEPT TIPO-CARRO.
           IF NOT VALIDAR-TIPO-CARRO
               DISPLAY "TIPO DE CARRO INVALIDO. TENTE NOVAMENTE."

           END-IF.

           DISPLAY "QUILOMETROS PERCORRIDOS: ".
           ACCEPT KMS-PERCORRIDOS.

           DISPLAY "NUMERO DE DIAS DE ALUGUEL: ".
           ACCEPT DIAS-ALUGUEL.
           IF NOT VALIDAR-DIAS-ALUGUEL
               DISPLAY "NUMERO DE DIAS INVALIDO. TENTE NOVAMENTE."

           END-IF.
       CALCULAR-TOTAL.





       MAIN-PROCEDURE.
            DISPLAY "Hello world"
            STOP RUN.
       END PROGRAM YOUR-PROGRAM-NAME.
