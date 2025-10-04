      ******************************************************************
      * Escreva um programa em Cobol para uma empresa de aluguer de automóveis, que
      * imprima o montante devido por cada cliente. O montante devido depende dos
      * quilómetros efetuados, do número de dias que durou o aluguer e do tipo de carro
      * alugado. Os Volkswagen custam 30€ por dia e 1,20€ por quilómetro. Os Toyota
      *custam 35€ por dia e 1,50€ por quilómetro. Os Mercedes custam 60€ por dia e 2,50€
      *por quilómetro. Os primeiros 75 quilómetros são gratuitos, independentemente do
      *tipo de carro alugado.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T01_E03.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       77   CLIENTE-NOME      PIC X(30).
       77   CARRO-TIPO        PIC X(10).
       77   DIAS-ALUGUER      PIC 9(3).
       77   KM-PERCORRIDOS    PIC 9(5).
           88 VALIDAR-KM-PERCORRIDOS  VALUES 0 THRU 2000.
       77 TIPO-CARRO                   PIC 9(02).
           88 VALIDAR-TIPO-CARRO VALUES 1 THRU 3.
       77 DIAS ALUGUER            PIC 9(03).
           88 VALIDAR-DIAS-ALUGUER   VALUE 0 THRU 365.
       77  CARRO                PIC 9(1)V9(3).
       77  KM                   PIC Z,ZZ9.99.
            END-IF.
       PROCEDURE DIVISION.
       INICIO
           MOVE 0 TO CARRO.
           DISPLAY LIMPAR ECRAN.
           DISPLAY "QUAL TIPO CARRO" FOREGROUND-COLOR 2
           HIGHLIGHT AT 0101.
           DISPLAY "VALIDAR KM PERCORRIDOS" FOREGROUND-COLOR 3
           AT 0301.
           DISPLAY "VALIDAR DIAS" FOREGROUND-COLOR 4
           HIGHLIGHT AT 0320.
           MOVE FUNCTION NUMVAL(TEMP) TO CARRO.
           IF NOT VALIDAR-CARRO.
           GO LER-DIAS
       LER-CLIENTE.
           READ CLIENTES
               AT END MOVE 'S' TO EOF-FLAG
               NOT AT END PERFORM CALCULAR-MONTANTE
           END-READ.
       CALCULAR-MONTANTE.

           END-IF.
       MAIN-PROCEDURE.
            DISPLAY "Hello world"
            STOP RUN.
       END PROGRAM 0807_T01_E03.
