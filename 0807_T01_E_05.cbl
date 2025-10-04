      ******************************************************************
      * Crie um programa que leia o valor da hora e do minuto atual e calcule quantos minutos se passaram
      *desde as zero horas do dia. O algoritmo deve mostrar a saída apresentada a seguir. Como exemplo,
      *suponhamos que o utilizador tenha digitado:
      *15 na hora e 20 nos minutos A saída será:
      *AGORA SÃO 15:20 h.
      *Já se passaram 920 minutos desde o início do dia.
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. 0807_T01_05.
       DATA DIVISION.
       FILE SECTION.
       WORKING-STORAGE SECTION.
       01 DATA-ATUAL.
           05 ANO        PIC 9(04).
           05 MES        PIC 9(02).
           05 DIA        PIC 9(02).
       01 HORA-ATUAL.
           05 HORA          PIC 9(02).
           05 MINUTO        PIC 9(02).
           05 SEGUNDO       PIC 9(02).
        77 MINUTOS          PIC 9(03).

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.
           ACCEPT DATA-ATUAL FROM DATE YYYYMMDD.
           ACCEPT HORA-ATUAL FROM TIME.
            DISPLAY FUNCTION CONCATENATE ("AGORA SAO:", HORA,":"MINUTO,
            "h") AT 0301.
            DISPLAY FUNCTION CONCATENATE ("HOJE E",DIA,"-",MES,"-",ANO) AT 0501.
            COMPUTE MINUTOS=(HORA*60+MINUTO).
            DISPLAY FUNCTION CONCATENATE ("JA SE PASSARAM ", MINUTOS ,
             " MINUTOS DESDE O INICIO DO DIA.") AT 0701.
            ACCEPT OMITTED AT 0901.
            STOP RUN.
       END PROGRAM 0807_T01_05.
