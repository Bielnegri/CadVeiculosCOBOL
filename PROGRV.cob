       IDENTIFICATION DIVISION.
       PROGRAM-ID. PROGRVEICULO.
      *AUTHOR. GABRIEL BENEDITO DE NEGRI.*
      ************************
      * CADASTRO DE VEICULOS *
      ************************
      *----------------------------------------------------------------
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
       SELECT CADVEIC ASSIGN TO DISK
                       ORGANIZATION IS INDEXED
                       ACCESS MODE  IS DYNAMIC
                       RECORD KEY   IS APELIDOPROP
                       ALTERNATE RECORD KEY IS NOMEPROP WITH DUPLICATES
                       FILE STATUS  IS ST-ERRO.
      *
      *-----------------------------------------------------------------
       DATA DIVISION.
       FILE SECTION.
       FD CADVEIC
                LABEL RECORD IS STANDARD
                VALUE OF FILE-ID IS "CADVEIC.DAT".
       01 REGVEIC.
          03 APELIDOPROP   PIC X(15).
          03 NOMEPROP      PIC X(30).
          03 MARCA         PIC X(1).
          03 COR           PIC 9(1).
      *
      *-----------------------------------------------------------------
       WORKING-STORAGE SECTION.
       01 W-CONT    PIC 9(06) VALUE ZEROS.
       01 W-OPCAO      PIC X(01) VALUE SPACES.
       01 W-ACT        PIC 9(02) VALUE ZEROS.
       01 MENS         PIC X(50) VALUE SPACES.
       01 LIMPA        PIC X(50) VALUE SPACES.
       01 ST-ERRO      PIC X(02) VALUE "00".
       01 W-SEL        PIC 9(01) VALUE ZEROS.
       01 IND          PIC 9(02) VALUE ZEROS.

       01 TABMARCAX.
          03 FILLER    PIC X(15) VALUE "VVOLKSWAGEN".
          03 FILLER    PIC X(15) VALUE "TTOYTA".
          03 FILLER    PIC X(15) VALUE "HHYUNDAI".
          03 FILLER    PIC X(15) VALUE "FFORD".
          03 FILLER    PIC X(15) VALUE "CCHEVROLET".
          03 FILLER    PIC X(15) VALUE "KKIA".
          03 FILLER    PIC X(15) VALUE "PPEUGEOT".
          03 FILLER    PIC X(15) VALUE "RRENAULT".
       01 TABMARCA REDEFINES TABMARCAX.
          03 TBMARCA    PIC X(15) OCCURS 8 TIMES.
       01 TXTMARCA.
          03 TXTMARCA1    PIC X(1) VALUE SPACES.
          03 TXTMARCA2    PIC X(14) VALUE SPACES.

       01 TABCORX.
          03 FILLER    PIC X(10) VALUE "VERDE".
          03 FILLER    PIC X(10) VALUE "VERMELHO".
          03 FILLER    PIC X(10) VALUE "PRETO".
          03 FILLER    PIC X(10) VALUE "BRANCO".
          03 FILLER    PIC X(10) VALUE "PRATA".
          03 FILLER    PIC X(10) VALUE "AZUL".
       01 TABCOR REDEFINES TABCORX.
          03 TBCOR    PIC X(10) OCCURS 6 TIMES.
       01 TXTCOR     PIC X(10) VALUE SPACES.
      *-----------------------------------------------------------------
       SCREEN SECTION.
       01 TELA.
          05 BLANK SCREEN.
          05 LINE 02  COLUMN 30 VALUE  "CADASTRO DE VEICULOS".
          05 LINE 05  COLUMN 01 VALUE  "APELIDO PROPRIETARIO:".
          05 LINE 07  COLUMN 01 VALUE  "NOME PROPRIETARIO:".
          05 LINE 09  COLUMN 01 VALUE  "MARCA:".
          05 LINE 11  COLUMN 01 VALUE  "COR:".
          05 LINE 23  COLUMN 01 VALUE  " MENSAGEM:".
          05 TAPELIDOPROP LINE 05 COLUMN 23 PIC X(15)
          USING APELIDOPROP HIGHLIGHT.
          05 TNOMEPROP LINE 07 COLUMN 20 PIC X(30)
          USING NOMEPROP HIGHLIGHT.
          05 TMARCA LINE 09 COLUMN 7 PIC X(1)
          USING MARCA HIGHLIGHT.
          05 TTXTMARCA LINE 09 COLUMN 9 PIC X(14)
          USING TXTMARCA2 HIGHLIGHT.
          05 TCOR LINE 11 COLUMN 5 PIC X(1)
          USING COR HIGHLIGHT.
          05 TTXTCOR LINE 11 COLUMN 7 PIC X(10)
          USING TXTCOR HIGHLIGHT.
      *
       01 TELAMARCA.
          05  LINE 14  COLUMN 41 VALUE  "V-VOLKSWAGEN".
          05  LINE 15  COLUMN 41 VALUE  "T-TOYOTA".
          05  LINE 16  COLUMN 41 VALUE  "H-HYUNDAI".
          05  LINE 17  COLUMN 41 VALUE  "F-FORD".
          05  LINE 18  COLUMN 41 VALUE  "C-CHEVROLET".
          05  LINE 19  COLUMN 41 VALUE  "K-KIA".
          05  LINE 20  COLUMN 41 VALUE  "P-PEUGEOT".
          05  LINE 21  COLUMN 41 VALUE  "R-RENAULT".
      *
       01 TELACOR.
          05  LINE 14  COLUMN 41 VALUE  "1-VERDE".
          05  LINE 15  COLUMN 41 VALUE  "2-VERMELHO".
          05  LINE 16  COLUMN 41 VALUE  "3-PRETO".
          05  LINE 17  COLUMN 41 VALUE  "4-BRANCO".
          05  LINE 18  COLUMN 41 VALUE  "5-PRATA".
          05  LINE 19  COLUMN 41 VALUE  "6-AZUL".
      *-----------------------------------------------------------------
       PROCEDURE DIVISION.
       INICIO.
       R0.
           OPEN I-O CADVEIC
           IF ST-ERRO NOT = "00"
               IF ST-ERRO = "30"
                   OPEN OUTPUT CADVEIC
                   CLOSE CADVEIC
                   MOVE "*** ARQUIVO CADVEICULO FOI CRIADO **" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO R0
               ELSE
                   MOVE "ERRO NA ABERTURA DO ARQUIVO CADVEICULO" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO ROT-FIM
           ELSE
               NEXT SENTENCE.
      *
      *------------[ INICIALIZACAO DAS VARIAVEIS ]---------------------
       R1.
           MOVE SPACES TO APELIDOPROP NOMEPROP MARCA
           MOVE SPACES TO TXTMARCA TXTCOR
           MOVE ZEROS TO COR W-SEL.
      *-------------[VISUALIZACAO DA TELA]--------------------------------
           DISPLAY TELA.
       R2.
           ACCEPT TAPELIDOPROP
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO ROT-FIM.
       LER-CADVEIC.
               READ CADVEIC
               IF ST-ERRO NOT = "23"
                   IF ST-ERRO = "00"
                       PERFORM R4A
                       PERFORM R5A
                       DISPLAY TELA
                       MOVE "*** VEICULO JA CADASTRAD0 ***" TO MENS
                       PERFORM ROT-MENS THRU ROT-MENS-FIM
                       GO TO ACE-001
                   ELSE
                       MOVE "ERRO NA LEITURA ARQUIVO CADVEICULO" TO MENS
                       PERFORM ROT-MENS THRU ROT-MENS-FIM
                       GO TO ROT-FIM
               ELSE
                   MOVE "*** VEICULO NAO CADASTRAD0 ***" TO MENS
                    PERFORM ROT-MENS THRU ROT-MENS-FIM.
       R3.
           ACCEPT TNOMEPROP.
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R2.
       R4.
           DISPLAY TELAMARCA
           MOVE 1 TO IND
           ACCEPT TMARCA.
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R3.
       R4A.
           MOVE TBMARCA(IND) TO TXTMARCA
           IF TXTMARCA1 NOT = MARCA
               ADD 1 TO IND
               IF IND < 9
                   GO TO R4A
               ELSE
                   MOVE "***MARCA INCORRETA***" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO R4
           ELSE
               DISPLAY TELA.
       R5.
           DISPLAY TELACOR
           ACCEPT TCOR.
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R4.
           IF COR = 0
               MOVE "***DIGITE APENAS DE 1 ATE 6***" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R5.
       R5A.
           MOVE TBCOR(COR) TO TXTCOR
           DISPLAY TELA.
      *------------- VERICAR SE E ALTERACAO -----------------
           IF W-SEL = 1
               GO TO ALT-OPC.
       INC-OPC.
           MOVE "S" TO W-OPCAO
           DISPLAY (23, 40) "DADOS OK (S/N) : ".
           ACCEPT (23, 57) W-OPCAO WITH UPDATE
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01 GO TO R5.
               IF W-OPCAO = "N" OR "n"
                   MOVE "*** DADOS RECUSADOS PELO OPERADOR ***" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO R1.
               IF W-OPCAO NOT = "S" AND "s"
                   MOVE "*** DIGITE APENAS S=SIM e N=NAO ***" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO INC-OPC.
       INC-WR1.
           WRITE REGVEIC
           IF ST-ERRO = "00" OR "02"
               MOVE "*** DADOS GRAVADOS *** " TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           IF ST-ERRO = "22"
               MOVE "* VEICULO JA EXISTE,DADOS NAO GRAVADOS *" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1
           ELSE
               MOVE "ERRO NA GRAVACAO DO ARQUIVO DE PRODUTO" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO ROT-FIM.

      *
      *****************************************
      * ROTINA DE CONSULTA/ALTERACAO/EXCLUSAO *
      *****************************************
      *
       ACE-001.
           DISPLAY (23, 12) "N=NOVO REGISTRO   A=ALTERAR   E=EXCLUIR"
           ACCEPT (23, 55) W-OPCAO
           IF W-OPCAO NOT = "N" AND W-OPCAO NOT = "A"
           AND W-OPCAO NOT = "E" GO TO ACE-001.
           MOVE SPACES TO MENS
           DISPLAY (23, 12) MENS
           IF W-OPCAO = "N"
               GO TO R1
           ELSE
               IF W-OPCAO = "A"
                   MOVE 1 TO W-SEL
                   GO TO R3.
      *
       EXC-OPC.
           DISPLAY (23, 40) "EXCLUIR   (S/N) : ".
           ACCEPT (23, 57) W-OPCAO
           IF W-OPCAO = "N" OR "n"
               MOVE "*** REGISTRO NAO EXCLUIDO ***" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           IF W-OPCAO NOT = "S" AND "s"
               MOVE "* DIGITE APENAS S=SIM  e  N=NAO *" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO EXC-OPC.
       EXC-DL1.
           DELETE CADVEIC RECORD
           IF ST-ERRO = "00"
               MOVE "*** REGISTRO VEICULO EXCLUIDO ***" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           MOVE "ERRO NA EXCLUSAO DO REGISTRO "   TO MENS
           PERFORM ROT-MENS THRU ROT-MENS-FIM
           GO TO ROT-FIM.
      *
       ALT-OPC.
           DISPLAY (23, 40) "ALTERAR  (S/N) : ".
           ACCEPT (23, 57) W-OPCAO
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01 GO TO R5.
           IF W-OPCAO = "N" OR "n"
               MOVE "*** INFORMACOES NAO ALTERADAS *** " TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           IF W-OPCAO NOT = "S" AND "s"
               MOVE "*** DIGITE APENAS S=SIM  e  N=NAO ***" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO ALT-OPC.
       ALT-RW1.
           REWRITE REGVEIC
           IF ST-ERRO = "00" OR "02"
               MOVE "*** REGISTRO ALTERADO ***         " TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           MOVE "ERRO NA EXCLUSAO DO REGISTRO AMIGO"   TO MENS
           PERFORM ROT-MENS THRU ROT-MENS-FIM
           GO TO ROT-FIM.
      *-------------------------------------------------------------------------------------------
       ROT-FIM.
           CLOSE CADVEIC.
           STOP RUN.

      *---------[ ROTINA DE MENSAGEM ]---------------------
       ROT-MENS.
           MOVE ZEROS TO W-CONT.
       ROT-MENS1.
           DISPLAY (23, 12) MENS.
       ROT-MENS2.
           ADD 1 TO W-CONT
           IF W-CONT < 3000
               GO TO ROT-MENS2
           ELSE
           MOVE SPACES TO MENS
           DISPLAY (23, 12) MENS.
       ROT-MENS-FIM.
                EXIT.
       FIM-ROT-TEMPO.
