       IDENTIFICATION DIVISION.
      *=======================*
       PROGRAM-ID.   RSPRG006.
       AUTHOR.       ALBERTO SILVESTRE DE SOUSA THEODORO
       INSTALLATION. FATEC SAO CAETANO.
       DATE-WRITTEN. 03/09/2019.
       DATE-COMPILED. 14/05/2025.
      *--------------------------------------------------------------*
      * DISCIPLINA PROGRAMACAO MAINFRAME
      *--------------------------------------------------------------*
      * OBJETIVO: RECEBER DADOS DA SYSIN(ACCEPT)
      *           CALCULAR A MEDIA ARITMETICA BIMESTRAL
      *--------------------------------------------------------------*
      *------------------> HISTORICO - MANUTENCAO <------------------*
      * VERSAO  MES/ANO  NR.DOC  IDENT.  DESCRICAO
      * ------  -------  ------  ------  -------------------------   *
      *  V01    FEV/2013 010001  SISTEMA MOSTRA SYSOUT
      *--------------------------------------------------------------*
       ENVIRONMENT DIVISION.
      *====================*
       CONFIGURATION SECTION.
      *---------------------*
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA
           CURRENCY SIGN IS "R$ " WITH PICTURE SYMBOL "$"
           .
       INPUT-OUTPUT SECTION.
      *---------------------*
       DATA DIVISION.
      *=============*
       FILE SECTION.
      *------------*
       WORKING-STORAGE SECTION.
      *-----------------------*
       01  FILLER                 PIC X(35)        VALUE
           '**** INICIO DA WORKING-STORAGE ****'.

      *-----> VARIAVEIS AUXILIARES UTILIZADA NO PROCESSAMENTO
       01  WS-AREA-AUX.
           05  WS-FIM                 PIC X(01).
           05  WS-CTLIDO              PIC 9(02).
           05  WS-SP-TOTACID          PIC 9(6).
           05  WS-SP-TOTCID           PIC 9(2).
           05  WS-SP-TOTPACID         PIC 99V99     VALUE 0000.
           05  WS-RJ-TOTACID          PIC 9(6).
           05  WS-RJ-TOTCID           PIC 9(2).
           05  WS-RJ-TOTPACID         PIC 99V99     VALUE 0000.
           05  WS-MG-TOTACID          PIC 9(6).
           05  WS-MG-TOTCID           PIC 9(2).
           05  WS-MG-TOTPACID         PIC 99V99     VALUE 0000.
           05  WS-MAX-CID             PIC 9(5).
           05  WS-MAX-CIDN            PIC 9(4)      VALUE 0000.
           05  WS-MIN-CID             PIC 9(5).
           05  WS-MIN-CIDN            PIC 9(3)V9(2) VALUE 00000.
           05  WS-PER                 PIC 9(2)V9(4).
           05  WS-DATE                PIC 9(8).
      *-----> ENTRADA - DADOS VIA SYSIN (NO JCL DE EXECUCAO)
       01  WS-REG-SYSIN.
           05 WS-CIDADE           PIC 9(05).
           05 WS-ESTADO           PIC X(2).
           05 WS-QTD-VEICULOS     PIC 9(07).
           05 WS-BAFOMETRO        PIC X(1).
           05 WS-QTD-ACIDENTES    PIC 9(04).
           05 WS-QTD-OBITOS       PIC 9(04).

       01  WS-REG-SYSOUT.
           05 WS-CID              PIC 9(05).
           05 FILLER              PIC X            VALUE '-'.
           05 WS-UF               PIC X(2).
           05 FILLER              PIC X(3)         VALUE SPACES.
           05 WS-QTDVEICS          PIC Z.ZZZ.ZZ9.
           05 FILLER              PIC X(05)        VALUE SPACES.
           05 WS-BAFO             PIC X.
           05 FILLER              PIC X(6)         VALUE SPACES.
           05 WS-QTDACIDS         PIC Z.ZZ9.
           05 FILLER              PIC X(3)         VALUE SPACES.
           05 WS-QTDOBITOS         PIC Z.ZZ9.
           05 FILLER              PIC X(2)         VALUE SPACES.
           05 WS-PACIDS           PIC ZZ9,99.
           05 FILLER              PIC X            VALUE '%'.

       01  WS-CAB.
           05 CAB-CID             PIC A(7)         VALUE 'CIDADES'.
           05 FILLER              PIC X(5)         VALUE SPACES.
           05 CAB-VEI             PIC A(8)         VALUE 'VEICULOS'.
           05 FILLER              PIC X(3)         VALUE SPACES.
           05 CAB-BAF             PIC X(6)         VALUE 'BAFOM.'.
           05 FILLER              PIC X            VALUE SPACE.
           05 CAB-ACD             PIC A(9)         VALUE 'ACIDENTES'.
           05 FILLER              PIC X            VALUE SPACE.
           05 CAB-OBT             PIC A(6)         VALUE 'OBITOS'.
           05 FILLER              PIC X            VALUE SPACE.
           05 CAB-ACDV            PIC X(9)         VALUE 'ACID/VEIC'.

       01  WS-FORMAT-SYSOUT.
           05 QTD-MACID           PIC Z.ZZ9.
           05 QTD-CID-SP          PIC Z9.
           05 QTD-CID-RJ          PIC Z9.
           05 QTD-CID-MG          PIC Z9.
           05 QTD-CID             PIC Z9.
           05 MEDIA-SP            PIC ZZ9,99.
           05 MEDIA-RJ            PIC ZZ9,99.
           05 MEDIA-MG            PIC ZZ9,99.
           05 QTD-ACID-SP         PIC ZZZ.ZZ9.
           05 QTD-ACID-RJ         PIC ZZZ.ZZ9.
           05 QTD-ACID-MG         PIC ZZZ.ZZ9.
           05 OBTACI              PIC ZZ9,99.

       01  WS-HIFENS              PIC X(80)        VALUE ALL '-'.
       01  FILLER                 PIC X(35)        VALUE
           '****** FIM DA WORKING-STORAGE *****'.
      *
       PROCEDURE DIVISION.
      *==================*
      *--------------------------------------------------------------*
      *    PROCESSO PRINCIPAL
      *--------------------------------------------------------------*
       000-CGPRG006.

           PERFORM 010-INICIAR
           PERFORM 030-PROCESSAR UNTIL WS-FIM = 'S'
           PERFORM 090-TERMINAR
           STOP RUN
           .
      *--------------------------------------------------------------*
      *    PROCEDIMENTOS INICIAIS
      *--------------------------------------------------------------*
       010-INICIAR.
           ACCEPT WS-DATE FROM DATE
           IF (WS-DATE(1:2) < 20) THEN
              ADD 20000000 TO WS-DATE
           END-IF
           DISPLAY 'ALBERTO S.S. THEODORO'
           DISPLAY 'ATIVIDATE 6'
           DISPLAY 'ESTATISTICAS DATA DE CALCULO:' WS-DATE(7:2) '/'
-          WS-DATE(5:2) '/' WS-DATE(1:4)
           DISPLAY WS-HIFENS
           DISPLAY WS-CAB
           DISPLAY WS-HIFENS
           PERFORM 025-LER-SYSIN
           .
      *--------------------------------------------------------------*
      *    LEITURA DADOS DA SYSIN
      *--------------------------------------------------------------*
       025-LER-SYSIN.

           ACCEPT WS-REG-SYSIN  FROM SYSIN

           IF WS-REG-SYSIN = ALL '9'
              MOVE   'S'     TO  WS-FIM
           ELSE
              ADD 1  TO WS-CTLIDO
           END-IF
           .
      *--------------------------------------------------------------*
      *    PROCESSAR DADOS RECEBIDOS DA SYSIN ATE FIM DOS REGISTROS
      *--------------------------------------------------------------*
       030-PROCESSAR.
           MOVE WS-CIDADE TO WS-CID
           MOVE WS-ESTADO TO WS-UF
           MOVE WS-QTD-VEICULOS TO WS-QTDVEICS
           MOVE WS-BAFOMETRO TO WS-BAFO
           MOVE WS-QTD-ACIDENTES TO WS-QTDACIDS
           MOVE WS-QTD-OBITOS TO WS-QTDOBITOS
           COMPUTE WS-PER = ( WS-QTD-ACIDENTES / WS-QTD-VEICULOS ) * 100
           MOVE WS-PER TO WS-PACIDS
           DISPLAY WS-REG-SYSOUT
           IF WS-ESTADO = 'SP'
              PERFORM 040-PROCESSAR-SP
           ELSE
              IF WS-ESTADO = 'RJ'
                 PERFORM 041-PROCESSAR-RJ
              ELSE
                 PERFORM 042-PROCESSAR-MG
              END-IF
           END-IF
           PERFORM 045-PROCESSAR-MAIOR
           PERFORM 047-PROCESSAR-MENOR
           PERFORM 025-LER-SYSIN
           .
       040-PROCESSAR-SP.
           ADD 1 TO WS-SP-TOTCID
           ADD WS-QTD-ACIDENTES TO WS-SP-TOTACID
           ADD WS-PER TO WS-SP-TOTPACID
           .
       041-PROCESSAR-RJ.
           ADD 1 TO WS-RJ-TOTCID
           ADD WS-QTD-ACIDENTES TO WS-RJ-TOTACID
           ADD WS-PER TO WS-RJ-TOTPACID
           .
       042-PROCESSAR-MG.
           ADD 1 TO WS-MG-TOTCID
           ADD WS-QTD-ACIDENTES TO WS-MG-TOTACID
           ADD WS-PER TO WS-MG-TOTPACID
           .
       045-PROCESSAR-MAIOR.
           IF WS-QTD-ACIDENTES > WS-MAX-CIDN
              MOVE WS-CIDADE TO WS-MAX-CID
              MOVE WS-QTD-ACIDENTES TO WS-MAX-CIDN
           END-IF
           .
       047-PROCESSAR-MENOR.
           COMPUTE WS-PER = ( WS-QTD-OBITOS / WS-QTD-ACIDENTES ) * 100
           IF WS-PER < WS-MIN-CIDN OR WS-MIN-CIDN = 0
              MOVE WS-CIDADE TO WS-MIN-CID
              MOVE WS-PER TO WS-MIN-CIDN
           END-IF
           .
      *--------------------------------------------------------------*
      *    PROCEDIMENTOS FINAIS
      *--------------------------------------------------------------*
       090-TERMINAR.
           MOVE WS-RJ-TOTCID TO QTD-CID-RJ
           MOVE WS-SP-TOTCID TO QTD-CID-SP
           MOVE WS-MG-TOTCID TO QTD-CID-MG
           MOVE WS-SP-TOTACID TO QTD-ACID-SP
           MOVE WS-RJ-TOTACID TO QTD-ACID-RJ
           MOVE WS-MG-TOTACID TO QTD-ACID-MG
           COMPUTE WS-PER = ( WS-SP-TOTPACID / WS-SP-TOTCID )
           MOVE WS-PER TO MEDIA-SP
           COMPUTE WS-PER = ( WS-RJ-TOTPACID / WS-RJ-TOTCID )
           MOVE WS-PER TO MEDIA-RJ
           COMPUTE WS-PER = ( WS-MG-TOTPACID / WS-MG-TOTCID )
           MOVE WS-PER TO MEDIA-MG
           MOVE WS-MIN-CIDN TO OBTACI
           MOVE WS-CTLIDO TO QTD-CID
           MOVE WS-MAX-CIDN TO QTD-MACID
           DISPLAY WS-HIFENS
           DISPLAY 'MEDIA DAS PORCENTAGENS DE SP......: ' MEDIA-SP
           DISPLAY 'QTDE. DE ACIDENTES TOTAIS EM SP...: ' QTD-ACID-SP
           DISPLAY 'QTDE. DE CIDADES EM SP PESQUISADAS: ' QTD-CID-SP
           DISPLAY WS-HIFENS
           DISPLAY 'MEDIA DAS PORCENTAGENS DE RJ......: ' MEDIA-RJ
           DISPLAY 'QTDE. DE ACIDENTES TOTAIS EM RJ...: ' QTD-ACID-RJ
           DISPLAY 'QTDE. DE CIDADES EM RJ PESQUISADAS: ' QTD-CID-RJ
           DISPLAY WS-HIFENS
           DISPLAY 'MEDIA DAS PORCENTAGENS DE MG......: ' MEDIA-MG
           DISPLAY 'QTDE. DE ACIDENTES TOTAIS EM MG...: ' QTD-ACID-MG
           DISPLAY 'QTDE. DE CIDADES EM MG PESQUISADAS: ' QTD-CID-MG
           DISPLAY WS-HIFENS
           DISPLAY 'CIDADE C/ MAIOR QTDE. DE ACIDENTES: ' WS-MAX-CID
           DISPLAY 'QTDE. DE ACIDENTES NESTA CIDADE...: ' QTD-MACID
           DISPLAY 'QTDE. TOTAL DE CIDADES PESQUISADAS: ' QTD-CID
           DISPLAY WS-HIFENS
           DISPLAY 'CIDADE C/ MENOR PORCENT. OBITO/ACI: ' WS-MIN-CID
           DISPLAY 'PORCENT. DE OBITO/ACI DESTA CIDADE: ' OBTACI '%'
           DISPLAY WS-HIFENS
           DISPLAY ' *========================================*'
           DISPLAY ' *   TOTAIS DE CONTROLE - CGPRG006        *'
           DISPLAY ' *----------------------------------------*'
           DISPLAY ' * REGISTROS LIDOS    - SYSIN  = ' WS-CTLIDO
           DISPLAY ' *========================================*'
           DISPLAY ' *----------------------------------------*'
           DISPLAY ' *      TERMINO NORMAL DO CGPRG006        *'
           DISPLAY ' *----------------------------------------*'
           .
      *---------------> FIM DO PROGRAMA CGPRG006 <-------------------*
