       IDENTIFICATION DIVISION.
      *=======================*
       PROGRAM-ID.   CGPRG005.
       AUTHOR.       CELSO GALLAO.
       DATE-WRITTEN. 20/09/2024.
       DATE-COMPILED. 09/05/2025.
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
           05  WS-CTH                 PIC 9(02).
           05  WS-CTM                 PIC 9(02).
           05  WS-AUXMED              PIC 9(02)V9999.
           05  WS-SEISMED             PIC ZZ.
           05  WS-SEISMED-A           PIC 99.
           05  WS-PERMED              PIC ZZ,99.
           05  WS-MEDIA               PIC ZZ,99.
           05  WS-MEDIA-A             PIC 99V99.
           05  WS-TOTMED              PIC ZZ,99.
           05  WS-TOTMED-A            PIC 99V99.
      *-----> ENTRADA - DADOS VIA SYSIN (NO JCL DE EXECUCAO)
       01  WS-REG-SYSIN.
           05 WS-NUMERO-IN        PIC 9(04).
           05 WS-NOME-IN          PIC X(20).
           05 WS-SEXO-IN          PIC X(01).
           05 WS-IDADE-IN         PIC 9(02).
           05 WS-CURSO-IN         PIC X(12).
           05 WS-NOTA1-IN         PIC 9(02)V99.
           05 WS-NOTA2-IN         PIC 9(02)V99.

       01  WS-REG-SYSOUT.
           05 WS-NUM              PIC 9(04).
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 WS-NOM              PIC X(20).
           05 FILLER              PIC X(02)        VALUE SPACES.
           05 WS-SEX              PIC X(01).
           05 FILLER              PIC X(04)        VALUE SPACES.
           05 WS-IDA              PIC Z9.
           05 FILLER              PIC X(04)        VALUE SPACES.
           05 WS-CUR              PIC X(12).
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 WS-NT1              PIC Z9,99.
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 WS-NT2              PIC Z9,99.
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 WS-MED              PIC Z9,99.
       01  WS-HIFENS              PIC X(80)        VALUE ALL '-'.

       01  WS-CAB.
           05 CAB-NUM             PIC X(04)        VALUE 'NUM'.
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 CAB-NOM             PIC X(20)        VALUE 'NOME'.
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 CAB-SEX             PIC X(03)        VALUE 'SEX'.
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 CAB-IDA             PIC X(05)        VALUE 'IDADE'.
           05 FILLER              PIC X(03)        VALUE SPACES.
           05 CAB-CUR             PIC X(12)        VALUE 'CURSO'.
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 CAB-NT1             PIC X(05)        VALUE 'NOTA1'.
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 CAB-NT2             PIC X(05)        VALUE 'NOTA2'.
           05 FILLER              PIC X(01)        VALUE SPACE.
           05 CAB-MED             PIC X(05)        VALUE 'MEDIA'.
       01  FILLER                 PIC X(35)        VALUE
           '****** FIM DA WORKING-STORAGE *****'.
      *
       PROCEDURE DIVISION.
      *==================*
      *--------------------------------------------------------------*
      *    PROCESSO PRINCIPAL
      *--------------------------------------------------------------*
       000-CGPRG005.

           PERFORM 010-INICIAR
           PERFORM 030-PROCESSAR UNTIL WS-FIM = 'S'
           PERFORM 090-TERMINAR
           STOP RUN
           .
      *--------------------------------------------------------------*
      *    PROCEDIMENTOS INICIAIS
      *--------------------------------------------------------------*
       010-INICIAR.
           DISPLAY WS-HIFENS
           DISPLAY "ATIVIDADE 5"
           DISPLAY "ALBERTO S.S. THEODORO"
           DISPLAY "CALCULO DA MEDIA DOS ALUNOS A PARTIR DA SYSIN"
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
              IF WS-SEXO-IN = 'F'
                 ADD 1 TO WS-CTM
              ELSE
                 ADD 1 TO WS-CTH
              END-IF
           END-IF
           .
      *--------------------------------------------------------------*
      *    PROCESSAR DADOS RECEBIDOS DA SYSIN ATE FIM DOS REGISTROS
      *-------------------------------------------------------------*
       030-PROCESSAR.

           COMPUTE WS-MEDIA-A = (WS-NOTA1-IN + WS-NOTA2-IN) / 2
           ADD WS-MEDIA-A TO WS-TOTMED-A
           MOVE WS-MEDIA-A TO WS-MED
           IF WS-MEDIA-A < 6
              ADD 1 TO WS-SEISMED-A
           END-IF
           MOVE WS-NUMERO-IN TO WS-NUM
           MOVE WS-NOME-IN TO WS-NOM
           MOVE WS-SEXO-IN TO WS-SEX
           MOVE WS-IDADE-IN TO WS-IDA
           MOVE WS-CURSO-IN TO WS-CUR
           MOVE WS-NOTA1-IN TO WS-NT1
           MOVE WS-NOTA2-IN TO WS-NT2
           DISPLAY WS-REG-SYSOUT

           PERFORM 025-LER-SYSIN
           .
      *--------------------------------------------------------------*
      *    PROCEDIMENTOS FINAIS
      *--------------------------------------------------------------*
       090-TERMINAR.

           COMPUTE WS-AUXMED = (WS-SEISMED-A / WS-CTLIDO) * 100
           MOVE WS-AUXMED TO WS-PERMED
           COMPUTE WS-AUXMED = WS-TOTMED-A / WS-CTLIDO
           MOVE WS-AUXMED TO WS-TOTMED
           MOVE WS-SEISMED-A TO WS-SEISMED
           DISPLAY ' *========================================*'
           DISPLAY ' *   TOTAIS DE CONTROLE - CGPRG005        *'
           DISPLAY ' *----------------------------------------*'
           DISPLAY ' * REGISTROS LIDOS..: ' WS-CTLIDO
           DISPLAY ' * TOTAL MULHERES...: ' WS-CTM
           DISPLAY ' * TOTAL HOMENS.....: ' WS-CTH
           DISPLAY ' * MEDIA GERAL DOS ALUNOS.......: ' WS-TOTMED
           DISPLAY ' * TOTAL DE ALUNOS COM MEDIA < 6: ' WS-SEISMED
           DISPLAY ' * % DE ALUNOS COM MEDIA < 6....: ' WS-PERMED '%'
           DISPLAY ' *========================================*'
           DISPLAY ' *----------------------------------------*'
           DISPLAY ' *      TERMINO NORMAL DO RSPRG005        *'
           DISPLAY ' *----------------------------------------*'
           .
      *---------------> FIM DO PROGRAMA CGPRG005 <-------------------*
