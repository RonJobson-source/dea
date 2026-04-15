       IDENTIFICATION DIVISION.
       PROGRAM-ID. PS01.
      *@COMPILE PARAMETERS
      *@PROGTYPE=CICS
      *@DB=YES
      *@SPP=YES
      *@MQ=NO
      *@SQL=NO
      *@COBSUBR=NO
      *@PHASE=PS01
      *@LNKMODE=RMODE=ANY,AMODE=31
      *@COMPILE PARAMETERS END
      *AUTHOR.RYAN BROOKS
      *DATE WRITTEN. JULY 2016.
      *****************************************************************
      *MAINTENANCE SECTION:                                           *
      *****************************************************************
170602*****************************************************************
170602*****************************************************************
170602* WHEN PS01 IS CHANGED, CHANGES TO PD05 MIGHT ALSO BE NECESSARY *
170602*****************************************************************
      *****************************************************************
251126* 11/26/25 XXX - FILER CODE
      * 11/12/24 PWW - PROJECT B-2246008 - ADD LOGIC FOR NEW CPSC PGA -
      *                CONSUMER PRODUCT SAFETY COMMISSION (CPS). NEW
      *                TABLE IS Q50 AND DOC TYPE IS 042. (241112)
      * 02/27/24 RJB - PROJECT B-1868567 - CHANGES TO APHIS DISCLAIM
      *                                  PROCESS (24058)
      * 12/05/23 PWW - PROJECT B-1858018 - ADD LOGIC FOR NEW EPA PGM
      *                FOR HYDROFLUOROCARBONS (HFC).  NEW TABLE IS Q48
      *                AND DOC TYPE IS 045. (231205)
      * 12/07/22 PJ  - B-1414673 ADD PS01 TO LINKAGE FOR ZD65 TO STOP
      *                DELETE OF APHIS LACEY RECORDS (221207)
      * 04/27/23 RJB - ADD NMFS COA LOGIC (Q47) (23117)
      * 08/13/21 RJB - ADD AMS NOP LOGIC  (Q46) (21225)
      * 09/03/20 RJB - PROJECT XXXXXXXXX - ADDED MORE LOGIC FOR FWS
      *                                    (Q35) (20246)
      * 07/29/20 LMO - PROJECT 202009474 - HANDLE TICS 124 AND 125
      *                                    FOR ATF PROCESSING (200729)
      * 01/15/18 PWW - PROJECT 201504221-0 - ADDED LOGIC FOR FWS (Q35)
      *                                      (180115).
      * 01/08/18 BSC - 201600874 - FIX APHIS CORE ACCESS (180108)
      * 12/08/17 LMO - 201802496 - RECOMPILE FOR Q45 TABLE
      * 10/10/17 JFT - PROJECT 201504213-28 - ADD PF23 PARTY NOTES FOR
      *                FDA (171010)
      * 09/01/17 PWW - PROJ 201803354-4 - CHANGES TO ALLOW ACCESS FROM
      *                APP 142-9.  (170901)
      * 08/28/17 BSC - PROJ 201802496 - ADD NMFS (SIM) Q45 (170828)
      * 07/06/17 RJB - PROJ 201504222 - ADD DEA Q37 (17187)
      *                               - ADD OMC Q39 (17187)
      * 06/02/17 RJB - PROJ 201504222 - ADD TB3 CODE FOR TTB (17157)
      * 06/02/17 DCR - PROJECT 201504213-1.1 - CHANGE TO TSCA/ODS LOGIC
      *                (170602)
      * 02/21/17 DCR - PROJECT 201617626-018.0 - CHANGE IN USE ERROR
      *                MESSAGE (170221)
      * 01/09/17 RJB PROJ 201504214 - PROTECT FDA DESCTIPTION WHEN    *
      *                               XCTL TO EZ28/EZ40 AND ELIMINATE
      *                               OPF SECURITY CHECK (17009)
      * 11/03/16 RJB PROJ 201504214 - MAKE SURE DATABASE IS PRESENT   *
      *              (HAS A TRI RECORD) (16308)                       *
      * 10/28/16 RJB PROJ 201504214 - CREATED PROGRAM                 *
      *****************************************************************
      *****************************************************************
      * PS01 - PGA DISPLAY SELECTION
      *****************************************************************
      *   THIS PROGRAM WILL DISPLAY ALL LINES WITH PGA DATA.
      *****************************************************************
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SOURCE-COMPUTER. IBM-370.
       OBJECT-COMPUTER. IBM-370.
       DATACOM SECTION.
           MONITOR IS CICS
           ID-AREA IS ID-AREA-IDENTIFIER
           PRINT NOGEN.
       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01  ID-AREA-IDENTIFIER          PIC X(32) VALUE 'PS01'.

       01  WS-DV-CIC-STARTS            PIC X(32) VALUE
           '**** DATAVIEW CIC STARTS ======>'.
       DATA-VIEW CIC-PS01-DVW   PREFIX IS 'CIC-'.
            EJECT

       01  WS-DV-CIL-STARTS            PIC X(32) VALUE
           '**** DATAVIEW CIL STARTS ======>'.
       DATA-VIEW CIL-PS01-DVW   PREFIX IS 'CIL-'.
            EJECT

       01  WS-DV-CIT-STARTS            PIC X(32) VALUE
           '**** DATAVIEW CIT STARTS ======>'.
       DATA-VIEW CIT-PS01-DVW   PREFIX IS 'CIT-'.
            EJECT

       01  WS-DV-CPR-STARTS            PIC X(32) VALUE
           '**** DATAVIEW CPR STARTS ======>'.
       DATA-VIEW CPR-PS01-DVW   PREFIX IS 'CPR-'.
            EJECT

171010 01  WS-DV-CIN-STARTS            PIC X(32) VALUE
171010     '**** DATAVIEW CIN STARTS ======>'.
171010 DATA-VIEW CIN-PS01-DVW   PREFIX IS 'CIN-'.
            EJECT

       01  WS-DV-ENC-STARTS            PIC X(32) VALUE
           '**** DATAVIEW ENC STARTS ======>'.
       DATA-VIEW ENC-WHOLE-REC  PREFIX IS 'ENC-'.
            EJECT

17009  01  WS-DV-ENT-STARTS            PIC X(32) VALUE
           '**** DATAVIEW ENT STARTS ======>'.
       DATA-VIEW ENT-WHOLE-REC  PREFIX IS 'ENT-'.
            EJECT

       01  WS-DV-ESM-STARTS            PIC X(32) VALUE
           '**** DATAVIEW ESM STARTS ======>'.
       DATA-VIEW ESM-PS01-DVW   PREFIX IS 'ESM-'.
            EJECT

       01  WS-DV-OPF-STARTS            PIC X(32) VALUE
           '**** DATAVIEW OPF STARTS ======>'.
       DATA-VIEW OPF-WHOLE-REC  PREFIX IS 'OPF-'.
            EJECT

171010 01  WS-DV-SHP-STARTS            PIC X(32) VALUE
171010     '**** DATAVIEW SHP STARTS ======>'.
171010 DATA-VIEW SHP-PS01-DVW   PREFIX IS 'SHP-'.
            EJECT

171010 01  WS-DV-TCW-STARTS            PIC X(32) VALUE
171010     '**** DATAVIEW TCW STARTS ======>'.
171010 DATA-VIEW TCW-PS01-DVW   PREFIX IS 'TCW-'.
            EJECT

171010 01  WS-DV-TPP-STARTS            PIC X(32) VALUE
171010     '**** DATAVIEW TPP STARTS ======>'.
171010 DATA-VIEW TPP-PS01-DVW   PREFIX IS 'TPP-'.
            EJECT

       01  WS-DV-Q01-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q01 STARTS ======>'.
       DATA-VIEW Q01-PS01-DVW   PREFIX IS 'Q01-'.
            EJECT

       01  WS-DV-Q07-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q07 STARTS ======>'.
       DATA-VIEW Q07-PS01-DVW   PREFIX IS 'Q07-'.
            EJECT

       01  WS-DV-Q08-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q08 STARTS ======>'.
       DATA-VIEW Q08-PS01-DVW   PREFIX IS 'Q08-'.
            EJECT

       01  WS-DV-Q10-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q10 STARTS ======>'.
       DATA-VIEW Q10-PS01-DVW   PREFIX IS 'Q10-'.
            EJECT

       01  WS-DV-Q15-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q15 STARTS ======>'.
       DATA-VIEW Q15-PS01-DVW   PREFIX IS 'Q15-'.
            EJECT

       01  WS-DV-Q16-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q16 STARTS ======>'.
       DATA-VIEW Q16-PS01-DVW   PREFIX IS 'Q16-'.
            EJECT

       01  WS-DV-Q19-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q19 STARTS ======>'.
       DATA-VIEW Q19-PS01-DVW   PREFIX IS 'Q19-'.
            EJECT

       01  WS-DV-Q20-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q20 STARTS ======>'.
       DATA-VIEW Q20-PS01-DVW   PREFIX IS 'Q20-'.
            EJECT

       01  WS-DV-Q21-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q21 STARTS ======>'.
       DATA-VIEW Q21-PS01-DVW   PREFIX IS 'Q21-'.
            EJECT

       01  WS-DV-Q29-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q29 STARTS ======>'.
       DATA-VIEW Q29-PS01-DVW   PREFIX IS 'Q29-'.
            EJECT

       01  WS-DV-Q30-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q30 STARTS ======>'.
       DATA-VIEW Q30-PS01-DVW   PREFIX IS 'Q30-'.
            EJECT

       01  WS-DV-Q31-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q31 STARTS ======>'.
       DATA-VIEW Q31-PS01-DVW   PREFIX IS 'Q31-'.
            EJECT

       01  WS-DV-Q32-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q32 STARTS ======>'.
       DATA-VIEW Q32-PS01-DVW   PREFIX IS 'Q32-'.
            EJECT

       01  WS-DV-Q33-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q33 STARTS ======>'.
       DATA-VIEW Q33-PS01-DVW   PREFIX IS 'Q33-'.
            EJECT

180115 01  WS-DV-Q35-STARTS            PIC X(32) VALUE
180115     '**** DATAVIEW Q35 STARTS ======>'.
180115 DATA-VIEW Q35-PS01-DVW   PREFIX IS 'Q35-'.
            EJECT

17187  01  WS-DV-Q37-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q37 STARTS ======>'.
       DATA-VIEW Q37-PS01-DVW   PREFIX IS 'Q37-'.
            EJECT

17187  01  WS-DV-Q39-STARTS            PIC X(32) VALUE
           '**** DATAVIEW Q39 STARTS ======>'.
       DATA-VIEW Q39-PS01-DVW   PREFIX IS 'Q39-'.
            EJECT

170828 01  WS-DV-Q45-STARTS            PIC X(32) VALUE
170828     '**** DATAVIEW Q45 STARTS ======>'.
170828 DATA-VIEW Q45-PS01-DVW   PREFIX IS 'Q45-'.
            EJECT

21225  01  WS-DV-Q46-STARTS            PIC X(32) VALUE
21225      '**** DATAVIEW Q46 STARTS ======>'.
21225  DATA-VIEW Q46-PS01-DVW   PREFIX IS 'Q46-'.
            EJECT

23117  01  WS-DV-Q47-STARTS            PIC X(32) VALUE
23117      '**** DATAVIEW Q47 STARTS ======>'.
23117  DATA-VIEW Q47-PS01-DVW   PREFIX IS 'Q47-'.
            EJECT

231205 01  WS-DV-Q48-STARTS            PIC X(32) VALUE
231205     '**** DATAVIEW Q48 STARTS ======>'.
231205 DATA-VIEW Q48-PS01-DVW   PREFIX IS 'Q48-'.
            EJECT

241112 01  WS-DV-Q50-STARTS            PIC X(32) VALUE
241112     '**** DATAVIEW Q50 STARTS ======>'.
241112 DATA-VIEW Q50-PS01-DVW   PREFIX IS 'Q50-'.
            EJECT

       01  WS-DV-PC1-STARTS            PIC X(32) VALUE
           '**** DATAVIEW PC1 STARTS ======>'.
       DATA-VIEW PC1-WHOLE-REC  PREFIX IS 'PC1-'.
            EJECT

       01  WS-DV-PC2-STARTS            PIC X(32) VALUE
           '**** DATAVIEW PC2 STARTS ======>'.
       DATA-VIEW PC2-WHOLE-REC  PREFIX IS 'PC2-'.
            EJECT


       01  WS-DV-SEA-STARTS            PIC X(32) VALUE
           '**** DATAVIEW SEA STARTS ======>'.
       DATA-VIEW SEA-WHOLE-REC  PREFIX IS 'SEA-'.
            EJECT

16308  01  WS-DV-TRI-STARTS            PIC X(32) VALUE
           '**** DATAVIEW TRI STARTS ======>'.
       DATA-VIEW TRI-WHOLE-REC  PREFIX IS 'TRI-'.
            EJECT


       01  WS-CEZ00TS-START            PIC X(32) VALUE
           '**** CEZ00TS STARTS ****      >'.
-INC CEZ00TS                                                                   %
           EJECT

       01  WS-CPS00TS-START            PIC X(32) VALUE
           '**** CPS00TS STARTS ****      >'.
-INC CPS00TS                                                                   %
           EJECT

       01  WS-CPSMPTS-START            PIC X(32) VALUE
           '**** CPSMPTS STARTS ****      >'.
-INC CPSMPTS                                                                   %
           EJECT

       01  WS-PSM011-START             PIC X(32) VALUE
           '**** PSM011  STARTS ****      >'.
-INC PSM011                                                                    %
           EJECT

       01  WS-CBD00TS-STARTS           PIC X(32) VALUE
           '**** CBD00TS STARTS ****      >'.
-INC CBD00TS                                                                   %
           EJECT

       01  WS-ZAX17WS-STARTS           PIC X(32) VALUE
           '**** ZAX17WS STARTS ****      >'.
-INC ZAX17WS                                                                   %
           EJECT

       01  WS-CZA21CR-STARTS           PIC X(32) VALUE
           '**** CZA21CR STARTS ****      >'.
-INC CZA21CR                                                                   %
           EJECT

       01  WS-CZB40CR-STARTS           PIC X(32) VALUE
           '**** CZB40CR STARTS ****      >'.
-INC CZB40CR                                                                   %
           EJECT

      *01  WS-CZE35CR-STARTS           PIC  X(32) VALUE
      *    '*** CZE35CR INCLUDE STARTS ====>'.

      *-INC CZE35CR
       01  WS-CZD65CR-STARTS           PIC  X(32) VALUE
           '*** CZD65CR INCLUDE STARTS ====>'.

-INC CZD65CR                                                                   %

       01  WS-CZE71CR-STARTS           PIC  X(32) VALUE
           '*** CZE71CR INCLUDE STARTS ====>'.

-INC CZE71CR                                                                   %

       01  WS-CDC00TS-STARTS           PIC X(32) VALUE
           '**** CDC00TS STARTS ****      >'.
-INC CDC00TS                                                                   %
           EJECT

       01  WS-CTCAUTS-STARTS           PIC X(32) VALUE
           '**** CTCAUTS STARTS ****      >'.
-INC CTCAUTS                                                                   %
           EJECT
       01  WS-CR20ATS-STARTS           PIC X(32) VALUE
           '**** CR20ATS STARTS ****      >'.
-INC CR20ATS                                                                   %
            EJECT
       01  WS-CE99RD-STARTS            PIC X(32) VALUE
           '**** CE99RD  STARTS ****      >'.
-INC CE99RD                                                                    %

       01  WS-CWTRFAS1-STARTS          PIC X(32) VALUE
           '**** CWTRFAS1 STARTS ****     >'.
-INC CWTRFAS1                                                                  %

       01  WS-CZA91CR-STARTS           PIC X(32) VALUE
           '**** CZA91CR STARTS ****      >'.
-INC CZA91CR                                                                   %

       01  WS-CATTRWS-STARTS           PIC X(32) VALUE
           '**** CATTRWS STARTS ****      >'.
-INC CATTRWS                                                                   %
           EJECT

       01  WS-DFHAID-STARTS            PIC X(32) VALUE
           '***** DFHAID STARTS ****      >'.
           COPY DFHAID.
           EJECT
       01  PROGRAM-SPECIFIC.
           05 FILLER                   PIC X(32) VALUE
              '**** PROGRAM  STARTS ****     >'.
           05  WS-IN-USE-MSG.
               10  FILLER              PIC  X(23) VALUE
                   '997 SHIPMENT IN USE BY '.
               10  WS-IN-USE-TERMID    PIC  X(04) VALUE SPACES.
170221         10  FILLER              PIC  X(39) VALUE ', VERIFY'.
           05  WS-SAVE-CURR-PAGE       PIC S9(04)  COMP
                                                   VALUE +0.
170602     05  WS-EP7-FLAG             PIC  X(01)  VALUE SPACES.
170602     05  WS-EP8-FLAG             PIC  X(01)  VALUE SPACES.
           05  WS-KEY-ENT              PIC  X(11)  VALUE SPACES.
           05  WS-SUB                  PIC S9(03)  VALUE ZERO.
           05  WS-PGA-SUB              PIC  9(03)  VALUE ZERO.
           05  WS-MAX-ON-PAGE          PIC  9(03)  VALUE  14.
           05  WS-LINE-SW              PIC  X(01)  VALUE SPACES.
           05  WS-PAGE-FULL-SW         PIC  X(01)  VALUE SPACES.
           05  WS-PAGE                 PIC  9(07)  VALUE ZEROES.
           05  WS-TOT-HTS              PIC  9(05)  VALUE ZEROS.
           05  WS-FIND-LINE-COUNT      PIC  9(05)  VALUE ZEROS.
           05  WS-LINE-COUNT           PIC  9(05)  VALUE ZEROS.
           05  WS-PC2-FOUND-COUNT      PIC  9(05)  VALUE ZEROS.
           05  WS-LAST-GKT-KEY-N       PIC  9(11)  VALUE ZEROES.
           05  WS-SAVE-KEY-ENT         PIC  X(11)  VALUE SPACES.
           05  WS-FUNCTION-SEA-SW      PIC  X(01)  VALUE SPACES.
           05  WS-PC2-SEQ-NO           PIC  9(07)  VALUE ZEROES.
           05  WS-LAST-ARCHIVED-VERSION
                                       PIC  9(03) VALUE ZERO.
           05 WS-FOUND-SW              PIC X(01)  VALUE SPACES.
              88 A-RECORD-IS-FOUND                VALUE 'Y'.

           05 WS-FOUND-PC1-SW          PIC X(01) VALUE SPACES.

           05 WS-FOUND-IN-DB-FLAG      PIC X(01) VALUE SPACES.
           05 WS-INV-SEQ-NO            PIC 9(03)  VALUE ZEROES.
           05 WS-CLASSREC-FLAG         PIC X(01) VALUE SPACES.
           05 WS-CLASS-LENGTH          PIC S9(4) COMP
                                                 VALUE +0150.
           05 WS-CLASREC-KEY.
              10 WS-SHIPPER-NO         PIC X(09) VALUE SPACE.
              10 FILLER                PIC X(04) VALUE '0001'.

           05  WS-BOX-KEY.
              10 WS-BOX-GKT            PIC 9(11) VALUE ZEROES.
              10 FILLER                PIC X(01) VALUE SPACES.
              10 WS-BOX-TABLE          PIC X(03) VALUE SPACES.

           05  WS-ENC-KEY.
               10  WS-ENC-KEY-BROKER-NUM
                                       PIC  X(03) VALUE SPACES.
               10  WS-ENC-KEY-RELEASE-NUM
                                       PIC  X(07) VALUE SPACES.
               10  WS-ENC-KEY-CHECK-DIGIT
                                       PIC  X(01) VALUE SPACES.

           05  WS-PROCESS-KEY.
               10  WS-KEY-CIT.
                   15  WS-KEY-CIC.
                       20  WS-KEY-CIL.
                           25  WS-KEY-CIN.
                               30  WS-KEY-SHP
                                       PIC 9(11).
                               30  WS-INV-ID
                                       PIC 9(07).
                           25  WS-LINE-ID
                                       PIC 9(07).
                       20  WS-LINE-CLS-ID
                                       PIC 9(02).
                   15  WS-TAR-LINE-ID  PIC 9(02).
               10  WS-PRODUCT-SEQ      PIC 9(05).



           05 SYSTEM-ID                PIC  X(04) VALUE SPACES.
               88  SYSID-TEST                     VALUE 'TST1'.

           05 WS-XCTL-TRAN.
               10 WS-XCTL-PROGRAM      PIC X(04).
               10 FILLER               PIC X(04) VALUE SPACES.

           05 WS-OPID                  PIC X(03) VALUE SPACE.

           05 WS-ASK-TIME              PIC S9(15) COMP-3.

           05 WS-YEAR                  PIC 9(08)  COMP.

           05 WS-YEAR-WORK             PIC 9(08) VALUE ZEROES.

           05 WS-YEAR-CCYY             REDEFINES
              WS-YEAR-WORK.
              10 FILLER                PIC 9(04).
              10 WS-YEAR-LAST-4.
                 15 WS-YEAR-CC         PIC 9(02).
                 15 WS-YEAR-LAST-2     PIC 9(02).

           05 WS-CURRENT-YYYYDDD.
              10 WS-JJ-CC              PIC 9(02) VALUE ZEROES.
              10 WS-JJ-YYDDD           PIC 9(05) VALUE ZEROES.
           05 WS-CURRENT-YYYYDDD-N     REDEFINES
               WS-CURRENT-YYYYDDD      PIC 9(07).

           05 WS-CURRENT-YYYYMMDD.
               10 WS-GG-CC             PIC 9(02) VALUE ZEROES.
               10 WS-GG-YYMMDD         PIC 9(06) VALUE ZEROES.
           05 WS-CURRENT-YYYYMMDD-N    REDEFINES
               WS-CURRENT-YYYYMMDD     PIC 9(08).
           05 WS-CURRENT-YYYYMMDD-A    REDEFINES
               WS-CURRENT-YYYYMMDD.
               10 WS-CURRENT-CC        PIC 9(02).
               10 WS-CURRENT-YY        PIC 9(02).
               10 WS-CURRENT-MM        PIC 9(02).
               10 WS-CURRENT-DD        PIC 9(02).

           05 WS-CURRENT-TIME          PIC 9(06) VALUE ZERO.
           05 WS-CURRENT-TIME-A        REDEFINES WS-CURRENT-TIME.
               10 WS-CURR-TIME-HH      PIC 9(02).
               10 WS-CURR-TIME-MM      PIC 9(02).
               10 WS-CURR-TIME-SS      PIC 9(02).

           05 WS-UNDSCR                PIC X(80) VALUE ALL '_'.

           05 WS-DELETE-RESOURCE-CD    PIC X(05)  VALUE '00287'.

           05 WS-ZAX49-LINK-LEN        PIC S9(04) COMP VALUE +80.

           05 WS-TARIFF-KEY.
               15 WS-TARIFF-NUM-KEY    PIC X(10).
               15 WS-TARIFF-DATE-KEY   PIC S9(8) COMP.
               15 WS-TARIFF-VER-KEY    PIC S9(4) COMP.

           05 WS-TARIFF-LEN            PIC 9(4) COMP  VALUE 2480.

           05 WS-MAX-TARIFF-LEN        PIC 9(4) COMP  VALUE 2480.


       01  E99-PASS-RECORD.
           02 E99-KEY.
              03 E99-KEY-USTS-NUMBER.
                 04 E99-KEY-USTS-PART1 PIC X(04).
                 04 E99-KEY-USTS-PART2 PIC X(02).
                 04 E99-KEY-USTS-PART3 PIC X(04).
              03 FILLER REDEFINES E99-KEY-USTS-NUMBER.
                 04 E99-KEY-USTS-LESS-STAT
                                       PIC X(08).
                 04 FILLER             PIC X(02).
              03 FILLER REDEFINES E99-KEY-USTS-NUMBER.
                 04 E99-KEY-TSUSA-NUMBER
                                       PIC X(07).
                 04 FILLER             PIC X(03).
              03 FILLER                PIC X(06).
           02 FILLER                   PIC X(2464).

           EJECT

       LINKAGE SECTION.

-INC CTCTUATC                                                                  %
           02  TCTUA-SELECTIVITY-DATA REDEFINES
               TCTUA-PROGRAM-SPECIFIC-AREA.
               05  FILLER                  PIC X(24).
               05  TCTUA-EN-FLAG           PIC X(01).
               05  TCTUA-EN-RETURN-FLAG    PIC X(01).
               05  TCTUA-EN-RETURN-PGM     PIC X(08).
               05  FILLER                  PIC X(26).
           EJECT


       01  CLASS-RECORD.
           02  FILLER                  PIC X(14).
           02  CLASS-NEXT-LINE         PIC 9999.
           02  FILLER                  PIC X(12).
           02  RECORD-STATUS           PIC 9.
               88  CLASS-REC-DELETED          VALUE 9.
           02  FILLER                  PIC X(119).
            EJECT
       PROCEDURE DIVISION.

       0000-INITIALIZATION-ROUTINE.

           EXEC CICS HANDLE CONDITION
                     MAPFAIL (9902-TRANSFER-TO-S03B)
                     ERROR (9999-UNEXPECTED-CONDITION)
           END-EXEC

           EXEC CICS HANDLE ABEND
                     PROGRAM('S06B')
           END-EXEC

           EXEC CICS ADDRESS
                     TCTUA (ADDRESS OF TCTUA-TERMINAL-CLASS)
           END-EXEC

           EXEC CICS ASSIGN
                     OPID (WS-OPID)
           END-EXEC

           EXEC CICS ASSIGN
                     SYSID (SYSTEM-ID)
           END-EXEC

           MOVE 'PS01'                   TO CALL-ZAX33-PROGRAM

           EXEC CICS ASKTIME
                     ABSTIME(WS-ASK-TIME)
           END-EXEC

           EXEC CICS FORMATTIME
                     ABSTIME(WS-ASK-TIME)
                     YEAR(WS-YEAR)
                     YYMMDD(WS-GG-YYMMDD)
                     YYDDD(WS-JJ-YYDDD)
                     TIME(WS-CURRENT-TIME)
           END-EXEC

           MOVE WS-YEAR                TO WS-YEAR-WORK
           MOVE WS-YEAR-CC             TO WS-JJ-CC
                                          WS-GG-CC

           MOVE EIBTRMID               TO PS00-TERM
                                          PSMP-TERM
                                          EZ00-TERM
                                          BD00-TERM
                                          R20A-TERM
                                          TCAU-TERM

           DO 7050-READ-PS00-QUEUE
           DO 7175-READ-PSMP-QUEUE

           IF TCTUA-JOB-FLOW EQUAL '0'
               IF PS00-FROM-APP22-SW  = 'Y'   OR
170901            PS00-FROM-APP142-SW = 'Y'
17009 *           DO 7800-CHECK-SECURITY
                  MOVE PS00-KEY-ENT    TO PS00-PS01-KEY-ENT
                  MOVE 'Y'             TO PS00-NEW-ENTRY-SW
16308             DO 5110-READ-TRI
16308             IF WS-MSG-KEY > 0
16308                DO 8000-SEND-MAP
16308             ENDIF
                  DO 0100-LOAD-ENTRY
               ELSE
                  DO 7100-DELETE-PSMP-QUEUE
                  DO 7075-DELETE-PS00-QUEUE
                  INITIALIZE PS00-PS01-AREA
                  INITIALIZE PS00-KEY-ENT
                  DO 7000-WRITE-PS00-QUEUE
17009 *           DO 7800-CHECK-SECURITY
                  DO 8000-SEND-MAP
               ENDIF
           ENDIF




           IF TCTUA-JOB-FLOW EQUAL '1'
               DO 1000-PROCESS-PSM011-MAP
           ENDIF


           IF TCTUA-JOB-FLOW EQUAL '2'
               IF PS00-PS01-RETURN-TRANS-ID > SPACES
                  MOVE PS00-PS01-RETURN-TRANS-ID
                                      TO PS00-RETURN-TRANS-ID
                  MOVE PS00-PS01-ESCAPE-TRANS-ID
                                      TO PS00-ESCAPE-TRANS-ID
                  MOVE PS00-PS01-RETURN-JOB-FLOW
                                      TO PS00-RETURN-JOB-FLOW
                  MOVE PS00-PS01-ESCAPE-JOB-FLOW
                                      TO PS00-ESCAPE-JOB-FLOW
               ENDIF

               DO 1500-RETURN-PD-VD-OR-EZ-EDIT
           ENDIF


           IF TCTUA-JOB-FLOW EQUAL '3'
               DO 1600-RETURN-FROM-EZ-SERIES
           ENDIF


           EXEC CICS RETURN
           END-EXEC
           GOBACK
           EJECT


      ****************************************************************
      * 0100-LOAD-ENTRY - AFTER GETTING ENTRY NUMBER, LOAD THE PS01  *
      *                   SCREEN WITH PGA DATA                       *
      ****************************************************************
       0100-LOAD-ENTRY.
           DO 7100-DELETE-PSMP-QUEUE
           INITIALIZE PSMP-PS01-MAP-DATA
           INITIALIZE PS00-PS01-AREA
           INITIALIZE WS-PROCESS-KEY
           MOVE PS00-KEY-ENT       TO PS00-PS01-KEY-ENT
           MOVE WS-UNDSCR          TO SELLNEI
           MOVE WS-UNDSCR          TO VIEWI
           MOVE +1                 TO PS00-PS01-CURR-PAGE
           DO 0200-BUILD-PSMP-QUEUE
           MOVE '1'                TO WS-FUNCTION-SEA-SW
           DO 0205-READ-SEA
           DO 0210-READ-PC1

           DO 0500-GET-RECORD-COUNTS

           IF PS00-PS01-RETURN-TRANS-ID > SPACES
              MOVE PS00-PS01-RETURN-TRANS-ID
                                  TO PS00-RETURN-TRANS-ID
              MOVE PS00-PS01-ESCAPE-TRANS-ID
                                  TO PS00-ESCAPE-TRANS-ID
              MOVE PS00-PS01-RETURN-JOB-FLOW
                                  TO PS00-RETURN-JOB-FLOW
              MOVE PS00-PS01-ESCAPE-JOB-FLOW
                                  TO PS00-ESCAPE-JOB-FLOW
           ENDIF

           DO 0230-CHECK-FOR-Q01
           DO 0240-CHECK-FOR-Q07
           DO 0250-CHECK-FOR-Q08
           DO 0260-CHECK-FOR-Q10
           DO 0270-CHECK-FOR-Q15
           DO 0280-CHECK-FOR-Q16
           DO 0290-CHECK-FOR-Q19
           DO 0300-CHECK-FOR-Q20
           DO 0310-CHECK-FOR-Q21
           DO 0320-CHECK-FOR-Q29
           DO 0330-CHECK-FOR-Q30
           DO 0340-CHECK-FOR-Q31
           DO 0350-CHECK-FOR-Q32
           DO 0360-CHECK-FOR-Q33
17187      DO 0370-CHECK-FOR-Q39
17187      DO 0380-CHECK-FOR-Q37
170828     DO 0390-CHECK-FOR-Q45
180115     DO 0396-CHECK-FOR-Q35
21225      DO 0398-CHECK-FOR-Q46
23117      DO 0400-CHECK-FOR-Q47
231205     DO 0402-CHECK-FOR-Q48
241112     DO 0404-CHECK-FOR-Q50

      ****************************************************************
      * ADD ADDITIONAL AGENCIES HERE (E.G. 0250-CHECK-FOR-QXX)       *
      ****************************************************************

           IF WS-SUB > ZEROES
              ADD 1                TO PSMP-QUEUE-ITEM
                                      PS00-PS01-LAST-PAGE
              DO 7125-WRITE-PSMP-QUEUE
           ENDIF

           IF WS-SUB = ZERO
              MOVE -1                TO RELNUML
      * ERROR - NO RECORDS FOUND
              MOVE 00086             TO WS-MSG-KEY
           ENDIF

           MOVE +1                 TO PSMP-QUEUE-ITEM
           DO 5800-LOAD-MAP-FIELDS
           DO 8000-SEND-MAP




      ****************************************************************
      * 0200-BUILD-PSMP-QUEUE - BUILDS THE PSMP QUEUE TO HOUSE PGA   *
      *                         DATA.                                *
      ****************************************************************
       0200-BUILD-PSMP-QUEUE.

           MOVE ZEROES                 TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           MOVE 0                      TO WS-SUB



      ****************************************************************
      * 0205-READ-SEA. READS SEA                                     *
      ****************************************************************
       0205-READ-SEA.
           FOR FIRST 1 SEA-WHOLE-REC
               WHERE (SEA-KEY-ENT           = PS00-KEY-ENT  AND
                      SEA-SHIPMENT-TYPE-CD  = 'TGI')

              IF WS-FUNCTION-SEA-SW = '1'
                  MOVE SEA-KEY-SHP        TO PS00-KEY-SHP
                                             WS-KEY-SHP
              ENDIF
              IF WS-FUNCTION-SEA-SW = '2'
                  MOVE 'Y'                TO WS-FOUND-IN-DB-FLAG
              ENDIF

           WHEN NONE
              INITIALIZE SEA-WHOLE-REC-WORKAREA
              IF WS-FUNCTION-SEA-SW = '1'
                 MOVE ZEROES                TO PS00-KEY-SHP
                                             WS-KEY-SHP
              ENDIF
              IF WS-FUNCTION-SEA-SW = '2'
                 MOVE ' '                TO WS-FOUND-IN-DB-FLAG
              ENDIF
           WHEN ERROR
               MOVE 'SEA'                 TO CALL-ZAX33-TABLE
               MOVE 'FOR 0205 '           TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-ENT          TO CALL-ZAX33-KEY-VAL
               MOVE SEA-WHOLE-REC-RA-STATUS-CODE
                                          TO CALL-ZAX33-P-RET-CODE
               MOVE SEA-WHOLE-REC-RA-UPDATE
                                          TO CALL-ZAX33-S-RET-CODE
               FREE SET SEA-WHOLE-REC
               DO 9900-FREE-SET
           ENDFOR




      ****************************************************************
      * 0210-READ-PC1. READS PC1                                     *
      ****************************************************************
       0210-READ-PC1.
           FOR FIRST 1 PC1-WHOLE-REC
           WHERE (PC1-KEY-ESM = PS00-KEY-ENT)
           ORDER BY DESCENDING PC1-KEY-GKT

               MOVE PC1-KEY-GKT      TO PS00-KEY-GKT



           WHEN NONE
               MOVE ZEROES             TO PS00-KEY-GKT
           WHEN ERROR
               MOVE 'PC1'              TO CALL-ZAX33-TABLE
               MOVE '0210 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-ENT       TO CALL-ZAX33-KEY-VAL
               MOVE PC1-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC1-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR



      ****************************************************************
      * 0220-READ-PC2. READS PC2 FOR LAST RECORD FOR THAT AGENCY     *
      ****************************************************************
       0220-READ-PC2.
           IF PS00-KEY-GKT  NUMERIC   AND
              PS00-KEY-GKT  > ZEROES
             FOR FIRST 1 PC2-WHOLE-REC
             WHERE (PC2-KEY-GKT     = PS00-KEY-GKT                   AND
                    PC2-KEY-Q-TABLE = PSMP-PS01-PROCESS-KEY (WS-SUB) AND
                    PC2-Q-TABLE     = PSMP-PS01-SOURCE-TABLE(WS-SUB))
                 ORDER DESCENDING PC2-KEY-PC2

               IF PC2-ACTION-CD = 'P'
170901            MOVE 'PEND'          TO PSMP-PS01-FTN-STATUS (WS-SUB)
               ELSE
                  IF PC2-ACTION-CD = 'S'
170901               MOVE 'SENT'       TO PSMP-PS01-FTN-STATUS (WS-SUB)
                  ELSE
170901               MOVE '    '       TO PSMP-PS01-FTN-STATUS (WS-SUB)
                  ENDIF
               ENDIF

             WHEN NONE
170901         MOVE SPACES             TO PSMP-PS01-FTN-STATUS (WS-SUB)
             WHEN ERROR
               INITIALIZE              WS-BOX-KEY
               MOVE PS00-KEY-GKT       TO WS-BOX-GKT
               MOVE PSMP-PS01-SOURCE-TABLE(WS-SUB)
                                       TO WS-BOX-TABLE
               MOVE 'PC2'              TO CALL-ZAX33-TABLE
               MOVE '0220 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-BOX-KEY         TO CALL-ZAX33-KEY-VAL
               MOVE PC2-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC2-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
             ENDFOR
           ELSE
170901         MOVE SPACES             TO PSMP-PS01-FTN-STATUS (WS-SUB)
           ENDIF



      ****************************************************************
      * 0230-CHECK-FOR-Q01 - IF Q01 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************
       0230-CHECK-FOR-Q01.

           FOR EACH Q01-PS01-DVW
           WHERE (Q01-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q01-KEY-Q01
               MOVE  Q01-KEY-Q01       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0235-LOAD-DATA
           WHEN NONE
               INITIALIZE Q01-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q01'              TO CALL-ZAX33-TABLE
               MOVE '0230 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q01-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q01-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0235-LOAD-DATA.                                              *
      ****************************************************************
       0235-LOAD-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q01-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q01-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q01-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'EPA'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'VNE'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q01-DISCLAIMED-CD > SPACES
              MOVE 'VNE DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              IF Q01-EPA-FORM-3520-1
                 MOVE 'EPA 3520-1'     TO PSMP-PS01-FORM    (WS-SUB)
              ELSE
                 MOVE 'EPA 3520-21'    TO PSMP-PS01-FORM    (WS-SUB)
              ENDIF
           ENDIF

170901     IF Q01-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q01-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q01-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q01-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q01-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q01-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q01-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q01-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q01-PGA-LINE-STATUS-CD = '  '  AND
170901        Q01-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q01-KEY-Q01            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q01'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2


      ****************************************************************
      * 0240-CHECK-FOR-Q07 - IF Q07 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0240-CHECK-FOR-Q07.

           FOR EACH Q07-PS01-DVW
           WHERE (Q07-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q07-KEY-Q07
               MOVE  Q07-KEY-Q07       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0245-LOAD-DATA
           WHEN NONE
               INITIALIZE Q07-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q07'              TO CALL-ZAX33-TABLE
               MOVE '0240 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q07-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q07-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0245-LOAD-DATA.                                              *
      ****************************************************************
       0245-LOAD-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q07-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q07-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q07-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'EPA'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'ODS'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q07-PROGRAM-CD = 'ODS'
170602        MOVE 'EPA'               TO PSMP-PS01-PGA-CD  (WS-SUB)
170602        MOVE 'ODS'               TO PSMP-PS01-PGM-CD  (WS-SUB)
              IF Q07-ODS-DISCLAIMED-CD > SPACES
                 MOVE 'ODS DISCLM'     TO PSMP-PS01-FORM    (WS-SUB)
170602           IF Q07-DECLARATION-CD > SPACES
170602              MOVE 'EPA TSC   '  TO PSMP-PS01-FORM    (WS-SUB)
170602           ENDIF
170602        ELSE
170602           MOVE 'EPA ODS/TSC'    TO PSMP-PS01-FORM    (WS-SUB)
170602        ENDIF
           ENDIF

           IF Q07-PROGRAM-CD = 'TSC'
170602        MOVE 'EPA'               TO PSMP-PS01-PGA-CD  (WS-SUB)
170602        MOVE 'TSC'               TO PSMP-PS01-PGM-CD  (WS-SUB)
              IF Q07-TSC-DISCLAIMED-CD > SPACES
                 MOVE 'TSC DISCLM'     TO PSMP-PS01-FORM    (WS-SUB)
              ELSE
                 MOVE 'EPA TSC   '     TO PSMP-PS01-FORM    (WS-SUB)
              ENDIF
           ENDIF

170901     IF Q07-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q07-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q07-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q07-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q07-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q07-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q07-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q07-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q07-PGA-LINE-STATUS-CD = '  '  AND
170901        Q07-TSC-DISCLAIMED-CD  = ' '   AND
170901        Q07-ODS-DISCLAIMED-CD  = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q07-KEY-Q07            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q07'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2


      ****************************************************************
      * 0250-CHECK-FOR-Q08 - IF Q08 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0250-CHECK-FOR-Q08.

           FOR EACH Q08-PS01-DVW
           WHERE (Q08-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q08-KEY-Q08
               MOVE  Q08-KEY-Q08       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0255-LOAD-Q08-DATA
           WHEN NONE
               INITIALIZE Q08-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q08'              TO CALL-ZAX33-TABLE
               MOVE '0250 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q08-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q08-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0255-LOAD-Q08-DATA.                                          *
      ****************************************************************
       0255-LOAD-Q08-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q08-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q08-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q08-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'EPA'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE Q08-PROGRAM-CD         TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q08-DISCLAIMED-CD > SPACES
              MOVE 'PS DISCLM '        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'EPA 3540-1'        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q08-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q08-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q08-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q08-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q08-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q08-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q08-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q08-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q08-PGA-LINE-STATUS-CD = '  '  AND
170901        Q08-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q08-KEY-Q08            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q08'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2


      ****************************************************************
      * 0260-CHECK-FOR-Q10 - IF Q10 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0260-CHECK-FOR-Q10.

           FOR EACH Q10-PS01-DVW
           WHERE (Q10-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q10-KEY-Q10
               MOVE  Q10-KEY-Q10       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0265-LOAD-Q10-DATA
           WHEN NONE
               INITIALIZE Q10-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q10'              TO CALL-ZAX33-TABLE
               MOVE '0260 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q10-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q10-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0265-LOAD-Q10-DATA.                                          *
      ****************************************************************
       0265-LOAD-Q10-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q10-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q10-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q10-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'FSI'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'FSI'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q10-DISCLAIMED-CD > SPACES
              MOVE 'FSI DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'FSI 9540-1'        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q10-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q10-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q10-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q10-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q10-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q10-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q10-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q10-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q10-PGA-LINE-STATUS-CD = '  '  AND
170901        Q10-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q10-KEY-Q10            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q10'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2


      ****************************************************************
      * 0270-CHECK-FOR-Q15 - IF Q15 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0270-CHECK-FOR-Q15.

           FOR EACH Q15-PS01-DVW
           WHERE (Q15-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q15-KEY-Q15
               MOVE  Q15-KEY-Q15       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0275-LOAD-Q15-DATA
           WHEN NONE
               INITIALIZE Q15-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q15'              TO CALL-ZAX33-TABLE
               MOVE '0270 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q15-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q15-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0275-LOAD-Q15-DATA.                                          *
      ****************************************************************
       0275-LOAD-Q15-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q15-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q15-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q15-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'NHT'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'NHT'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q15-DISCLAIMED-CD > SPACES
              MOVE 'NHT DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'NHT HS-7  '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q15-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q15-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q15-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q15-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q15-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q15-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q15-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q15-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q15-PGA-LINE-STATUS-CD = '  '  AND
170901        Q15-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q15-KEY-Q15            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q15'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2


      ****************************************************************
      * 0280-CHECK-FOR-Q16 - IF Q16 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0280-CHECK-FOR-Q16.

           FOR EACH Q16-PS01-DVW
           WHERE (Q16-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q16-KEY-Q16
               MOVE  Q16-KEY-Q16       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0285-LOAD-Q16-DATA
           WHEN NONE
               INITIALIZE Q16-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q16'              TO CALL-ZAX33-TABLE
               MOVE '0280 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q16-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q16-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0285-LOAD-Q16-DATA.                                          *
      ****************************************************************
       0285-LOAD-Q16-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q16-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q16-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q16-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'FDA'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'FDA'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q16-DISCLAIMED-CD > SPACES
              MOVE 'FDA DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'FDA       '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q16-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q16-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q16-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q16-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q16-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q16-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q16-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q16-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q16-PGA-LINE-STATUS-CD = '  '  AND
170901        Q16-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q16-KEY-Q16            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q16'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2


      ****************************************************************
      * 0290-CHECK-FOR-Q19 - IF Q19 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0290-CHECK-FOR-Q19.

           FOR EACH Q19-PS01-DVW
           WHERE (Q19-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q19-KEY-Q19
               MOVE  Q19-KEY-Q19       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0295-LOAD-Q19-DATA
           WHEN NONE
               INITIALIZE Q19-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q19'              TO CALL-ZAX33-TABLE
               MOVE '0290 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q19-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q19-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0295-LOAD-Q19-DATA.                                          *
      ****************************************************************
       0295-LOAD-Q19-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q19-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q19-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q19-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'DTC'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'DTC'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q19-DISCLAIMED-CD > SPACES
              MOVE 'DTC DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'DDTC      '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q19-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q19-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q19-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q19-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q19-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q19-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q19-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q19-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q19-PGA-LINE-STATUS-CD = '  '  AND
170901        Q19-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q19-KEY-Q19            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q19'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2


      ****************************************************************
      * 0300-CHECK-FOR-Q20 - IF Q20 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0300-CHECK-FOR-Q20.

           FOR EACH Q20-PS01-DVW
           WHERE (Q20-KEY-SHP    = WS-KEY-SHP)
            ORDER BY Q20-KEY-Q20
               MOVE  Q20-KEY-Q20       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0305-LOAD-Q20-DATA
           WHEN NONE
               INITIALIZE Q20-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q20'              TO CALL-ZAX33-TABLE
               MOVE '0300 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q20-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q20-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0305-LOAD-Q20-DATA.                                          *
      ****************************************************************
       0305-LOAD-Q20-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q20-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q20-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q20-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'TTB'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'TTB'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q20-DISCLAIMED-CD > SPACES
              MOVE 'TTB DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'TTB       '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q20-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q20-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q20-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q20-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q20-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q20-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q20-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q20-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q20-PGA-LINE-STATUS-CD = '  '  AND
170901        Q20-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q20-KEY-Q20            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q20'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2

      ****************************************************************
      * 0310-CHECK-FOR-Q21 - IF Q21 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0310-CHECK-FOR-Q21.

           FOR EACH Q21-PS01-DVW
           WHERE (Q21-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q21-KEY-Q21
180108         MOVE  Q21-KEY-APHIS-CORE
                                       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0315-LOAD-Q21-DATA
           WHEN NONE
               INITIALIZE Q21-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q21'              TO CALL-ZAX33-TABLE
               MOVE '0310 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q21-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q21-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0315-LOAD-Q21-DATA.                                          *
      ****************************************************************
       0315-LOAD-Q21-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q21-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q21-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q21-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'APH'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'APH'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q21-DISCLAIMED-CD > SPACES
              MOVE 'APH DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'APH       '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q21-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q21-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q21-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q21-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q21-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q21-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q21-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q21-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q21-PGA-LINE-STATUS-CD = '  '  AND
170901        Q21-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

180108     MOVE Q21-KEY-APHIS-CORE     TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q21'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2

      ****************************************************************
      * 0320-CHECK-FOR-Q29 - IF Q29 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0320-CHECK-FOR-Q29.

           FOR EACH Q29-PS01-DVW
           WHERE (Q29-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q29-KEY-Q29
               MOVE  Q29-KEY-Q29       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0325-LOAD-Q29-DATA
           WHEN NONE
               INITIALIZE Q29-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q29'              TO CALL-ZAX33-TABLE
               MOVE '0320 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q29-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q29-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0325-LOAD-Q29-DATA.                                          *
      ****************************************************************
       0325-LOAD-Q29-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q29-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q29-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q29-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'NMF'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE '370'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q29-DISCLAIMED-CD > SPACES
              MOVE '370 DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'NMF - 370 '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q29-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q29-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q29-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q29-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q29-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q29-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q29-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q29-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q29-PGA-LINE-STATUS-CD = '  '  AND
170901        Q29-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q29-KEY-Q29            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q29'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2

      ****************************************************************
      * 0330-CHECK-FOR-Q30 - IF Q30 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0330-CHECK-FOR-Q30.

           FOR EACH Q30-PS01-DVW
           WHERE (Q30-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q30-KEY-Q30
               MOVE  Q30-KEY-Q30       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0335-LOAD-Q30-DATA
           WHEN NONE
               INITIALIZE Q30-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q30'              TO CALL-ZAX33-TABLE
               MOVE '0330 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q30-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q30-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0335-LOAD-Q30-DATA.                                          *
      ****************************************************************
       0335-LOAD-Q30-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q30-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q30-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q30-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'NMF'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'HMS'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q30-DISCLAIMED-CD > SPACES
              MOVE 'HMS DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'NMF - HMS '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q30-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q30-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q30-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q30-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q30-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q30-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q30-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q30-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q30-PGA-LINE-STATUS-CD = '  '  AND
170901        Q30-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q30-KEY-Q30            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q30'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2

      ****************************************************************
      * 0340-CHECK-FOR-Q31 - IF Q31 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0340-CHECK-FOR-Q31.

           FOR EACH Q31-PS01-DVW
           WHERE (Q31-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q31-KEY-Q31
               MOVE  Q31-KEY-Q31       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0345-LOAD-Q31-DATA
           WHEN NONE
               INITIALIZE Q31-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q31'              TO CALL-ZAX33-TABLE
               MOVE '0340 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q31-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q31-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0345-LOAD-Q31-DATA.                                          *
      ****************************************************************
       0345-LOAD-Q31-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q31-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q31-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q31-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'NMF'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'AMR'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q31-DISCLAIMED-CD > SPACES
              MOVE 'AMR DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'NMF - AMR '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q31-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q31-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q31-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q31-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q31-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q31-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q31-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q31-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q31-PGA-LINE-STATUS-CD = '  '  AND
170901        Q31-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q31-KEY-Q31            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q31'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2

      ****************************************************************
      * 0350-CHECK-FOR-Q32 - IF Q32 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0350-CHECK-FOR-Q32.

           FOR EACH Q32-PS01-DVW
           WHERE (Q32-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q32-KEY-Q32
               MOVE  Q32-KEY-Q32       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0355-LOAD-Q32-DATA
           WHEN NONE
               INITIALIZE Q32-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q32'              TO CALL-ZAX33-TABLE
               MOVE '0350 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q32-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q32-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0355-LOAD-Q32-DATA.                                          *
      ****************************************************************
       0355-LOAD-Q32-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q32-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q32-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q32-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'AMS'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'AMS'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q32-DISCLAIMED-CD > SPACES
              MOVE 'AMS DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'AMS       '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q32-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q32-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q32-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q32-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q32-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q32-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q32-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q32-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q32-PGA-LINE-STATUS-CD = '  '  AND
170901        Q32-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q32-KEY-Q32            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q32'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2

      ****************************************************************
      * 0360-CHECK-FOR-Q33 - IF Q33 RECORDS EXIST, CONTINUE LOADING  *
      *                      THE PSMP QUEUE.                         *
      ****************************************************************

       0360-CHECK-FOR-Q33.

           FOR EACH Q33-PS01-DVW
           WHERE (Q33-KEY-SHP = WS-KEY-SHP)
            ORDER BY Q33-KEY-Q33
               MOVE  Q33-KEY-Q33       TO WS-PROCESS-KEY

               DO 0405-GET-CIT
               DO 0410-GET-CIL
               DO 0420-GET-CIC
               DO 0365-LOAD-Q33-DATA
           WHEN NONE
               INITIALIZE Q33-PS01-DVW-WORKAREA
           WHEN ERROR
               MOVE 'Q33'              TO CALL-ZAX33-TABLE
               MOVE '0360 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q33-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q33-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0365-LOAD-Q33-DATA.                                          *
      ****************************************************************
       0365-LOAD-Q33-DATA.

           IF WS-SUB EQUAL WS-MAX-ON-PAGE
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE

               INITIALIZE PSMP-PS01-MAP-DATA

               MOVE 0                  TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
                                          WS-LINE-COUNT
           ENDIF

           ADD  1                      TO WS-SUB
                                          PS00-PS01-NBR-DISPLAYED-9
           ADD  1                      TO PS00-PS01-LINE-COUNT
                                          WS-LINE-COUNT
           MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
           MOVE Q33-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
           MOVE Q33-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
           MOVE Q33-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
                                                            (WS-SUB)
           IF CIC-ITEMS-MARKED > 000
               MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ELSE
               MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
                                                            (WS-SUB)
           ENDIF
           MOVE 'ATF'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
           MOVE 'ATF'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
           MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
                                                            (WS-SUB)
           MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
                                                            (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)

           IF Q33-DISCLAIMED-CD > SPACES
              MOVE 'ATF DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
           ELSE
              MOVE 'ATF       '        TO PSMP-PS01-FORM    (WS-SUB)
           ENDIF

170901     IF Q33-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q33-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q33-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q33-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q33-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q33-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q33-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q33-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q33-PGA-LINE-STATUS-CD = '  '  AND
170901        Q33-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

           MOVE Q33-KEY-Q33            TO PSMP-PS01-PROCESS-KEY
                                                            (WS-SUB)
           MOVE 'Q33'                  TO PSMP-PS01-SOURCE-TABLE
                                                            (WS-SUB)
           DO 0220-READ-PC2


17187 ****************************************************************
17187 * 0370-CHECK-FOR-Q39 - IF Q39 RECORDS EXIST, CONTINUE LOADING  *
17187 *                      THE PSMP QUEUE.                         *
17187 ****************************************************************
17187  0370-CHECK-FOR-Q39.
17187
17187      FOR EACH Q39-PS01-DVW
17187      WHERE (Q39-KEY-SHP = WS-KEY-SHP)
17187       ORDER BY Q39-KEY-Q39
17187          MOVE  Q39-KEY-OMC       TO WS-PROCESS-KEY
17187
17187          DO 0405-GET-CIT
17187          DO 0410-GET-CIL
17187          DO 0420-GET-CIC
17187          DO 0375-LOAD-Q39-DATA
17187      WHEN NONE
17187          INITIALIZE Q39-PS01-DVW-WORKAREA
17187      WHEN ERROR
17187          MOVE 'Q39'              TO CALL-ZAX33-TABLE
17187          MOVE '0370 FOR'         TO CALL-ZAX33-FUNCTION
17187          MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
17187          MOVE Q39-PS01-DVW-RA-STATUS-CODE
17187                                  TO CALL-ZAX33-P-RET-CODE
17187          MOVE Q39-PS01-DVW-RA-UPDATE
17187                                  TO CALL-ZAX33-S-RET-CODE
17187          DO 9900-FREE-SET
17187      ENDFOR


17187 ****************************************************************
17187 * 0375-LOAD-Q39-DATA.                                          *
17187 ****************************************************************
17187  0375-LOAD-Q39-DATA.
17187
17187      IF WS-SUB EQUAL WS-MAX-ON-PAGE
17187          ADD 1                   TO PSMP-QUEUE-ITEM
17187                                     PS00-PS01-LAST-PAGE
17187
17187          DO 7125-WRITE-PSMP-QUEUE
17187
17187          INITIALIZE PSMP-PS01-MAP-DATA
17187
17187          MOVE 0                  TO WS-SUB
17187                                     PS00-PS01-NBR-DISPLAYED-9
17187                                     WS-LINE-COUNT
17187      ENDIF
17187
17187      ADD  1                      TO WS-SUB
17187                                     PS00-PS01-NBR-DISPLAYED-9
17187      ADD  1                      TO PS00-PS01-LINE-COUNT
17187                                     WS-LINE-COUNT
17187      MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
17187      MOVE Q39-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
17187      MOVE Q39-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
17187      MOVE Q39-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
17187                                                       (WS-SUB)
17187      IF CIC-ITEMS-MARKED > 000
17187          MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
17187                                                       (WS-SUB)
17187      ELSE
17187          MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
17187                                                       (WS-SUB)
17187      ENDIF
17187      MOVE 'OMC'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
17187      MOVE 'OMC'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
17187      MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
17187                                                       (WS-SUB)
17187      MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
17187                                                       (WS-SUB)
17187      MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
17187                                                       (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)
17187
17187      IF Q39-DISCLAIMED-CD > SPACES
17187         MOVE 'OMC DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
17187      ELSE
17187         MOVE 'OMC       '        TO PSMP-PS01-FORM    (WS-SUB)
17187      ENDIF
17187
170901     IF Q39-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q39-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q39-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q39-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q39-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q39-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q39-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q39-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q39-PGA-LINE-STATUS-CD = '  '  AND
170901        Q39-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

17187      MOVE Q39-KEY-OMC            TO PSMP-PS01-PROCESS-KEY
17187                                                       (WS-SUB)
17187      MOVE 'Q39'                  TO PSMP-PS01-SOURCE-TABLE
17187                                                       (WS-SUB)
17187      DO 0220-READ-PC2


17187 ****************************************************************
17187 * 0380-CHECK-FOR-Q37 - IF Q37 RECORDS EXIST, CONTINUE LOADING  *
17187 *                      THE PSMP QUEUE.                         *
17187 ****************************************************************
17187  0380-CHECK-FOR-Q37.
17187
17187      FOR EACH Q37-PS01-DVW
17187      WHERE (Q37-KEY-SHP = WS-KEY-SHP)
17187       ORDER BY Q37-KEY-Q37
17187          MOVE  Q37-KEY-DEA       TO WS-PROCESS-KEY
17187
17187          DO 0405-GET-CIT
17187          DO 0410-GET-CIL
17187          DO 0420-GET-CIC
17187          DO 0385-LOAD-Q37-DATA
17187      WHEN NONE
17187          INITIALIZE Q37-PS01-DVW-WORKAREA
17187      WHEN ERROR
17187          MOVE 'Q37'              TO CALL-ZAX33-TABLE
17187          MOVE '0380 FOR'         TO CALL-ZAX33-FUNCTION
17187          MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
17187          MOVE Q37-PS01-DVW-RA-STATUS-CODE
17187                                  TO CALL-ZAX33-P-RET-CODE
17187          MOVE Q37-PS01-DVW-RA-UPDATE
17187                                  TO CALL-ZAX33-S-RET-CODE
17187          DO 9900-FREE-SET
17187      ENDFOR


17187 ****************************************************************
17187 * 0385-LOAD-Q37-DATA.                                          *
17187 ****************************************************************
17187  0385-LOAD-Q37-DATA.
17187
17187      IF WS-SUB EQUAL WS-MAX-ON-PAGE
17187          ADD 1                   TO PSMP-QUEUE-ITEM
17187                                     PS00-PS01-LAST-PAGE
17187
17187          DO 7125-WRITE-PSMP-QUEUE
17187
17187          INITIALIZE PSMP-PS01-MAP-DATA
17187
17187          MOVE 0                  TO WS-SUB
17187                                     PS00-PS01-NBR-DISPLAYED-9
17187                                     WS-LINE-COUNT
17187      ENDIF
17187
17187      ADD  1                      TO WS-SUB
17187                                     PS00-PS01-NBR-DISPLAYED-9
17187      ADD  1                      TO PS00-PS01-LINE-COUNT
17187                                     WS-LINE-COUNT
17187      MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
17187      MOVE Q37-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
17187      MOVE Q37-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
17187      MOVE Q37-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
17187                                                       (WS-SUB)
17187      IF CIC-ITEMS-MARKED > 000
17187          MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
17187                                                       (WS-SUB)
17187      ELSE
17187          MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
17187                                                       (WS-SUB)
17187      ENDIF
17187      MOVE 'DEA'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
17187      MOVE 'DEA'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
17187      MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
17187                                                       (WS-SUB)
17187      MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
17187                                                       (WS-SUB)
17187      MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
17187                                                       (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)
17187
17187      IF Q37-DISCLAIMED-CD > SPACES
17187         MOVE 'DEA DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
17187      ELSE
17187         MOVE 'DEA       '        TO PSMP-PS01-FORM    (WS-SUB)
17187      ENDIF
17187
170901     IF Q37-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q37-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q37-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q37-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q37-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q37-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q37-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q37-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q37-PGA-LINE-STATUS-CD = '  '  AND
170901        Q37-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

17187      MOVE Q37-KEY-DEA            TO PSMP-PS01-PROCESS-KEY
17187                                                       (WS-SUB)
17187      MOVE 'Q37'                  TO PSMP-PS01-SOURCE-TABLE
17187                                                       (WS-SUB)
17187      DO 0220-READ-PC2


170828****************************************************************
170828* 0390-CHECK-FOR-Q45 - IF Q45 RECORDS EXIST, CONTINUE LOADING  *
170828*                      THE PSMP QUEUE.                         *
170828****************************************************************
170828 0390-CHECK-FOR-Q45.

170828     FOR EACH Q45-PS01-DVW
170828     WHERE (Q45-KEY-SHP = WS-KEY-SHP)
170828      ORDER BY Q45-KEY-Q45
170828         MOVE  Q45-KEY-SIM       TO WS-PROCESS-KEY
170828
170828         DO 0405-GET-CIT
170828         DO 0410-GET-CIL
170828         DO 0420-GET-CIC
170828         DO 0395-LOAD-Q45-DATA
170828     WHEN NONE
170828         INITIALIZE Q45-PS01-DVW-WORKAREA
170828     WHEN ERROR
170828         MOVE 'Q45'              TO CALL-ZAX33-TABLE
170828         MOVE '0390 FOR'         TO CALL-ZAX33-FUNCTION
170828         MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
170828         MOVE Q45-PS01-DVW-RA-STATUS-CODE
170828                                 TO CALL-ZAX33-P-RET-CODE
170828         MOVE Q45-PS01-DVW-RA-UPDATE
170828                                 TO CALL-ZAX33-S-RET-CODE
170828         DO 9900-FREE-SET
170828     ENDFOR


170828****************************************************************
170828* 0395-LOAD-Q45-DATA.                                          *
170828****************************************************************
170828 0395-LOAD-Q45-DATA.

170828     IF WS-SUB EQUAL WS-MAX-ON-PAGE
170828         ADD 1                   TO PSMP-QUEUE-ITEM
170828                                    PS00-PS01-LAST-PAGE
170828
170828         DO 7125-WRITE-PSMP-QUEUE
170828
170828         INITIALIZE PSMP-PS01-MAP-DATA
170828
170828         MOVE 0                  TO WS-SUB
170828                                    PS00-PS01-NBR-DISPLAYED-9
170828                                    WS-LINE-COUNT
170828     ENDIF
170828
170828     ADD  1                      TO WS-SUB
170828                                    PS00-PS01-NBR-DISPLAYED-9
170828     ADD  1                      TO PS00-PS01-LINE-COUNT
170828                                    WS-LINE-COUNT
170828     MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
170828     MOVE Q45-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
170828     MOVE Q45-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
170828     MOVE Q45-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
170828                                                      (WS-SUB)
170828     IF CIC-ITEMS-MARKED > 000
170828         MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
170828                                                      (WS-SUB)
170828     ELSE
170828         MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
170828                                                      (WS-SUB)
170828     ENDIF
170828     MOVE 'NMF'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
170828     MOVE 'SIM'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
170828     MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
170828                                                      (WS-SUB)
170828     MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
170828                                                      (WS-SUB)
170828     MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
170828                                                      (WS-SUB)
170901*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
170901*                                                     (WS-SUB)
170828
170828     IF Q45-DISCLAIMED-CD > SPACES
170828        MOVE 'SIM DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
170828     ELSE
170828        MOVE 'NMF - SIM '        TO PSMP-PS01-FORM    (WS-SUB)
170828     ENDIF
170828
170901     IF Q45-PGA-LINE-STATUS-CD = '01'
170901         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q45-PGA-LINE-STATUS-CD = '02'
170901         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q45-PGA-LINE-STATUS-CD = '04'
170901         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q45-PGA-LINE-STATUS-CD = '06'
170901         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q45-PGA-LINE-STATUS-CD = '07'
170901         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q45-PGA-LINE-STATUS-CD = '08'
170901         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q45-PGA-LINE-STATUS-CD = '10'
170901         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q45-PGA-LINE-STATUS-CD = '11'
170901         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170901     IF Q45-PGA-LINE-STATUS-CD = '  '  AND
170901        Q45-DISCLAIMED-CD      = ' '
170901         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
170901     ENDIF

170828     MOVE Q45-KEY-SIM            TO PSMP-PS01-PROCESS-KEY
170828                                                      (WS-SUB)
170828     MOVE 'Q45'                  TO PSMP-PS01-SOURCE-TABLE
170828                                                      (WS-SUB)
170828     DO 0220-READ-PC2


180115****************************************************************
180115* 0396-CHECK-FOR-Q35 - IF Q35 RECORDS EXIST, CONTINUE LOADING  *
180115*                      THE PSMP QUEUE.                         *
180115****************************************************************
180115 0396-CHECK-FOR-Q35.
180115
180115     FOR EACH Q35-PS01-DVW
180115     WHERE (Q35-KEY-SHP = WS-KEY-SHP)
180115      ORDER BY Q35-KEY-Q35
180115         MOVE  Q35-KEY-FWS       TO WS-PROCESS-KEY
180115
180115         DO 0405-GET-CIT
180115         DO 0410-GET-CIL
180115         DO 0420-GET-CIC
180115         DO 0397-LOAD-Q35-DATA
180115     WHEN NONE
180115         INITIALIZE Q35-PS01-DVW-WORKAREA
180115     WHEN ERROR
180115         MOVE 'Q35'              TO CALL-ZAX33-TABLE
180115         MOVE '0390 FOR'         TO CALL-ZAX33-FUNCTION
180115         MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
180115         MOVE Q35-PS01-DVW-RA-STATUS-CODE
180115                                 TO CALL-ZAX33-P-RET-CODE
180115         MOVE Q35-PS01-DVW-RA-UPDATE
180115                                 TO CALL-ZAX33-S-RET-CODE
180115         DO 9900-FREE-SET
180115     ENDFOR


180115****************************************************************
180115* 0397-LOAD-Q35-DATA.                                          *
180115****************************************************************
180115 0397-LOAD-Q35-DATA.

180115     IF WS-SUB EQUAL WS-MAX-ON-PAGE
180115         ADD 1                   TO PSMP-QUEUE-ITEM
180115                                    PS00-PS01-LAST-PAGE

180115         DO 7125-WRITE-PSMP-QUEUE

180115         INITIALIZE PSMP-PS01-MAP-DATA

180115         MOVE 0                  TO WS-SUB
180115                                    PS00-PS01-NBR-DISPLAYED-9
180115                                    WS-LINE-COUNT
180115     ENDIF

180115     ADD  1                      TO WS-SUB
180115                                    PS00-PS01-NBR-DISPLAYED-9
180115     ADD  1                      TO PS00-PS01-LINE-COUNT
180115                                    WS-LINE-COUNT
180115     MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
180115     MOVE Q35-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
180115     MOVE Q35-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
180115     MOVE Q35-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
180115                                                      (WS-SUB)
180115     IF CIC-ITEMS-MARKED > 000
180115         MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
180115                                                      (WS-SUB)
180115     ELSE
180115         MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
180115                                                      (WS-SUB)
180115     ENDIF
180115     MOVE 'FWS'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
180115     MOVE 'FWS'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
180115     MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
180115                                                      (WS-SUB)
180115     MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
180115                                                      (WS-SUB)
180115     MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
180115                                                      (WS-SUB)

180115     IF Q35-DISCLAIMED-CD > SPACES
180115        MOVE 'FWS DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
180115     ELSE
180115        MOVE 'FWS       '        TO PSMP-PS01-FORM    (WS-SUB)
180115     ENDIF

180115     IF Q35-PGA-LINE-STATUS-CD = '01'
180115         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
180115     ENDIF

180115     IF Q35-PGA-LINE-STATUS-CD = '02'
180115         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
180115     ENDIF

180115     IF Q35-PGA-LINE-STATUS-CD = '04'
180115         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
180115     ENDIF

180115     IF Q35-PGA-LINE-STATUS-CD = '06'
180115         MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
180115     ENDIF

180115     IF Q35-PGA-LINE-STATUS-CD = '07'
180115         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
180115     ENDIF

180115     IF Q35-PGA-LINE-STATUS-CD = '08'
180115         MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
180115     ENDIF

180115     IF Q35-PGA-LINE-STATUS-CD = '10'
180115         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
180115     ENDIF

180115     IF Q35-PGA-LINE-STATUS-CD = '11'
180115         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
180115     ENDIF

180115     IF Q35-PGA-LINE-STATUS-CD = '  '  AND
180115        Q35-DISCLAIMED-CD      = ' '
180115         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
180115     ENDIF

180115     MOVE Q35-KEY-FWS            TO PSMP-PS01-PROCESS-KEY
180115                                                      (WS-SUB)
180115     MOVE 'Q35'                  TO PSMP-PS01-SOURCE-TABLE
180115                                                      (WS-SUB)
180115     DO 0220-READ-PC2



21225 ****************************************************************
21225 * 0398-CHECK-FOR-Q46 - IF Q46 RECORDS EXIST, CONTINUE LOADING  *
21225 *                      THE PSMP QUEUE.                         *
21225 ****************************************************************
21225  0398-CHECK-FOR-Q46.
21225
21225      FOR EACH Q46-PS01-DVW
21225      WHERE (Q46-KEY-SHP = WS-KEY-SHP)
21225       ORDER BY Q46-KEY-Q46
21225          MOVE  Q46-KEY-NOP       TO WS-PROCESS-KEY
21225
21225          DO 0405-GET-CIT
21225          DO 0410-GET-CIL
21225          DO 0420-GET-CIC
21225          DO 0399-LOAD-Q46-DATA
21225      WHEN NONE
21225          INITIALIZE Q46-PS01-DVW-WORKAREA
21225      WHEN ERROR
21225          MOVE 'Q46'              TO CALL-ZAX33-TABLE
21225          MOVE '0398 FOR'         TO CALL-ZAX33-FUNCTION
21225          MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
21225          MOVE Q46-PS01-DVW-RA-STATUS-CODE
21225                                  TO CALL-ZAX33-P-RET-CODE
21225          MOVE Q46-PS01-DVW-RA-UPDATE
21225                                  TO CALL-ZAX33-S-RET-CODE
21225          DO 9900-FREE-SET
21225      ENDFOR


21225 ****************************************************************
21225 * 0399-LOAD-Q46-DATA.                                          *
21225 ****************************************************************
21225  0399-LOAD-Q46-DATA.
21225
21225      IF WS-SUB EQUAL WS-MAX-ON-PAGE
21225          ADD 1                   TO PSMP-QUEUE-ITEM
21225                                     PS00-PS01-LAST-PAGE
21225
21225          DO 7125-WRITE-PSMP-QUEUE
21225
21225          INITIALIZE PSMP-PS01-MAP-DATA
21225
21225          MOVE 0                  TO WS-SUB
21225                                     PS00-PS01-NBR-DISPLAYED-9
21225                                     WS-LINE-COUNT
21225      ENDIF
21225
21225      ADD  1                      TO WS-SUB
21225                                     PS00-PS01-NBR-DISPLAYED-9
21225      ADD  1                      TO PS00-PS01-LINE-COUNT
21225                                     WS-LINE-COUNT
21225      MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
21225      MOVE Q46-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
21225      MOVE Q46-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
21225      MOVE Q46-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
21225                                                       (WS-SUB)
21225      IF CIC-ITEMS-MARKED > 000
21225          MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
21225                                                       (WS-SUB)
21225      ELSE
21225          MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
21225                                                       (WS-SUB)
21225      ENDIF
21225      MOVE 'AMS'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
21225      MOVE 'NOP'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
21225      MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
21225                                                       (WS-SUB)
21225      MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
21225                                                       (WS-SUB)
21225      MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
21225                                                       (WS-SUB)
21225 *    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
21225 *                                                     (WS-SUB)
21225
21225      IF Q46-DISCLAIMED-CD > SPACES
21225         MOVE 'NOP DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
21225      ELSE
21225         MOVE 'AMS - NOP '        TO PSMP-PS01-FORM    (WS-SUB)
21225      ENDIF
21225
21225      IF Q46-PGA-LINE-STATUS-CD = '01'
21225          MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
21225      ENDIF
21225
21225      IF Q46-PGA-LINE-STATUS-CD = '02'
21225          MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
21225      ENDIF
21225
21225      IF Q46-PGA-LINE-STATUS-CD = '04'
21225          MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
21225      ENDIF
21225
21225      IF Q46-PGA-LINE-STATUS-CD = '06'
21225          MOVE 'DONT DEVAN'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
21225      ENDIF
21225
21225      IF Q46-PGA-LINE-STATUS-CD = '07'
21225          MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
21225      ENDIF
21225
21225      IF Q46-PGA-LINE-STATUS-CD = '08'
21225          MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
21225      ENDIF
21225
21225      IF Q46-PGA-LINE-STATUS-CD = '10'
21225          MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
21225      ENDIF
21225
21225      IF Q46-PGA-LINE-STATUS-CD = '11'
21225          MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
21225      ENDIF
21225
21225      IF Q46-PGA-LINE-STATUS-CD = '  '  AND
21225         Q46-DISCLAIMED-CD      = ' '
21225          MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
21225      ENDIF
21225
21225      MOVE Q46-KEY-NOP            TO PSMP-PS01-PROCESS-KEY
21225                                                       (WS-SUB)
21225      MOVE 'Q46'                  TO PSMP-PS01-SOURCE-TABLE
21225                                                       (WS-SUB)
21225      DO 0220-READ-PC2


23117 ****************************************************************
23117 * 0400-CHECK-FOR-Q47 - IF Q47 RECORDS EXIST, CONTINUE LOADING  *
23117 *                      THE PSMP QUEUE.                         *
23117 ****************************************************************
23117  0400-CHECK-FOR-Q47.
23117
23117      FOR EACH Q47-PS01-DVW
23117      WHERE (Q47-KEY-SHP = WS-KEY-SHP)
23117       ORDER BY Q47-KEY-Q47
23117          MOVE  Q47-KEY-COA       TO WS-PROCESS-KEY
23117
23117          DO 0405-GET-CIT
23117          DO 0410-GET-CIL
23117          DO 0420-GET-CIC
23117          DO 0401-LOAD-Q47-DATA
23117      WHEN NONE
23117          INITIALIZE Q47-PS01-DVW-WORKAREA
23117      WHEN ERROR
23117          MOVE 'Q47'              TO CALL-ZAX33-TABLE
23117          MOVE '0400 FOR'         TO CALL-ZAX33-FUNCTION
23117          MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
23117          MOVE Q47-PS01-DVW-RA-STATUS-CODE
23117                                  TO CALL-ZAX33-P-RET-CODE
23117          MOVE Q47-PS01-DVW-RA-UPDATE
23117                                  TO CALL-ZAX33-S-RET-CODE
23117          DO 9900-FREE-SET
23117      ENDFOR


23117 ****************************************************************
23117 * 0401-LOAD-Q47-DATA.                                          *
23117 ****************************************************************
23117  0401-LOAD-Q47-DATA.
23117
23117      IF WS-SUB EQUAL WS-MAX-ON-PAGE
23117          ADD 1                   TO PSMP-QUEUE-ITEM
23117                                     PS00-PS01-LAST-PAGE
23117
23117          DO 7125-WRITE-PSMP-QUEUE
23117
23117          INITIALIZE PSMP-PS01-MAP-DATA
23117
23117          MOVE 0                  TO WS-SUB
23117                                     PS00-PS01-NBR-DISPLAYED-9
23117                                     WS-LINE-COUNT
23117      ENDIF
23117
23117      ADD  1                      TO WS-SUB
23117                                     PS00-PS01-NBR-DISPLAYED-9
23117      ADD  1                      TO PS00-PS01-LINE-COUNT
23117                                     WS-LINE-COUNT
23117      MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
23117      MOVE Q47-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
23117      MOVE Q47-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
23117      MOVE Q47-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
23117                                                       (WS-SUB)
23117      IF CIC-ITEMS-MARKED > 000
23117          MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
23117                                                       (WS-SUB)
23117      ELSE
23117          MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
23117                                                       (WS-SUB)
23117      ENDIF
23117      MOVE 'NMF'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
23117      MOVE 'COA'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
23117      MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
23117                                                       (WS-SUB)
23117      MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
23117                                                       (WS-SUB)
23117      MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
23117                                                       (WS-SUB)
23117 *    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
23117 *                                                     (WS-SUB)
23117
23117      IF Q47-DISCLAIMED-CD > SPACES
23117         MOVE 'COA DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
23117      ELSE
23117         MOVE 'NMFS - COA'        TO PSMP-PS01-FORM    (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '01'
23117          MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '02'
23117          MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '04'
23117          MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '07'
23117          MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '08'
23117 *        MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117          MOVE 'PGA ENFORC'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '10'
23117          MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '11'
23117          MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '12'
23117          MOVE 'DOC SATISF'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '13'
23117          MOVE 'EXM RESOLV'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '15'
23117          MOVE 'DOC AVAIL '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      IF Q47-PGA-LINE-STATUS-CD = '  '  AND
23117         Q47-DISCLAIMED-CD      = ' '
23117          MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
23117      ENDIF
23117
23117      MOVE Q47-KEY-COA            TO PSMP-PS01-PROCESS-KEY
23117                                                       (WS-SUB)
23117      MOVE 'Q47'                  TO PSMP-PS01-SOURCE-TABLE
23117                                                       (WS-SUB)
23117      DO 0220-READ-PC2


231205****************************************************************
231205* 0402-CHECK-FOR-Q48 - IF Q48 RECORDS EXIST, CONTINUE LOADING  *
231205*                      THE PSMP QUEUE.                         *
231205****************************************************************
231205 0402-CHECK-FOR-Q48.

231205     FOR EACH Q48-PS01-DVW
231205     WHERE (Q48-KEY-SHP = WS-KEY-SHP)
231205      ORDER BY Q48-KEY-Q48
231205         MOVE  Q48-KEY-HFC       TO WS-PROCESS-KEY

231205         DO 0405-GET-CIT
231205         DO 0410-GET-CIL
231205         DO 0420-GET-CIC
231205         DO 0403-LOAD-Q48-DATA
231205     WHEN NONE
231205         INITIALIZE Q48-PS01-DVW-WORKAREA
231205     WHEN ERROR
231205         MOVE 'Q48'              TO CALL-ZAX33-TABLE
231205         MOVE '0402 FOR'         TO CALL-ZAX33-FUNCTION
231205         MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
231205         MOVE Q48-PS01-DVW-RA-STATUS-CODE
231205                                 TO CALL-ZAX33-P-RET-CODE
231205         MOVE Q48-PS01-DVW-RA-UPDATE
231205                                 TO CALL-ZAX33-S-RET-CODE
231205         DO 9900-FREE-SET
231205     ENDFOR


231205****************************************************************
231205* 0403-LOAD-Q48-DATA.                                          *
231205****************************************************************
231205 0403-LOAD-Q48-DATA.

231205     IF WS-SUB EQUAL WS-MAX-ON-PAGE
231205         ADD 1                   TO PSMP-QUEUE-ITEM
231205                                    PS00-PS01-LAST-PAGE

231205         DO 7125-WRITE-PSMP-QUEUE

231205         INITIALIZE PSMP-PS01-MAP-DATA

231205         MOVE 0                  TO WS-SUB
231205                                    PS00-PS01-NBR-DISPLAYED-9
231205                                    WS-LINE-COUNT
231205     ENDIF

231205     ADD  1                      TO WS-SUB
231205                                    PS00-PS01-NBR-DISPLAYED-9
231205     ADD  1                      TO PS00-PS01-LINE-COUNT
231205                                    WS-LINE-COUNT
231205     MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
231205     MOVE Q48-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
231205     MOVE Q48-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
231205     MOVE Q48-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
231205                                                      (WS-SUB)
231205     IF CIC-ITEMS-MARKED > 000
231205         MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
231205                                                      (WS-SUB)
231205     ELSE
231205         MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
231205                                                      (WS-SUB)
231205     ENDIF
231205     MOVE 'EPA'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
231205     MOVE 'HFC'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
231205     MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
231205                                                      (WS-SUB)
231205     MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
231205                                                      (WS-SUB)
231205     MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
231205                                                      (WS-SUB)
231205*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
231205*                                                     (WS-SUB)

231205     IF Q48-DISCLAIMED-CD > SPACES
231205        MOVE 'HFC DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
231205     ELSE
231205        MOVE 'EPA - HFC '        TO PSMP-PS01-FORM    (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '01'
231205         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '02'
231205         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '04'
231205         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '07'
231205         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '08'
231205*        MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205         MOVE 'PGA ENFORC'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '10'
231205         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '11'
231205         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '12'
231205         MOVE 'DOC SATISF'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '13'
231205         MOVE 'EXM RESOLV'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '15'
231205         MOVE 'DOC AVAIL '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     IF Q48-PGA-LINE-STATUS-CD = '  '  AND
231205        Q48-DISCLAIMED-CD      = ' '
231205         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
231205     ENDIF

231205     MOVE Q48-KEY-HFC            TO PSMP-PS01-PROCESS-KEY
231205                                                      (WS-SUB)
231205     MOVE 'Q48'                  TO PSMP-PS01-SOURCE-TABLE
231205                                                      (WS-SUB)
231205     DO 0220-READ-PC2


241112****************************************************************
241112* 0404-CHECK-FOR-Q50 - IF Q50 RECORDS EXIST, CONTINUE LOADING  *
241112*                      THE PSMP QUEUE.                         *
241112****************************************************************
241112 0404-CHECK-FOR-Q50.

241112     FOR EACH Q50-PS01-DVW
241112     WHERE (Q50-KEY-SHP = WS-KEY-SHP)
241112      ORDER BY Q50-KEY-Q50
241112         MOVE  Q50-KEY-CPS       TO WS-PROCESS-KEY

241112         DO 0405-GET-CIT
241112         DO 0410-GET-CIL
241112         DO 0420-GET-CIC
241112         DO 0404B-LOAD-Q50-DATA
241112     WHEN NONE
241112         INITIALIZE Q50-PS01-DVW-WORKAREA
241112     WHEN ERROR
241112         MOVE 'Q50'              TO CALL-ZAX33-TABLE
241112         MOVE '0404 FOR'         TO CALL-ZAX33-FUNCTION
241112         MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
241112         MOVE Q50-PS01-DVW-RA-STATUS-CODE
241112                                 TO CALL-ZAX33-P-RET-CODE
241112         MOVE Q50-PS01-DVW-RA-UPDATE
241112                                 TO CALL-ZAX33-S-RET-CODE
241112         DO 9900-FREE-SET
241112     ENDFOR


241112****************************************************************
241112* 0404B-LOAD-Q50-DATA.                                         *
241112****************************************************************
241112 0404B-LOAD-Q50-DATA.

241112     IF WS-SUB EQUAL WS-MAX-ON-PAGE
241112         ADD 1                   TO PSMP-QUEUE-ITEM
241112                                    PS00-PS01-LAST-PAGE

241112         DO 7125-WRITE-PSMP-QUEUE

241112         INITIALIZE PSMP-PS01-MAP-DATA

241112         MOVE 0                  TO WS-SUB
241112                                    PS00-PS01-NBR-DISPLAYED-9
241112                                    WS-LINE-COUNT
241112     ENDIF

241112     ADD  1                      TO WS-SUB
241112                                    PS00-PS01-NBR-DISPLAYED-9
241112     ADD  1                      TO PS00-PS01-LINE-COUNT
241112                                    WS-LINE-COUNT
241112     MOVE WS-LINE-COUNT          TO PSMP-PS01-LINE    (WS-SUB)
241112     MOVE Q50-INV-ID             TO PSMP-PS01-INV-ID  (WS-SUB)
241112     MOVE Q50-LINE-ID            TO PSMP-PS01-LINE-ID (WS-SUB)
241112     MOVE Q50-TAR-LINE-ID        TO PSMP-PS01-TAR-LINE-ID
241112                                                      (WS-SUB)
241112     IF CIC-ITEMS-MARKED > 000
241112         MOVE CIC-ITEMS-MARKED   TO PSMP-PS01-ITEMS-MARKED
241112                                                      (WS-SUB)
241112     ELSE
241112         MOVE CIC-LINE-ID        TO PSMP-PS01-ITEMS-MARKED
241112                                                      (WS-SUB)
241112     ENDIF
241112     MOVE 'CPS'                  TO PSMP-PS01-PGA-CD  (WS-SUB)
241112     MOVE 'CPS'                  TO PSMP-PS01-PGM-CD  (WS-SUB)
241112     MOVE CIT-TARIFF-NO          TO PSMP-PS01-TARIFF-NO
241112                                                      (WS-SUB)
241112     MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE
241112                                                      (WS-SUB)
241112     MOVE CIT-LINE-VAL           TO PSMP-PS01-LINE-VALUE-DISP
241112                                                      (WS-SUB)
241112*    MOVE CIL-ISO-CURRENCY-CD    TO PSMP-PS01-ISO-CURRENCY-CD
241112*                                                     (WS-SUB)

241112     IF Q50-DISCLAIMED-CD > SPACES
241112        MOVE 'CPS DISCLM'        TO PSMP-PS01-FORM    (WS-SUB)
241112     ELSE
241112        MOVE 'CPS       '        TO PSMP-PS01-FORM    (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '01'
241112         MOVE 'UND REVIEW'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '02'
241112         MOVE 'HLD INTACT'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '04'
241112         MOVE 'REJECTED  '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '07'
241112         MOVE 'MAY PROCD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '08'
241112*        MOVE 'HLD FACLTY'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112         MOVE 'PGA ENFORC'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '10'
241112         MOVE 'DOCS REQD '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '11'
241112         MOVE 'INTSV EXAM'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '12'
241112         MOVE 'DOC SATISF'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '13'
241112         MOVE 'EXM RESOLV'       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '15'
241112         MOVE 'DOC AVAIL '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     IF Q50-PGA-LINE-STATUS-CD = '  '  AND
241112        Q50-DISCLAIMED-CD      = ' '
241112         MOVE 'NO RESP   '       TO PSMP-PS01-CBP-STATUS  (WS-SUB)
241112     ENDIF

241112     MOVE Q50-KEY-CPS            TO PSMP-PS01-PROCESS-KEY
241112                                                      (WS-SUB)
241112     MOVE 'Q50'                  TO PSMP-PS01-SOURCE-TABLE
241112                                                      (WS-SUB)
241112     DO 0220-READ-PC2


      ****************************************************************
      * 0405-GET-CIT.  GET CIT FOR TARIFF NUMBER.                    *
      ****************************************************************
       0405-GET-CIT.

           FOR FIRST 1 CIT-PS01-DVW
           WHERE (CIT-KEY-CIT = WS-KEY-CIT)

           WHEN NONE

           WHEN ERROR
               MOVE 'CIT'              TO CALL-ZAX33-TABLE
               MOVE '0405 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-CIT         TO CALL-ZAX33-KEY-VAL
               MOVE CIT-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE CIT-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 0410-GET-CIL.  GET CIL FOR LINE VALUE AND CURRENCY           *
      ****************************************************************

       0410-GET-CIL.

           FOR FIRST 1 CIL-PS01-DVW
           WHERE (CIL-KEY-CIL = WS-KEY-CIL)

           WHEN NONE

           WHEN ERROR
               MOVE 'CIL'              TO CALL-ZAX33-TABLE
               MOVE '0410 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-CIL         TO CALL-ZAX33-KEY-VAL
               MOVE CIL-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE CIL-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

      ****************************************************************
      * 0420-GET-CIC.  GET CIC FOR ITEMS MARKED                      *
      ****************************************************************

       0420-GET-CIC.

           FOR FIRST 1 CIC-PS01-DVW
           WHERE (CIC-KEY-CIL = CIL-KEY-CIL)


           WHEN NONE

           WHEN ERROR
               MOVE 'CIC'              TO CALL-ZAX33-TABLE
               MOVE '0420 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE CIL-KEY-CIL        TO CALL-ZAX33-KEY-VAL
               MOVE CIC-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE CIC-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


       0500-GET-RECORD-COUNTS.

           MOVE ZEROES                 TO PS00-PS01-TOT-HTS



           FOR EACH Q01-PS01-DVW
           WHERE (Q01-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q01'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q01-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q01-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q07-PS01-DVW
           WHERE (Q07-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q07'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q07-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q07-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q08-PS01-DVW
           WHERE (Q08-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q08'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q08-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q08-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q10-PS01-DVW
           WHERE (Q10-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q10'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q10-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q10-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q15-PS01-DVW
           WHERE (Q15-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q15'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q15-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q15-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q16-PS01-DVW
           WHERE (Q16-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q16'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q16-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q16-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q19-PS01-DVW
           WHERE (Q19-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q19'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q19-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q19-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q20-PS01-DVW
           WHERE (Q20-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q20'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q20-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q20-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q21-PS01-DVW
           WHERE (Q21-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q21'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q21-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q21-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q29-PS01-DVW
           WHERE (Q29-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q29'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q29-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q29-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q30-PS01-DVW
           WHERE (Q30-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q30'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q30-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q30-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q31-PS01-DVW
           WHERE (Q31-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q31'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q31-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q31-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q32-PS01-DVW
           WHERE (Q32-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q32'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q32-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q32-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           FOR EACH Q33-PS01-DVW
           WHERE (Q33-KEY-SHP = WS-KEY-SHP)
               ADD 1                   TO PS00-PS01-TOT-HTS
           WHEN NONE
           WHEN ERROR
               MOVE 'Q33'              TO CALL-ZAX33-TABLE
               MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
               MOVE Q33-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q33-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

17187      FOR EACH Q37-PS01-DVW
17187      WHERE (Q37-KEY-SHP = WS-KEY-SHP)
17187          ADD 1                   TO PS00-PS01-TOT-HTS
17187      WHEN NONE
17187      WHEN ERROR
17187          MOVE 'Q37'              TO CALL-ZAX33-TABLE
17187          MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
17187          MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
17187          MOVE Q37-PS01-DVW-RA-STATUS-CODE
17187                                  TO CALL-ZAX33-P-RET-CODE
17187          MOVE Q37-PS01-DVW-RA-UPDATE
17187                                  TO CALL-ZAX33-S-RET-CODE
17187          DO 9900-FREE-SET
17187      ENDFOR

17187      FOR EACH Q39-PS01-DVW
17187      WHERE (Q39-KEY-SHP = WS-KEY-SHP)
17187          ADD 1                   TO PS00-PS01-TOT-HTS
17187      WHEN NONE
17187      WHEN ERROR
17187          MOVE 'Q39'              TO CALL-ZAX33-TABLE
17187          MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
17187          MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
17187          MOVE Q39-PS01-DVW-RA-STATUS-CODE
17187                                  TO CALL-ZAX33-P-RET-CODE
17187          MOVE Q39-PS01-DVW-RA-UPDATE
17187                                  TO CALL-ZAX33-S-RET-CODE
17187          DO 9900-FREE-SET
17187      ENDFOR

170828     FOR EACH Q45-PS01-DVW
170828     WHERE (Q45-KEY-SHP = WS-KEY-SHP)
170828         ADD 1                   TO PS00-PS01-TOT-HTS
170828     WHEN NONE
170828     WHEN ERROR
170828         MOVE 'Q45'              TO CALL-ZAX33-TABLE
170828         MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
170828         MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
170828         MOVE Q45-PS01-DVW-RA-STATUS-CODE
170828                                 TO CALL-ZAX33-P-RET-CODE
170828         MOVE Q45-PS01-DVW-RA-UPDATE
170828                                 TO CALL-ZAX33-S-RET-CODE
170828         DO 9900-FREE-SET
170828     ENDFOR

21225      FOR EACH Q46-PS01-DVW
21225      WHERE (Q46-KEY-SHP = WS-KEY-SHP)
21225          ADD 1                   TO PS00-PS01-TOT-HTS
21225      WHEN NONE
21225      WHEN ERROR
21225          MOVE 'Q46'              TO CALL-ZAX33-TABLE
21225          MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
21225          MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
21225          MOVE Q46-PS01-DVW-RA-STATUS-CODE
21225                                  TO CALL-ZAX33-P-RET-CODE
21225          MOVE Q46-PS01-DVW-RA-UPDATE
21225                                  TO CALL-ZAX33-S-RET-CODE
21225          DO 9900-FREE-SET
21225      ENDFOR

23117      FOR EACH Q47-PS01-DVW
23117      WHERE (Q47-KEY-SHP = WS-KEY-SHP)
23117          ADD 1                   TO PS00-PS01-TOT-HTS
23117      WHEN NONE
23117      WHEN ERROR
23117          MOVE 'Q47'              TO CALL-ZAX33-TABLE
23117          MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
23117          MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
23117          MOVE Q47-PS01-DVW-RA-STATUS-CODE
23117                                  TO CALL-ZAX33-P-RET-CODE
23117          MOVE Q47-PS01-DVW-RA-UPDATE
23117                                  TO CALL-ZAX33-S-RET-CODE
23117          DO 9900-FREE-SET
23117      ENDFOR

180115     FOR EACH Q35-PS01-DVW
180115     WHERE (Q35-KEY-SHP = WS-KEY-SHP)
180115         ADD 1                   TO PS00-PS01-TOT-HTS
180115     WHEN NONE
180115     WHEN ERROR
180115         MOVE 'Q35'              TO CALL-ZAX33-TABLE
180115         MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
180115         MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
180115         MOVE Q35-PS01-DVW-RA-STATUS-CODE
180115                                 TO CALL-ZAX33-P-RET-CODE
180115         MOVE Q35-PS01-DVW-RA-UPDATE
180115                                 TO CALL-ZAX33-S-RET-CODE
180115         DO 9900-FREE-SET
180115     ENDFOR

231205     FOR EACH Q48-PS01-DVW
231205     WHERE (Q48-KEY-SHP = WS-KEY-SHP)
231205         ADD 1                   TO PS00-PS01-TOT-HTS
231205     WHEN NONE
231205     WHEN ERROR
231205         MOVE 'Q48'              TO CALL-ZAX33-TABLE
231205         MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
231205         MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
231205         MOVE Q48-PS01-DVW-RA-STATUS-CODE
231205                                 TO CALL-ZAX33-P-RET-CODE
231205         MOVE Q48-PS01-DVW-RA-UPDATE
231205                                 TO CALL-ZAX33-S-RET-CODE
231205         DO 9900-FREE-SET
231205     ENDFOR

241112     FOR EACH Q50-PS01-DVW
241112     WHERE (Q50-KEY-SHP = WS-KEY-SHP)
241112         ADD 1                   TO PS00-PS01-TOT-HTS
241112     WHEN NONE
241112     WHEN ERROR
241112         MOVE 'Q50'              TO CALL-ZAX33-TABLE
241112         MOVE '0500 FOR'         TO CALL-ZAX33-FUNCTION
241112         MOVE WS-KEY-SHP         TO CALL-ZAX33-KEY-VAL
241112         MOVE Q50-PS01-DVW-RA-STATUS-CODE
241112                                 TO CALL-ZAX33-P-RET-CODE
241112         MOVE Q50-PS01-DVW-RA-UPDATE
241112                                 TO CALL-ZAX33-S-RET-CODE
241112         DO 9900-FREE-SET
241112     ENDFOR

      ****************************************************************
      * ADD ADDITIONAL AGENCIES HERE TO ADD TO PS00-PS01-TOT-HTS     *
      ****************************************************************





      ****************************************************************
      * 1000-PROCESS-PSM011-MAP. CONTROLS THE EDITING AND INTERRUPT  *
      *  PROCESSING OF MAP PSM011.                                   *
      ****************************************************************

       1000-PROCESS-PSM011-MAP.

           IF EIBAID = DFHPF3
               DO 2200-PF3-PROCESSING
           ENDIF

           IF EIBAID = DFHPF4
17009 *        IF PS00-SECURITY-SW   = 'Y'
                  DO 2400-PF4-PROCESSING
17009 *        ELSE
17009 * ERROR - INVALID SECURITY...FUNCTION NOT POSSIBLE
17009 *           MOVE 01168          TO WS-MSG-KEY
17009 *           DO 8000-SEND-MAP
17009 *        ENDIF
           ENDIF

           IF EIBAID = DFHPF7
               IF PS00-PS01-CURR-PAGE > 1
                   DO 2600-PF7-PROCESSING
               ELSE
                   MOVE 00089          TO WS-MSG-KEY
               ENDIF

               DO 8000-SEND-MAP
           ENDIF

           IF EIBAID = DFHPF8
               IF PS00-PS01-CURR-PAGE < PS00-PS01-LAST-PAGE
                  DO 2700-PF8-PROCESSING
               ELSE

      * CANNOT PAGE FORWARD ANY FURTHER

                  MOVE 00821           TO WS-MSG-KEY
               ENDIF

               DO 8000-SEND-MAP
           ENDIF

           IF EIBAID = DFHPF9
               IF PS00-FROM-APP22-SW NOT = 'Y'
                  DO 2800-PF9-PROCESSING
              ENDIF
           ENDIF


           IF EIBAID = DFHENTER
               DO 2900-ENTER-PROCESSING
           ENDIF

           MOVE 00015                  TO WS-MSG-KEY


           DO 8000-SEND-MAP


      ****************************************************************
      * 1500-RETURN-PD-VD-OR-EZ-EDIT - DISPLAY CURRENT PAGE AFTER RE-*
      *                                TURN FROM PD01, VD01 OR THE   *
      *                                'EZ' SERIES IN EDIT MODE.     *
      ****************************************************************
       1500-RETURN-PD-VD-OR-EZ-EDIT.

           INITIALIZE WS-PROCESS-KEY
           MOVE PS00-KEY-SHP           TO WS-KEY-SHP
           MOVE PS00-PS01-CURR-PAGE    TO WS-SAVE-CURR-PAGE
           MOVE PS00-KEY-ENT           TO WS-SAVE-KEY-ENT

           DO 7100-DELETE-PSMP-QUEUE
           DO 7200-DELETE-EZ00-QUEUE

           INITIALIZE PSMP-PS01-MAP-DATA
           INITIALIZE PS00-PS01-AREA
           MOVE WS-SAVE-KEY-ENT     TO PS00-KEY-ENT
           MOVE WS-SAVE-KEY-ENT     TO PS00-PS01-KEY-ENT

           DO 0500-GET-RECORD-COUNTS
           DO 0200-BUILD-PSMP-QUEUE
           MOVE '1'                TO WS-FUNCTION-SEA-SW
           DO 0205-READ-SEA
           DO 0210-READ-PC1

           DO 0230-CHECK-FOR-Q01
           DO 0240-CHECK-FOR-Q07
           DO 0250-CHECK-FOR-Q08
           DO 0260-CHECK-FOR-Q10
           DO 0270-CHECK-FOR-Q15
           DO 0280-CHECK-FOR-Q16
           DO 0290-CHECK-FOR-Q19
           DO 0300-CHECK-FOR-Q20
           DO 0310-CHECK-FOR-Q21
           DO 0320-CHECK-FOR-Q29
           DO 0330-CHECK-FOR-Q30
           DO 0340-CHECK-FOR-Q31
           DO 0350-CHECK-FOR-Q32
           DO 0360-CHECK-FOR-Q33
17187      DO 0370-CHECK-FOR-Q39
17187      DO 0380-CHECK-FOR-Q37
170828     DO 0390-CHECK-FOR-Q45
180115     DO 0396-CHECK-FOR-Q35
21225      DO 0398-CHECK-FOR-Q46
23117      DO 0400-CHECK-FOR-Q47
231205     DO 0402-CHECK-FOR-Q48
241112     DO 0404-CHECK-FOR-Q50

      ****************************************************************
      * ADD ADDITIONAL AGENCIES HERE (E.G. 0250-CHECK-FOR-QXX)       *
      ****************************************************************

           IF WS-SUB > ZEROES
               ADD 1                   TO PSMP-QUEUE-ITEM
                                          PS00-PS01-LAST-PAGE

               DO 7125-WRITE-PSMP-QUEUE
           ENDIF

           MOVE WS-SAVE-CURR-PAGE      TO PSMP-QUEUE-ITEM
                                          PS00-PS01-CURR-PAGE

           DO 5800-LOAD-MAP-FIELDS

           DO 8000-SEND-MAP
           EJECT


      ****************************************************************
      * 1600-RETURN-FROM-EZ-SERIES - DISPLAY CURRENT PAGE AFTER A    *
      *                              RETURN FROM THE 'EZ' SERIES IN  *
      *                              DISPLAY MODE.                   *
      ****************************************************************

       1600-RETURN-FROM-EZ-SERIES.

           MOVE PS00-PS01-CURR-PAGE    TO PSMP-QUEUE-ITEM
           MOVE ZEROES                 TO PS00-PS01-SELECTION

           DO 7200-DELETE-EZ00-QUEUE

           DO 5800-LOAD-MAP-FIELDS
           DO 8000-SEND-MAP
           EJECT


      ****************************************************************
      * 2200-PF3-PROCESSING.  -   RETURNS CONTROL BACK TO THE PGM    *
      *  THAT CALLED IT.                                             *
      ****************************************************************

       2200-PF3-PROCESSING.

           DO 7100-DELETE-PSMP-QUEUE
           DO 7200-DELETE-EZ00-QUEUE

           IF PS00-FROM-APP22-SW  = 'Y'   OR
170901        PS00-FROM-APP142-SW = 'Y'
              MOVE PS00-ESCAPE-JOB-FLOW   TO TCTUA-JOB-FLOW
              MOVE PS00-ESCAPE-TRANS-ID   TO WS-XCTL-PROGRAM
              DO 7075-DELETE-PS00-QUEUE
              EXEC CICS XCTL
                        PROGRAM(WS-XCTL-TRAN)
              END-EXEC
           ELSE
              DO 7075-DELETE-PS00-QUEUE
              DO 9903-SIGN-OFF
           ENDIF



      ****************************************************************
      * 2400-PF4-PROCESSING.  KICK OFF ZE71 TO SEND PENDING CHANGES  *
      ****************************************************************
       2400-PF4-PROCESSING.
           DO 3000-CHECK-IN-USE

           MOVE ZERO                   TO WS-PC2-FOUND-COUNT
           DO 2405-READ-PC2
           IF WS-PC2-FOUND-COUNT > ZERO
              DO 2407-READ-PC1
              INITIALIZE                  CALL-ZEX71-DATA
              MOVE PS00-KEY-ENT        TO CALL-ZEX71-ENTRY-NUMBER
              MOVE PS00-KEY-GKT        TO CALL-ZEX71-KEY-GKT

               EXEC CICS START
                         TRANSID  ('ZE71')
                         FROM     (CALL-ZEX71-DATA)
                         LENGTH   (ZEX71-LENGTH)
                         NOCHECK
               END-EXEC
               MOVE -1                TO SELLNEL
      * - DATA HAS BEEN SENT TO ABI
               MOVE 00139             TO WS-MSG-KEY
               DO 8000-SEND-MAP
           ELSE
               MOVE -1                TO SELLNEL
      * ERROR - NO RECORDS FOUND
               MOVE 00086             TO WS-MSG-KEY
               DO 8000-SEND-MAP
           ENDIF


      ****************************************************************
      * 2405-READ-PC2. READS PC2 TO CHANGE ALL PENDING TO SENT STATUS*
      ****************************************************************
       2405-READ-PC2.
           FOR EACH PC2-WHOLE-REC
           WHERE (PC2-KEY-PC1   = PS00-KEY-GKT     AND
                  PC2-ACTION-CD = 'P')
            HOLD RECORDS


               ADD +1                  TO WS-PC2-FOUND-COUNT
               MOVE 'S'                TO PC2-ACTION-CD
               DO 2406-UPDATE-PC2


           WHEN NONE
               MOVE ZEROES             TO WS-PC2-FOUND-COUNT
           WHEN ERROR
               MOVE 'PC2'              TO CALL-ZAX33-TABLE
               MOVE '2405 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-GKT       TO CALL-ZAX33-KEY-VAL
               MOVE PC2-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC2-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 2406-UPDATE-PC2 - UPDATES THE PC2 RECORD                     *
      ****************************************************************
       2406-UPDATE-PC2.
           MOVE WS-CURRENT-YYYYMMDD       TO PC2-LAST-UPDATE-DATE
           MOVE WS-CURRENT-TIME           TO PC2-LAST-UPDATE-TIME
           MOVE WS-OPID                   TO PC2-OPID-2

           UPDATE PC2-WHOLE-REC

           IF PC2-WHOLE-REC-RA-STATUS-CODE GREATER THAN SPACES
               MOVE 'PC2'              TO CALL-ZAX33-TABLE
               MOVE '2406 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-GKT       TO CALL-ZAX33-KEY-VAL
               MOVE PC2-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC2-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDIF


      ****************************************************************
      * 2407-READ-PC1. READS PC1 TO UPDATE CORRECTIONS COMMITTED CODE*
      ****************************************************************
       2407-READ-PC1.
           FOR FIRST 1 PC1-WHOLE-REC
           WHERE (PC1-KEY-PC1   = PS00-KEY-GKT)
            ORDER DESCENDING BY PC1-KEY-GKT
            HOLD RECORDS

               IF PC1-PROCESS-CD = 'I'
                  MOVE 'Y'            TO PS00-NEW-ENTRY-SW
                  DO 7025-REWRITE-PS00-QUEUE
                  MOVE 'C'                 TO PC1-PROCESS-CD
                  MOVE WS-CURRENT-YYYYMMDD TO PC1-LAST-UPDATE-DATE
                  MOVE WS-CURRENT-YYYYMMDD TO PC1-COMMIT-DATE
                  MOVE WS-CURRENT-TIME     TO PC1-LAST-UPDATE-TIME
                  MOVE WS-CURRENT-TIME     TO PC1-COMMIT-TIME
                  MOVE WS-OPID             TO PC1-OPID-2
                  DO 6020-UPDATE-PC1
               ENDIF


           WHEN NONE
           WHEN ERROR
               MOVE 'PC1'              TO CALL-ZAX33-TABLE
               MOVE '2407 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-GKT       TO CALL-ZAX33-KEY-VAL
               MOVE PC1-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC1-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR







      ****************************************************************
      * 2600-PF7-PROCESSING.  PAGE BACKWARD.                         *
      ****************************************************************

       2600-PF7-PROCESSING.

           COMPUTE PS00-PS01-CURR-PAGE EQUAL
                   PS00-PS01-CURR-PAGE - 2

           DO 2700-PF8-PROCESSING

      ****************************************************************
      * 2700-PF8-PROCESSING.  PAGE FORWARD.                          *
      ****************************************************************

       2700-PF8-PROCESSING.

           COMPUTE WS-PAGE =
                   PS00-PS01-CURR-PAGE + 1

           IF WS-PAGE > PS00-PS01-LAST-PAGE

      * CANNOT PAGE FORWARD ANY FURTHER

               MOVE 00821              TO WS-MSG-KEY
           ELSE
              ADD 1                    TO PS00-PS01-CURR-PAGE
              MOVE PS00-PS01-CURR-PAGE TO PSMP-QUEUE-ITEM

              DO 5800-LOAD-MAP-FIELDS
           ENDIF


      ****************************************************************
      * 2800-PF9-PROCESSING - DISPLAY ABI RESULTS                    *
      ****************************************************************
       2800-PF9-PROCESSING.

           IF PS00-KEY-ENT > SPACES
              DO 8200-RECEIVE-MAP-PSM011

              DO 5000-EDIT-MAP-RTN
              DO 3000-CHECK-IN-USE

              IF PS00-KEY-ENT NOT = PS00-PS01-KEY-ENT
      * ERROR - YOU MUST PRESS ENTER TO RETRIEVE DATA FIRST
                 MOVE 03088                  TO WS-MSG-KEY
                 DO 8000-SEND-MAP
              ENDIF

      *       DO 7025-REWRITE-PS00-QUEUE

              MOVE EIBTRMID               TO BD00-TERM

              EXEC CICS DELETEQ TS
                        QUEUE   (BD00-QUEUE-NAME)
                        NOHANDLE
              END-EXEC

              INITIALIZE BD00-QUEUE-DATA

              MOVE PS00-KEY-ENT       TO BD00-ENTRY-NUM


              MOVE 'PS01'                 TO BD00-RETURN-TRANS-ID
                                             BD00-ESCAPE-TRANS-ID
              MOVE '3'                    TO BD00-RETURN-JOB-FLOW
                                             BD00-ESCAPE-JOB-FLOW
              MOVE 'N'                    TO BD00-SIGNOFF-SW
              MOVE 'Y'                    TO BD00-NO-MAINT-FLAG
                                             BD00-NON-MAINT-ENTRY
                                             BD00-QUEUE-EXISTS-FLAG

              EXEC CICS WRITEQ TS
                        QUEUE  (BD00-QUEUE-NAME)
                        FROM   (BD00-QUEUE-DATA)
                        ITEM   (BD00-QUEUE-ITEM)
                        LENGTH (BD00-QUEUE-LENGTH)
              END-EXEC

              MOVE '0'                    TO TCTUA-JOB-FLOW
              MOVE 'BD01'                 TO WS-XCTL-PROGRAM
              EXEC CICS XCTL
                        PROGRAM(WS-XCTL-TRAN)
              END-EXEC
           ELSE
              DO 3000-CHECK-IN-USE

      * ERROR - ENTRY NUMBER IS REQUIRED FOR THE OPTION SELECTED
              MOVE 01640                  TO WS-MSG-KEY
              MOVE -1                     TO RELNUML
              DO 8000-SEND-MAP
           ENDIF

           EJECT


      ****************************************************************
      * 2850-PF12-PROCESSING - TRANSFER TO R20A TO REVIEW SHIPMENT   *
      ****************************************************************
       2850-PF12-PROCESSING.
           MOVE SPACES                 TO TCAU-QUEUE-DATA
           DO 7500-DELETE-TCAU-QUEUE

           MOVE SPACES                 TO R20A-QUEUE-DATA
           DO 7600-DELETE-R20A-QUEUE

           IF PS00-KEY-ENT > SPACES
              DO 8200-RECEIVE-MAP-PSM011

              DO 5000-EDIT-MAP-RTN
              DO 3000-CHECK-IN-USE

              IF PS00-KEY-ENT NOT = PS00-PS01-KEY-ENT
      * ERROR - YOU MUST PRESS ENTER TO RETRIEVE DATA FIRST
                 MOVE 03088                  TO WS-MSG-KEY
                 DO 8000-SEND-MAP
              ENDIF

              MOVE PS00-KEY-ENT        TO PS00-PS01-KEY-ENT
      *       DO 7030-REWRITE-ED00-QUEUE

              MOVE PS00-KEY-ENT        TO WS-KEY-ENT
              DO 2970-GET-TCW

              MOVE PS00-KEY-ENT        TO R20A-KEY-ESM

              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO R20A-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO R20A-INV-SEQ-NO
              ENDIF

              DO 2860-GET-ESM

              MOVE LOW-VALUES          TO TCTUA-SELECTIVITY-DATA

              IF CALL-ZAX91-STATUS-CODE = '14'
                 IF WS-FOUND-IN-DB-FLAG = 'Y'
                    MOVE 'Y'           TO TCTUA-EN-FLAG
                    MOVE 'Y'           TO TCTUA-EN-RETURN-FLAG
                    MOVE 'PS01    '    TO TCTUA-EN-RETURN-PGM
                    MOVE 'D'           TO R20A-VIEW-TYPE
                    MOVE 'Y'           TO R20A-VIEW-DB-FLAG
                    MOVE ' '           TO R20A-VIEW-WF-FLAG
                    MOVE '2'           TO TCTUA-VARIABLE-JOB-FLOW
                                          TCTUA-TRANS-JOB-FLOW
                                          TCTUA-RETURN-JOB-FLOW
                    MOVE '1'           TO TCTUA-SHIPMENT-INFO-FLAG
                    MOVE '1'           TO TCTUA-JOB-FLOW
                    MOVE 'PS01'        TO TCTUA-VARIABLE-TRANS-CODE
                                          TCTUA-RETURN-TRANS-CODE
                                          TCTUA-TRANS-CODE
                    MOVE CALL-ZAX91-RELEASE-NUM
                                       TO EBD-KEY-ENT
                    MOVE ZEROES
                                       TO EBD-INV-SEQ-NO
                    MOVE CALL-ZAX91-TCW-REC
                                       TO TCAU-TCW-REC

                    DO 7520-WRITE-TCAU-QUEUE

                    DO 7620-WRITE-R20A-QUEUE

      *             DO 7025-REWRITE-PS00-QUEUE

                    MOVE 'R20A'        TO WS-XCTL-PROGRAM

                    EXEC CICS XCTL
                         PROGRAM(WS-XCTL-TRAN)
                    END-EXEC
                 ELSE
                    MOVE '2'           TO WS-FUNCTION-SEA-SW
                    DO 0205-READ-SEA
                    IF WS-FOUND-IN-DB-FLAG = 'Y'
                       DO 2890-XCTL-DC01
                    ELSE
                       MOVE -1         TO RELNUML
      * ERROR- INVALID ENTRY NUMBER
                       MOVE 00443      TO WS-MSG-KEY
                       DO 8000-SEND-MAP
                    ENDIF
                 ENDIF
              ENDIF

              MOVE 'D'                 TO SYS-AUDIT-SCREEN-FLAG

              IF (EBD-CARGO-MANIF-NO > SPACE          OR
                  EBD-CARGO-IT-NUMBER > SPACE)        AND
                 NOT EBD-CARGO-RESUMED-IN-CLASS
                 MOVE 'C'              TO SYS-AUDIT-SCREEN-FLAG

                 IF CALL-ZAX91-ALT-INDEX NOT > '           000'
                    MOVE 'A'           TO SYS-AUDIT-SCREEN-FLAG
                 ELSE
                    IF (EBD-CARGO-HOLD-REASON-CODE     > SPACE  AND
                        EBD-CARGO-HOLD-REASON-CODE NOT = 'D')   OR
                        EBD-CARGO-ABI-ERROR-FLAG NOT > SPACE
                       MOVE 'B'        TO SYS-AUDIT-SCREEN-FLAG
                    ENDIF
                 ENDIF
              ELSE
                 IF (EBD-HOLD-REASON-CODE NUMERIC  AND
                     EBD-HOLD-REASON-CODE > ZERO)  OR
                     EBD-HOLD-REASON-CODE = 'A'    OR
                     EBD-HOLD-REASON-CODE = 'B'    OR
                     EBD-HOLD-REASON-CODE = 'C'    OR
                     EBD-HOLD-REASON-CODE = 'K'    OR
                     EBD-HOLD-REASON-CODE = 'D'
                    IF EBD-HOLD-REASON-CODE = 4    OR
                       EBD-HOLD-REASON-CODE = 3    OR
                       EBD-HOLD-REASON-CODE = 'B'  OR
                       EBD-HOLD-REASON-CODE = 'C'
                       MOVE  'B'       TO  SYS-AUDIT-SCREEN-FLAG
                    ELSE
                       IF EBD-HOLD-REASON-CODE = 5    OR
                          EBD-HOLD-REASON-CODE = 8    OR
                          EBD-HOLD-REASON-CODE = 'A'  OR
                          EBD-HOLD-REASON-CODE = 'D'
                          MOVE 'C'     TO SYS-AUDIT-SCREEN-FLAG
                       ELSE
                          MOVE 'B'     TO SYS-AUDIT-SCREEN-FLAG
                       ENDIF
                    ENDIF
                 ELSE
                    IF (EBD-CYCLE-NUMBER NUMERIC AND
                        EBD-CYCLE-NUMBER GREATER THAN ZERO)
                    ELSE
                       IF EBD-NUMBER-OF-TARIFF-LINES > ZERO
                          MOVE 'C'     TO SYS-AUDIT-SCREEN-FLAG
                       ELSE
                          MOVE 'B'     TO SYS-AUDIT-SCREEN-FLAG
                       ENDIF
                    ENDIF
                 ENDIF
              ENDIF

              IF EBD-HOLD-REASON-CODE NOT EQUAL '4'       AND
                 EBD-HOLD-REASON-CODE NOT EQUAL '5'       AND
                 EBD-CARGO-HOLD-REASON-CODE NOT EQUAL '4' AND
                 EBD-CARGO-HOLD-REASON-CODE NOT EQUAL '5' AND
                (EBD-CYCLE-NUMBER NOT NUMERIC             OR
                 EBD-CYCLE-NUMBER EQUAL ZERO)             AND
                 EBD-PAPERS-AHEAD-FLAG EQUAL 'Y'
                 MOVE 'C'              TO SYS-AUDIT-SCREEN-FLAG
              ENDIF

              IF EBD-HOLD-REASON-CODE EQUAL 'K'
                 MOVE 'D'              TO SYS-AUDIT-SCREEN-FLAG
              ENDIF

              MOVE EBD-SHIPPER-NUMBER  TO WS-SHIPPER-NO

              EXEC CICS READ
                        DATASET ('CLASRE2')
                        RIDFLD  (WS-CLASREC-KEY)
                        SET     (ADDRESS OF CLASS-RECORD)
                        LENGTH  (WS-CLASS-LENGTH)
                        NOHANDLE
              END-EXEC

              IF EIBRCODE EQUAL LOW-VALUES
                  IF CLASS-REC-DELETED OR
                     CLASS-NEXT-LINE EQUAL ZERO
                      MOVE SPACES      TO WS-CLASSREC-FLAG
                  ELSE
                      MOVE 'Y'         TO WS-CLASSREC-FLAG
                  ENDIF
              ENDIF

              MOVE CALL-ZAX91-TCW-REC  TO TCAU-TCW-REC

              DO 7520-WRITE-TCAU-QUEUE

              MOVE 'Y'                 TO TCTUA-EN-FLAG
              MOVE 'Y'                 TO TCTUA-EN-RETURN-FLAG
              MOVE 'PS01    '          TO TCTUA-EN-RETURN-PGM
              IF WS-FOUND-IN-DB-FLAG = 'Y'
                  MOVE 'B'             TO R20A-VIEW-TYPE
                  MOVE 'Y'             TO R20A-VIEW-DB-FLAG
                  MOVE '_'             TO R20A-VIEW-WF-FLAG
              ELSE
                  MOVE 'W'             TO R20A-VIEW-TYPE
                  MOVE '_'             TO R20A-VIEW-DB-FLAG
                  MOVE 'Y'             TO R20A-VIEW-WF-FLAG
              ENDIF
              MOVE '2'                 TO TCTUA-VARIABLE-JOB-FLOW
                                          TCTUA-TRANS-JOB-FLOW
                                          TCTUA-RETURN-JOB-FLOW
              MOVE '1'                 TO TCTUA-SHIPMENT-INFO-FLAG
              MOVE '1'                 TO TCTUA-JOB-FLOW
              IF WS-CLASSREC-FLAG = 'Y'
                  MOVE 'PS01'          TO TCTUA-VARIABLE-TRANS-CODE
              ENDIF
              MOVE 'PS01'              TO TCTUA-RETURN-TRANS-CODE
                                          TCTUA-TRANS-CODE

              IF ((EBD-CARGO-PRIMARY-KEY     > SPACE     AND
                   EBD-CARGO-PRIMARY-KEY NOT =
                   '                000      000000000'  AND
                   NOT EBD-CARGO-RESUMED-IN-CLASS)       OR
                  (EBD-CARGO-HOLD-REASON-CODE = '6'      OR
                   EBD-CARGO-HOLD-REASON-CODE = '7'      OR
                   EBD-CARGO-HOLD-REASON-CODE = '8')      OR
                  (EBD-CYCLE-NUMBER-ALPHA NOT > '00000'   AND
                   NOT EBD-SHIPMENT-ON-HOLD               AND
                   EBD-TRAINING-FLAG NOT = 'T'))
                 MOVE '1'              TO TCTUA-SELECTIVITY-CTRL
              ELSE
                 MOVE '0'              TO TCTUA-SELECTIVITY-CTRL
              ENDIF

              IF (EBD-CS-TC-FLAG        = 'Y'   OR
                  EBD-BCS-TC-FLAG       = 'Y'   OR
                  EBD-PAPERS-AHEAD-FLAG = 'Y')  AND
                  NOT EBD-SHIPMENT-ON-HOLD      AND
                  NOT EBD-CARGO-RESUMED-IN-CLASS
                 MOVE '1'              TO TCTUA-SELECTIVITY-CTRL
              ENDIF

              IF (EBD-RELEASE-PROC-CD = 'BCS'   OR
                  EBD-RELEASE-PROC-CD = 'CS ')  AND
                  NOT EBD-SHIPMENT-ON-HOLD      AND
                  NOT EBD-CARGO-RESUMED-IN-CLASS
                 MOVE '1'              TO TCTUA-SELECTIVITY-CTRL
              ENDIF

              DO 7620-WRITE-R20A-QUEUE

              MOVE 'R20A'              TO WS-XCTL-PROGRAM

              EXEC CICS XCTL
                     PROGRAM(WS-XCTL-TRAN)
              END-EXEC
           ELSE
              DO 3000-CHECK-IN-USE

      * ERROR - INVALID ENTRY NUMBER

              MOVE 00443               TO WS-MSG-KEY
              MOVE -1                  TO RELNUML

              DO 8000-SEND-MAP
           ENDIF
           EJECT


      ****************************************************************
      * 2860-GET-ESM - READS ESM TO HELP DETERMINE HOW R20AM1 IS     *
      *                DISPLAYED.                                    *
      ****************************************************************
       2860-GET-ESM.

           FOR FIRST 1 ESM-PS01-DVW
           WHERE (ESM-KEY-ESM = PS00-KEY-ENT)

               IF ESM-ENTRY-SUMRY-TYPE > '  '
                  MOVE 000             TO WS-INV-SEQ-NO
                  DO 2870-GET-CIC
                  IF WS-FOUND-IN-DB-FLAG = 'Y'
                  ELSE
                     MOVE 001          TO WS-INV-SEQ-NO
                     DO 2870-GET-CIC
                  ENDIF
               ELSE
                  MOVE ' '             TO WS-FOUND-IN-DB-FLAG
               ENDIF

           WHEN NONE
               INITIALIZE ESM-PS01-DVW-WORKAREA
               MOVE ' '                TO WS-FOUND-IN-DB-FLAG

           WHEN ERROR
               MOVE 'ESM'              TO CALL-ZAX33-TABLE
               MOVE '2860 ERR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-ENT       TO CALL-ZAX33-KEY-VAL
               MOVE ESM-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE ESM-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               FREE SET ESM-PS01-DVW
               DO 9900-FREE-SET
           ENDFOR
           EJECT


      ****************************************************************
      * 2870-GET-CIC - READS CIC TO HELP DETERMINE HOW R20AM1 IS    *
      *                 DISPLAYED.                                   *
      ****************************************************************
       2870-GET-CIC.

           FOR FIRST 1 CIC-PS01-DVW
           WHERE (CIC-KEY-ESM = PS00-KEY-ENT   AND
                  CIC-INV-ID  = WS-INV-SEQ-NO)

               MOVE 'Y'                TO WS-FOUND-IN-DB-FLAG

           WHEN NONE
               INITIALIZE CIC-PS01-DVW-WORKAREA
               MOVE ' '                TO WS-FOUND-IN-DB-FLAG

           WHEN ERROR
               MOVE 'CIC'              TO CALL-ZAX33-TABLE
               MOVE '2870 ERR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-ENT       TO CALL-ZAX33-KEY-VAL
               MOVE CIC-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE CIC-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               FREE SET CIC-PS01-DVW
               DO 9900-FREE-SET
           ENDFOR
           EJECT




      ****************************************************************
      * 2890-XCTL-DC01 - XCTL'S TO DC01 IF ENTRY WAS DELETED.        *
      ****************************************************************
       2890-XCTL-DC01.
           MOVE EIBTRMID               TO DC00-TERM

           EXEC CICS DELETEQ TS
                     QUEUE (DC00-QUEUE-NAME)
                     NOHANDLE
           END-EXEC

           INITIALIZE DC00-QUEUE-DATA
           MOVE 'PS01'                 TO DC00-RETURN-TRANS-ID
                                          DC00-ESCAPE-TRANS-ID
           MOVE '2'                    TO DC00-RETURN-JOB-FLOW
                                          DC00-ESCAPE-JOB-FLOW
           MOVE SEA-INT-FILE-NO        TO DC00-FILE-NUMBER
           MOVE PS00-KEY-ENT           TO DC00-KEY-ENT

           EXEC CICS WRITEQ TS
                     QUEUE (DC00-QUEUE-NAME)
                     FROM  (DC00-QUEUE-DATA)
                     ITEM  (DC00-QUEUE-ITEM)
                     LENGTH(DC00-QUEUE-LENGTH)
           END-EXEC


           MOVE '0'                    TO TCTUA-JOB-FLOW
           MOVE 'DC01'                 TO WS-XCTL-PROGRAM

           EXEC CICS XCTL
                     PROGRAM(WS-XCTL-TRAN)
           END-EXEC
           EJECT




       2900-ENTER-PROCESSING.

           DO 8200-RECEIVE-MAP-PSM011

           DO 5000-EDIT-MAP-RTN

           DO 3000-CHECK-IN-USE

           IF PS00-KEY-ENT NOT = PS00-PS01-KEY-ENT
              DO 2905-ENTER-LOAD-PROCESS
           ELSE
              DO 2910-ENTER-PROCESSING
           ENDIF


       2905-ENTER-LOAD-PROCESS.
           DO 5100-CHECK-ENTRY-NO
           IF WS-MSG-KEY > 0
               DO 8000-SEND-MAP
           ENDIF
16308      DO 5110-READ-TRI
16308      IF WS-MSG-KEY > 0
16308          DO 8000-SEND-MAP
16308      ENDIF
           MOVE PS00-PS01-KEY-ENT  TO PS00-KEY-ENT
           MOVE 'Y'                TO PS00-NEW-ENTRY-SW
           DO 0100-LOAD-ENTRY


       2910-ENTER-PROCESSING.
           DO 5200-DETERMINE-DATA-TO-EDIT
           DO 5300-EDIT-VIEW-SW

           IF WS-MSG-KEY > 0
               DO 8000-SEND-MAP
           ENDIF

           MOVE PS00-PS01-SELECTION    TO WS-SUB
           IF PS00-VIEW-SW = 'Y'
              MOVE 'V'                 TO PS00-MODE-INDICATOR
           ELSE
              MOVE 'E'                 TO PS00-MODE-INDICATOR
           ENDIF

17009 *    IF PS00-SECURITY-SW   NOT = 'Y'
17009 *       MOVE 'V'                 TO PS00-MODE-INDICATOR
17009 *    ENDIF

           DO 7025-REWRITE-PS00-QUEUE

           IF PSMP-PS01-PGA-CD (WS-SUB) = 'EPA' AND
              PSMP-PS01-PGM-CD (WS-SUB) = 'VNE'
               DO 3100-PGA-EPA-VNE-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'EPA' AND
              PSMP-PS01-PGM-CD (WS-SUB) = 'ODS'
               DO 3200-PGA-EPA-ODS-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'EPA' AND
             (PSMP-PS01-PGM-CD (WS-SUB) = 'PS1' OR
              PSMP-PS01-PGM-CD (WS-SUB) = 'PS2' OR
              PSMP-PS01-PGM-CD (WS-SUB) = 'PS3')
               DO 3300-PGA-EPA-PS-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'FSI'
               DO 3360-PGA-FSI-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'NHT'
               DO 3380-PGA-NHT-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'FDA'
16264         IF EBD-HUB-FDA-STATUS = '04'   OR
                 PS00-MODE-INDICATOR = 'V'
                 DO 3400-PGA-FDA-PROCESSING
              ELSE
      * ERROR - CANNOT REPROCESS, ENTRY NOT IN FDA REJECT STATUS
                 MOVE 05260                  TO WS-MSG-KEY
                 DO 8000-SEND-MAP
              ENDIF
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'DTC'
               DO 3420-PGA-DTC-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'TTB'
               DO 3440-PGA-TTB-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'APH'
               DO 3460-PGA-APH-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'NMF' AND
              PSMP-PS01-PGM-CD (WS-SUB) = '370'
               DO 3480-PGA-NMF-370-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'NMF' AND
              PSMP-PS01-PGM-CD (WS-SUB) = 'HMS'
               DO 3500-PGA-NMF-HMS-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'NMF' AND
              PSMP-PS01-PGM-CD (WS-SUB) = 'AMR'
               DO 3520-PGA-NMF-AMR-PROCESSING
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'AMS'
21225         IF PSMP-PS01-PGM-CD (WS-SUB) = 'NOP'
21225            DO 3555-PGA-AMS-NOP-PROCESSING
21225         ELSE
                 DO 3540-PGA-AMS-PROCESSING
21225         ENDIF
           ENDIF
           IF PSMP-PS01-PGA-CD (WS-SUB) = 'ATF'
               DO 3560-PGA-ATF-PROCESSING
           ENDIF
170602     IF PSMP-PS01-PGA-CD (WS-SUB) = 'EPA' AND
170602        PSMP-PS01-PGM-CD (WS-SUB) = 'TSC'
170602         DO 3580-PGA-TSC-PROCESSING
170602     ENDIF
17187      IF PSMP-PS01-PGA-CD (WS-SUB) = 'OMC'
17187          DO 3590-PGA-OMC-PROCESSING
17187      ENDIF
17187      IF PSMP-PS01-PGA-CD (WS-SUB) = 'DEA'
17187          DO 3600-PGA-DEA-PROCESSING
17187      ENDIF
170828     IF PSMP-PS01-PGA-CD (WS-SUB) = 'NMF' AND
170828        PSMP-PS01-PGM-CD (WS-SUB) = 'SIM'
170828         DO 3620-PGA-NMF-SIM-PROCESSING
170828     ENDIF
180115     IF PSMP-PS01-PGA-CD (WS-SUB) = 'FWS'
20246         IF EBD-HUB-FWS-STATUS = '04'   OR
20246            PS00-MODE-INDICATOR = 'V'
20246            DO 3640-PGA-FWS-PROCESSING
20246         ELSE
20246 * ERROR - CANNOT REPROCESS, ENTRY NOT IN FWS REJECT STATUS
20246            MOVE 06254                  TO WS-MSG-KEY
20246            DO 8000-SEND-MAP
20246         ENDIF
180115     ENDIF
23117      IF PSMP-PS01-PGA-CD (WS-SUB) = 'NMF' AND
23117         PSMP-PS01-PGM-CD (WS-SUB) = 'COA'
23117          DO 3660-PGA-NMF-COA-PROCESSING
23117      ENDIF
231205     IF PSMP-PS01-PGA-CD (WS-SUB) = 'EPA' AND
231205        PSMP-PS01-PGM-CD (WS-SUB) = 'HFC'
231205         DO 3680-PGA-EPA-HFC-PROCESSING
231205     ENDIF
241112     IF PSMP-PS01-PGA-CD (WS-SUB) = 'CPS'
241112         DO 3700-PGA-CPS-PROCESSING
241112     ENDIF


      ****************************************************************
      * ADD ADDITIONAL AGENCIES HERE                                 *
      * (E.G. 3300-PGA-XXX-XXX-PROCESSING).                          *
      ****************************************************************

      * NOTHING SELECTED; NO ACTION TAKEN

           MOVE 01278                  TO WS-MSG-KEY

           DO 8000-SEND-MAP


      ****************************************************************
      * 2915-GET-CIT.  GET CIT FOR TARIFF NUMBER.                    *
      ****************************************************************
       2915-GET-CIT.

           FOR FIRST 1 CIT-PS01-DVW
           WHERE (CIT-KEY-CIT = PS00-KEY-CIT)

           WHEN NONE

           WHEN ERROR
               MOVE 'CIT'              TO CALL-ZAX33-TABLE
               MOVE '2910 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-CIT       TO CALL-ZAX33-KEY-VAL
               MOVE CIT-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE CIT-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 2920-GET-CIL.  GET CIL FOR LINE VALUE AND CURRENCY           *
      ****************************************************************

       2920-GET-CIL.

           FOR FIRST 1 CIL-PS01-DVW
           WHERE (CIL-KEY-CIL = CIT-KEY-CIL)

               DO 0420-GET-CIC

           WHEN NONE

           WHEN ERROR
               MOVE 'CIL'              TO CALL-ZAX33-TABLE
               MOVE '2920 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE CIT-KEY-CIL        TO CALL-ZAX33-KEY-VAL
               MOVE CIL-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE CIL-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

      *****************************************************************
      * 2940-CIT-TARIFF-DESC     -  GET TARIFF NUMBER DESC
      *****************************************************************
       2940-CIT-TARIFF-DESC.

           MOVE ZEROS                  TO WS-TARIFF-VER-KEY
           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO WS-TARIFF-NUM-KEY
           MULTIPLY WS-CURRENT-YYYYMMDD-N BY -1 GIVING
                                       WS-TARIFF-DATE-KEY

           DO 2945-READ-TARIFF

           EJECT

      *****************************************************************
      * 2945-READ-TARIFF - READS THE E99 TARIFF FOR A SPECIFIC TARIFF *
      * NUMBER AND FORMATS THE TARIFF RECORD VIA A LINK TO SUB PROGRAM*
      * ZBX40.                                                        *
      *****************************************************************

       2945-READ-TARIFF.

           MOVE LOW-VALUES             TO E99-PASS-RECORD
           MOVE WS-MAX-TARIFF-LEN      TO WS-TARIFF-LEN

           EXEC CICS READ
                     DATASET('TARIF2')
                     RIDFLD(WS-TARIFF-KEY)
                     GTEQ
                     LENGTH(WS-TARIFF-LEN)
                     INTO(WS-E99-RECORD)
                     NOHANDLE
           END-EXEC

           IF EIBRCODE EQUAL LOW-VALUES AND
              E99-TARIFF-NUMBER EQUAL WS-TARIFF-NUM-KEY
               MOVE WS-E99-RECORD      TO CALL-ZBX40-DATA

               EXEC CICS LINK
                         PROGRAM  ('ZB40')
                         COMMAREA (CALL-ZBX40-DATA)
                         LENGTH   (ZBX40-LENGTH)
               END-EXEC
           ENDIF
           EJECT

      ****************************************************************
      * 2950-GET-CPR.  GET CPR FOR PRODUCT DESCRIPTION               *
      ****************************************************************

       2950-GET-CPR.

           FOR FIRST 1 CPR-PS01-DVW
           WHERE (CPR-KEY-CPR = CIL-KEY-CPR)

           WHEN NONE
               MOVE SPACES             TO CPR-PROD-DESC

           WHEN ERROR
               MOVE 'CPR'              TO CALL-ZAX33-TABLE
               MOVE '2950 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE CIL-KEY-CPR        TO CALL-ZAX33-KEY-VAL
               MOVE CPR-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE CPR-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR




      ****************************************************************
      * 2970-GET-TCW - READ THE TCW TABLE USING THE ZAX91 METHODOLOGY*
      ****************************************************************

       2970-GET-TCW.

           INITIALIZE CALL-ZAX91-DATA

           MOVE 'PS01'                      TO CALL-ZAX91-CURRENT-PROG
           MOVE WS-KEY-ENT                  TO CALL-ZAX91-ALT-INDEX
           MOVE 000                         TO CALL-ZAX91-INV-SEQ
           MOVE 'E'                         TO CALL-ZAX91-FUNCTION

           DO 2975-LINK-ZAX91



      ****************************************************************
      * 2975-LINK-ZAX91- WILL PERFORM THE PHYSICAL LINK TO SUB-      *
      *                  ROUTINE ZAX91.                              *
      ****************************************************************

       2975-LINK-ZAX91.

           MOVE 'Y'                    TO WS-FOUND-SW

           EXEC CICS LINK
                     PROGRAM ('ZA91')
                     COMMAREA(CALL-ZAX91-DATA)
                     LENGTH  (ZAX91-LENGTH)
           END-EXEC

           IF CALL-ZAX91-STATUS-CODE = '14'
              INITIALIZE CALL-ZAX91-DATA

              MOVE 'PS01'                   TO CALL-ZAX91-CURRENT-PROG
              MOVE PS00-KEY-ENT             TO CALL-ZAX91-ALT-INDEX
              MOVE 001                      TO CALL-ZAX91-INV-SEQ
              MOVE 'E'                      TO CALL-ZAX91-FUNCTION

              EXEC CICS LINK
                   PROGRAM  ('ZA91')
                   COMMAREA (CALL-ZAX91-DATA)
                   LENGTH   (ZAX91-LENGTH)
              END-EXEC

              IF CALL-ZAX91-STATUS-CODE = '14'
                 MOVE SPACES           TO WS-FOUND-SW
              ENDIF
           ENDIF
           EJECT


      *****************************************************************
      *3000-CHECK-IN-USE - CHECK TO SEE IF ENTRY IS STILL BEING       *
      *                    PROCESSED.                                 *
      *****************************************************************
       3000-CHECK-IN-USE.

           MOVE PS00-PS01-KEY-ENT      TO WS-KEY-ENT
           DO 2970-GET-TCW
           IF CALL-ZAX91-REC-INUSE = 'Y'
               MOVE EBD-TERMINAL-ID    TO WS-IN-USE-TERMID
251126         MOVE UNPROT-BRT-PEN-FSET
                                       TO RELNUMA
               MOVE -1                 TO RELNUML
      * SHIPMENT ALREADY IN USE BY XXXX
               MOVE 00997              TO WS-MSG-KEY
               DO 8000-SEND-MAP
           ENDIF



      *****************************************************************
      *3100-PGA-EPA-VNE-PROCESSING  - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR VNE PROCESSING. *
      *****************************************************************

       3100-PGA-EPA-VNE-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3150-GET-Q01

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q01-PROD-DESC-2 > SPACES
              MOVE Q01-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'EP3'
                 MOVE 'M'              TO EZ00-EZ01-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'EP4'
                    MOVE 'Y'           TO EZ00-EZ01-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF

              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

           MOVE Q01-FORCED-FLAG        TO EZ00-EZ01-FORCED-FLAG
           MOVE 'Q01'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ01'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3150-GET-Q01 - READ THE Q01 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3150-GET-Q01.

           FOR FIRST 1 Q01-PS01-DVW
           WHERE (Q01-KEY-Q01 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q01'              TO CALL-ZAX33-TABLE
               MOVE '3150 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q01-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q01-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3200-PGA-EPA-ODS-PROCESSING  - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR ODS PROCESSING. *
      *****************************************************************

       3200-PGA-EPA-ODS-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3250-GET-Q07

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q07-PROD-DESC-2 > SPACES
              MOVE Q07-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

170602     MOVE 1                      TO WS-PGA-SUB
170602     MOVE SPACES                 TO WS-EP7-FLAG
170602                                    WS-EP8-FLAG

170602     LOOP UNTIL WS-PGA-SUB > 20
170602        IF TRF-VL-PGA (WS-PGA-SUB) = 'EP7'
170602           MOVE 'Y'              TO WS-EP7-FLAG
170602        ENDIF
170602        IF TRF-VL-PGA (WS-PGA-SUB) = 'EP8'
170602           MOVE 'Y'              TO WS-EP8-FLAG
170602        ENDIF

170602        ADD 1                    TO WS-PGA-SUB
170602     ENDLOOP

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'EP1'
170602           MOVE TRF-VL-PGA (WS-PGA-SUB)
170602                                 TO EZ00-EZ21-TRF-PGA-CODE
                 MOVE 'M'              TO EZ00-EZ21-PGA-REQUIRED-FLAG
170602                                    EZ00-EZ21-PGA-ODS-REQ-FLAG
170602           IF TRF-SPC(114)     EQUAL '1'
170602              MOVE 'Y'           TO EZ00-EZ21-PGA-TSC-REQ-FLAG
170602                                    EZ00-EZ21-TIC-114-ON
170602           ENDIF
170602           IF TRF-SPC(115)     EQUAL '1'
170602              MOVE 'Y'           TO EZ00-EZ21-TIC-115-ON
170602           ENDIF
170602           IF TRF-SPC(115)     EQUAL '1' OR
170602             (TRF-SPC(114) NOT EQUAL '1' AND
170602              TRF-SPC(115) NOT EQUAL '1')
170602              MOVE 'Z'           TO EZ00-EZ21-PGA-TSC-REQ-FLAG
170602           ENDIF
170602           IF WS-EP7-FLAG = 'Y'
170602              MOVE 'M'           TO EZ00-EZ21-PGA-TSC-REQ-FLAG
170602           ENDIF
170602           IF WS-EP8-FLAG = 'Y'
170602              MOVE 'Y'           TO EZ00-EZ21-PGA-TSC-REQ-FLAG
170602           ENDIF
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'EP2'
170602              MOVE TRF-VL-PGA (WS-PGA-SUB)
170602                                 TO EZ00-EZ21-TRF-PGA-CODE
                    MOVE 'Y'           TO EZ00-EZ21-PGA-REQUIRED-FLAG
170602                                    EZ00-EZ21-PGA-ODS-REQ-FLAG
170602                                    EZ00-EZ21-PGA-TSC-REQ-FLAG
                 ENDIF
              ENDIF

              ADD 1                    TO WS-PGA-SUB
           ENDLOOP


170602     MOVE 'ODS'                  TO EZ00-EZ21-PROGRAM-CODE
170602                                    EZ00-PROGRAM-CD
           MOVE Q07-FORCED-FLAG        TO EZ00-EZ21-FORCED-FLAG
           MOVE 'Q07'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ21'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3250-GET-Q07 - READ THE Q07 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3250-GET-Q07.

           FOR FIRST 1 Q07-PS01-DVW
           WHERE (Q07-KEY-Q07 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q07'              TO CALL-ZAX33-TABLE
               MOVE '3250 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q07-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q07-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

      *****************************************************************
      *3300-PGA-EPA-PS-PROCESSING   - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR PS  PROCESSING. *
      *****************************************************************

       3300-PGA-EPA-PS-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3350-GET-Q08

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q08-PROD-DESC-2 > SPACES
              MOVE Q08-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'EP5'
                 MOVE 'M'              TO EZ00-EZ13-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'EP6'
                    MOVE 'Y'           TO EZ00-EZ13-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF

              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

           MOVE Q08-FORCED-FLAG        TO EZ00-EZ13-FORCED-FLAG
           MOVE 'Q08'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ13'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3350-GET-Q08 - READ THE Q08 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3350-GET-Q08.

           FOR FIRST 1 Q08-PS01-DVW
           WHERE (Q08-KEY-Q08 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q08'              TO CALL-ZAX33-TABLE
               MOVE '3350 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q08-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q08-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3360-PGA-FSI-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR FSI PROCESSING. *
      *****************************************************************

       3360-PGA-FSI-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3370-GET-Q10

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q10-PROD-DESC-2 > SPACES
              MOVE Q10-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'FS3'
                 MOVE 'M'              TO EZ00-EZ19-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'FS4'
                    MOVE 'Y'           TO EZ00-EZ19-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF

              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

           MOVE Q10-FORCED-FLAG        TO EZ00-EZ19-FORCED-FLAG
           MOVE 'Q10'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ19'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3370-GET-Q10 - READ THE Q10 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3370-GET-Q10.

           FOR FIRST 1 Q10-PS01-DVW
           WHERE (Q10-KEY-Q10 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q10'              TO CALL-ZAX33-TABLE
               MOVE '3370 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q10-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q10-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3380-PGA-NHT-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR NHT PROCESSING. *
      *****************************************************************

       3380-PGA-NHT-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3390-GET-Q15

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q15-PROD-DESC-2 > SPACES
              MOVE Q15-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'DT1'
                 MOVE 'M'              TO EZ00-EZ24-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'DT2'
                    MOVE 'Y'           TO EZ00-EZ24-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF

              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

           MOVE Q15-FORCED-FLAG        TO EZ00-EZ24-FORCED-FLAG
           MOVE 'Q15'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ24'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3390-GET-Q15 - READ THE Q15 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3390-GET-Q15.

           FOR FIRST 1 Q15-PS01-DVW
           WHERE (Q15-KEY-Q15 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q15'              TO CALL-ZAX33-TABLE
               MOVE '3390 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q15-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q15-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3400-PGA-FDA-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR FDA PROCESSING. *
      *****************************************************************

       3400-PGA-FDA-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3410-GET-Q16

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q16-PROD-DESC-2 > SPACES
              MOVE Q16-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'FD1' OR 'FD3'
                 MOVE TRF-VL-PGA (WS-PGA-SUB)
                                       TO EZ00-EZ28-TRF-PGA-CODE
                 MOVE 'M'              TO EZ00-EZ28-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'FD2' OR 'FD4'
                    MOVE 'Y'           TO EZ00-EZ28-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF

              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

171010     DO 4100-CK-FOR-PGA-NOTES

           MOVE Q16-FORCED-FLAG        TO EZ00-EZ28-FORCED-FLAG
           MOVE 'Q16'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
17009      MOVE 'Y'                    TO EZ00-PS01-PROTECT-DESC
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ28'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3410-GET-Q16 - READ THE Q16 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3410-GET-Q16.

           FOR FIRST 1 Q16-PS01-DVW
           WHERE (Q16-KEY-Q16 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q16'              TO CALL-ZAX33-TABLE
               MOVE '3410 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q16-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q16-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3420-PGA-DTC-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR DTC PROCESSING. *
      *****************************************************************

       3420-PGA-DTC-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3430-GET-Q19

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q19-PROD-DESC-2 > SPACES
              MOVE Q19-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

      *    LOOP UNTIL WS-PGA-SUB > 20
      *       IF TRF-VL-PGA (WS-PGA-SUB) = 'FD1'
      *          MOVE 'M'              TO EZ00-EZ28-PGA-REQUIRED-FLAG
      *       ELSE
      *          IF TRF-VL-PGA (WS-PGA-SUB) = 'FD2'
      *             MOVE 'Y'           TO EZ00-EZ28-PGA-REQUIRED-FLAG
      *          ENDIF
      *       ENDIF
      *       ADD 1                    TO WS-PGA-SUB
      *    ENDLOOP

           MOVE Q19-FORCED-FLAG        TO EZ00-EZ11-FORCED-FLAG
           MOVE 'Q19'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ11'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3430-GET-Q19 - READ THE Q19 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3430-GET-Q19.

           FOR FIRST 1 Q19-PS01-DVW
           WHERE (Q19-KEY-Q19 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q19'              TO CALL-ZAX33-TABLE
               MOVE '3430 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q19-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q19-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3440-PGA-TTB-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR TTB PROCESSING. *
      *****************************************************************

       3440-PGA-TTB-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3450-GET-Q20

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q20-PROD-DESC-2 > SPACES
              MOVE Q20-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

17157 * UNCOMMENTING BELOW LOOP
           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'TB1' OR 'TB3'
                 MOVE 'M'              TO EZ00-EZ29-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'TB2'
                    MOVE 'Y'           TO EZ00-EZ29-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF
17157         IF TRF-VL-PGA (WS-PGA-SUB) = 'TB3'
17157            MOVE 'TB3'            TO EZ00-EZ29-TARIFF-CD
17157         ENDIF
              ADD 1                    TO WS-PGA-SUB
           ENDLOOP


           MOVE Q20-FORCED-FLAG        TO EZ00-EZ29-FORCED-FLAG
           MOVE 'Q20'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ29'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3450-GET-Q20 - READ THE Q20 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3450-GET-Q20.

           FOR FIRST 1 Q20-PS01-DVW
           WHERE (Q20-KEY-Q20 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q20'              TO CALL-ZAX33-TABLE
               MOVE '3450 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q20-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q20-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3460-PGA-APH-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR APH PROCESSING. *
      *****************************************************************

       3460-PGA-APH-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3470-GET-Q21

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q21-PROD-DESC-2 > SPACES
              MOVE Q21-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'AQ1'
                 MOVE 'M'              TO EZ00-EZ34-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'AQ2'
                    MOVE 'Y'           TO EZ00-EZ34-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF
24058         IF TRF-VL-PGA (WS-PGA-SUB) = 'AQX'
24058            MOVE 'AQX'            TO EZ00-EZ34-TRF-PGA-CODE
24058         ENDIF
              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

           MOVE Q21-FORCED-FLAG        TO EZ00-EZ34-FORCED-FLAG
           MOVE 'Q21'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ34'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3470-GET-Q21 - READ THE Q21 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3470-GET-Q21.

           FOR FIRST 1 Q21-PS01-DVW
180108     WHERE (Q21-KEY-APHIS-CORE = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q21'              TO CALL-ZAX33-TABLE
               MOVE '3470 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q21-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q21-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3480-PGA-NMF-370-PROCESSING  - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR NMF PROCESSING. *
      *****************************************************************

       3480-PGA-NMF-370-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3490-GET-Q29

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q29-PROD-DESC-2 > SPACES
              MOVE Q29-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'NM1'
                 MOVE 'M'              TO EZ00-EZ49-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'NM2'
                    MOVE 'Y'           TO EZ00-EZ49-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF
              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

           MOVE Q29-FORCED-FLAG        TO EZ00-EZ49-FORCED-FLAG
           MOVE 'Q29'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ49'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3490-GET-Q29 - READ THE Q29 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3490-GET-Q29.

           FOR FIRST 1 Q29-PS01-DVW
           WHERE (Q29-KEY-Q29 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q29'              TO CALL-ZAX33-TABLE
               MOVE '3490 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q29-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q29-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3500-PGA-NMF-HMS-PROCESSING  - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR NMF PROCESSING. *
      *****************************************************************

       3500-PGA-NMF-HMS-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3510-GET-Q30

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q30-PROD-DESC-2 > SPACES
              MOVE Q30-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'NM5'
                 MOVE 'M'              TO EZ00-EZ50-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'NM6'
                    MOVE 'Y'           TO EZ00-EZ50-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF
              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

           MOVE Q30-FORCED-FLAG        TO EZ00-EZ50-FORCED-FLAG
           MOVE 'Q30'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ50'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3510-GET-Q30 - READ THE Q30 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3510-GET-Q30.

           FOR FIRST 1 Q30-PS01-DVW
           WHERE (Q30-KEY-Q30 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q30'              TO CALL-ZAX33-TABLE
               MOVE '3510 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q30-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q30-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3520-PGA-NMF-AMR-PROCESSING  - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR NMF PROCESSING. *
      *****************************************************************

       3520-PGA-NMF-AMR-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3530-GET-Q31

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q31-PROD-DESC-2 > SPACES
              MOVE Q31-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'NM3'
                 MOVE 'M'              TO EZ00-EZ51-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'NM4'
                    MOVE 'Y'           TO EZ00-EZ51-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF
              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

           MOVE Q31-FORCED-FLAG        TO EZ00-EZ51-FORCED-FLAG
           MOVE 'Q31'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ51'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3530-GET-Q31 - READ THE Q31 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3530-GET-Q31.

           FOR FIRST 1 Q31-PS01-DVW
           WHERE (Q31-KEY-Q31 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q31'              TO CALL-ZAX33-TABLE
               MOVE '3530 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q31-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q31-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3540-PGA-AMS-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR AMS PROCESSING. *
      *****************************************************************

       3540-PGA-AMS-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3550-GET-Q32

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q32-PROD-DESC-2 > SPACES
              MOVE Q32-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'AM1'
                 MOVE 'M'              TO EZ00-EZ30-PGA-REQUIRED-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'AM2' OR 'AM4'
                    MOVE 'Y'           TO EZ00-EZ30-PGA-REQUIRED-FLAG
                 ENDIF
              ENDIF
              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

           MOVE Q32-FORCED-FLAG        TO EZ00-EZ30-FORCED-FLAG
           MOVE 'Q32'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ30'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3550-GET-Q32 - READ THE Q32 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3550-GET-Q32.

           FOR FIRST 1 Q32-PS01-DVW
           WHERE (Q32-KEY-Q32 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q32'              TO CALL-ZAX33-TABLE
               MOVE '3550 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q32-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q32-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


21225 *****************************************************************
21225 *3555-PGA-AMS-NOP-PROCESSING  - PREPARE AND EXECUTE A TRANSFER  *
21225 *                               OF CONTROL TO THE 'EZ' SERIES   *
21225 *                               OF PROGRAMS FOR AMS PROCESSING. *
21225 *****************************************************************
21225
21225  3555-PGA-AMS-NOP-PROCESSING.
21225
21225      DO 7200-DELETE-EZ00-QUEUE
21225
21225      MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
21225                                  TO PS00-PROCESS-KEY
21225                                     WS-PROCESS-KEY
21225
21225      DO 2915-GET-CIT
21225      DO 2920-GET-CIL
21225      DO 2940-CIT-TARIFF-DESC
21225      DO 2950-GET-CPR
21225
21225      INITIALIZE EZ00-QUEUE-DATA
21225
21225      MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
21225      MOVE 'N'                    TO EZ00-SIGNOFF-SW
21225
21225 *****************************************************************
21225 * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
21225 *                       WILL BE DELETED AND REBUILT, AND THE USER
21225 *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
21225 *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
21225 *                       THE 'EZ' SERIES OF PROGRAMS.
21225 * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
21225 *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
21225 *                       THAT IS AVAILABLE.
21225 *****************************************************************
21225
21225      IF PS00-MODE-INDICATOR = 'E'
21225          MOVE 'E'                TO EZ00-MODE
21225          MOVE '2'                TO EZ00-XCTL-JOB-FLOW
21225                                     EZ00-RETURN-JOB-FLOW
21225                                     EZ00-ESCAPE-JOB-FLOW
21225          MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
21225          MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
21225          MOVE CIL-VERSION-CONTROL-CPR
21225                                  TO EZ00-PDB-PROD-VER
21225          MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
21225          MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
21225      ELSE
21225          MOVE 'D'                TO EZ00-MODE
21225          MOVE '3'                TO EZ00-XCTL-JOB-FLOW
21225                                     EZ00-RETURN-JOB-FLOW
21225                                     EZ00-ESCAPE-JOB-FLOW
21225      ENDIF
21225
21225      MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
21225      IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
21225         DO 2970-GET-TCW
21225         IF A-RECORD-IS-FOUND
21225             MOVE CALL-ZAX91-INV-SEQ
21225                                  TO EZ00-INV-SEQ-NO
21225         ELSE
21225             MOVE ZEROES          TO EZ00-INV-SEQ-NO
21225         ENDIF
21225      ELSE
21225         MOVE PSMP-PS01-INV-ID (WS-SUB)
21225                                  TO EZ00-INV-SEQ-NO
21225      ENDIF
21225      MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
21225                                  TO EZ00-PARENT-TABLE-KEY
21225
21225      DO 3556-GET-Q46
21225
21225      MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
21225                                  TO EZ00-KEY-TAR
21225      MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
21225                                  TO EZ00-TARIFF-LINES
21225      MOVE PSMP-PS01-INV-ID (WS-SUB)
21225                                  TO EZ00-INV-ID
21225
21225      IF Q46-PROD-DESC-2 > SPACES
21225         MOVE Q46-PROD-DESC-2     TO EZ00-PROD-DESC-2
21225      ELSE
21225         MOVE CIL-PROD-ID         TO EZ00-PROD-ID
21225         MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
21225      ENDIF
21225
21225      MOVE 1                      TO WS-PGA-SUB
21225
21225      LOOP UNTIL WS-PGA-SUB > 20
21225         IF TRF-VL-PGA (WS-PGA-SUB) = 'AM7'
21225            MOVE 'M'              TO EZ00-EZ80-PGA-REQUIRED-FLAG
21225         ELSE
21225            IF TRF-VL-PGA (WS-PGA-SUB) = 'AM8'
21225               MOVE 'Y'           TO EZ00-EZ80-PGA-REQUIRED-FLAG
21225            ENDIF
21225         ENDIF
21225         ADD 1                    TO WS-PGA-SUB
21225      ENDLOOP
21225
21225      MOVE Q46-FORCED-FLAG        TO EZ00-EZ80-FORCED-FLAG
21225      MOVE 'Q46'                  TO EZ00-PARENT-TABLE-CD
21225      MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
21225      MOVE 'Y'                    TO EZ00-PS01-NO-MORE
21225      MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
21225                                     EZ00-ESCAPE-TRANS-ID
21225                                     EZ00-XCTL-PROG-ID
21225
21225      DO 7225-WRITE-EZ00-QUEUE
21225
21225      MOVE 'EZ80'                 TO WS-XCTL-TRAN
21225      MOVE '0'                    TO TCTUA-JOB-FLOW
21225
21225      DO 8500-XCTL-TO-NEXT-PGM


21225 ****************************************************************
21225 * 3556-GET-Q46 - READ THE Q46 TABLE BY THE PROCESS KEY LOADED  *
21225 *                ON THE PSMP QUEUE.                            *
21225 ****************************************************************
21225
21225  3556-GET-Q46.
21225
21225      FOR FIRST 1 Q46-PS01-DVW
21225      WHERE (Q46-KEY-NOP = WS-PROCESS-KEY)
21225      WHEN NONE
21225      WHEN ERROR
21225          MOVE 'Q46'              TO CALL-ZAX33-TABLE
21225          MOVE '3556 FOR'         TO CALL-ZAX33-FUNCTION
21225          MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
21225          MOVE Q46-PS01-DVW-RA-STATUS-CODE
21225                                  TO CALL-ZAX33-P-RET-CODE
21225          MOVE Q46-PS01-DVW-RA-UPDATE
21225                                  TO CALL-ZAX33-S-RET-CODE
21225          DO 9900-FREE-SET
21225      ENDFOR


      *****************************************************************
      *3560-PGA-ATF-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR ATF PROCESSING. *
      *****************************************************************

       3560-PGA-ATF-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3570-GET-Q33

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q33-PROD-DESC-2 > SPACES
              MOVE Q33-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

200729     IF TRF-SPC(124)     EQUAL '1'
200729         MOVE 'Y'                TO EZ00-EZ48-PGA-ATF-REQ-FLAG
200729                                    EZ00-EZ48-TIC-124-ON
200729     ENDIF
200729     IF TRF-SPC(125)     EQUAL '1'
200729         MOVE 'Y'                TO EZ00-EZ48-TIC-125-ON
200729     ENDIF
200729*    IF TRF-SPC(125)     EQUAL '1' OR
200729*       (TRF-SPC(124) NOT EQUAL '1' AND
200729*        TRF-SPC(125) NOT EQUAL '1')
200729*        MOVE 'Z'                TO EZ00-EZ48-PGA-ATF-REQ-FLAG
200729*    ENDIF


           MOVE Q33-FORCED-FLAG        TO EZ00-EZ48-FORCED-FLAG
           MOVE 'Q33'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ48'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


      ****************************************************************
      * 3570-GET-Q33 - READ THE Q33 TABLE BY THE PROCESS KEY LOADED  *
      *                ON THE PSMP QUEUE.                            *
      ****************************************************************

       3570-GET-Q33.

           FOR FIRST 1 Q33-PS01-DVW
           WHERE (Q33-KEY-Q33 = WS-PROCESS-KEY)
           WHEN NONE
           WHEN ERROR
               MOVE 'Q33'              TO CALL-ZAX33-TABLE
               MOVE '3570 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
               MOVE Q33-PS01-DVW-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE Q33-PS01-DVW-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      *****************************************************************
      *3580-PGA-TSC-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
      *                               OF CONTROL TO THE 'EZ' SERIES   *
      *                               OF PROGRAMS FOR TSC PROCESSING. *
      *****************************************************************

       3580-PGA-TSC-PROCESSING.

           DO 7200-DELETE-EZ00-QUEUE

           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO PS00-PROCESS-KEY
                                          WS-PROCESS-KEY

           DO 2915-GET-CIT
           DO 2920-GET-CIL
           DO 2940-CIT-TARIFF-DESC
           DO 2950-GET-CPR

           INITIALIZE EZ00-QUEUE-DATA

           MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
           MOVE 'N'                    TO EZ00-SIGNOFF-SW

      *****************************************************************
      * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
      *                       WILL BE DELETED AND REBUILT, AND THE USER
      *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
      *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
      *                       THE 'EZ' SERIES OF PROGRAMS.
      * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
      *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
      *                       THAT IS AVAILABLE.
      *****************************************************************

           IF PS00-MODE-INDICATOR = 'E'
               MOVE 'E'                TO EZ00-MODE
               MOVE '2'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
               MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
               MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
               MOVE CIL-VERSION-CONTROL-CPR
                                       TO EZ00-PDB-PROD-VER
               MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
               MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
           ELSE
               MOVE 'D'                TO EZ00-MODE
               MOVE '3'                TO EZ00-XCTL-JOB-FLOW
                                          EZ00-RETURN-JOB-FLOW
                                          EZ00-ESCAPE-JOB-FLOW
           ENDIF

           MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
           IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
              DO 2970-GET-TCW
              IF A-RECORD-IS-FOUND
                  MOVE CALL-ZAX91-INV-SEQ
                                       TO EZ00-INV-SEQ-NO
              ELSE
                  MOVE ZEROES          TO EZ00-INV-SEQ-NO
              ENDIF
           ELSE
              MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-SEQ-NO
           ENDIF
           MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO EZ00-PARENT-TABLE-KEY

           DO 3250-GET-Q07

           MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
                                       TO EZ00-KEY-TAR
           MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
                                       TO EZ00-TARIFF-LINES
           MOVE PSMP-PS01-INV-ID (WS-SUB)
                                       TO EZ00-INV-ID

           IF Q07-PROD-DESC-2 > SPACES
              MOVE Q07-PROD-DESC-2     TO EZ00-PROD-DESC-2
           ELSE
              MOVE CIL-PROD-ID         TO EZ00-PROD-ID
              MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
           ENDIF

           MOVE 1                      TO WS-PGA-SUB

           LOOP UNTIL WS-PGA-SUB > 20
              IF TRF-VL-PGA (WS-PGA-SUB) = 'EP7'
170602           MOVE TRF-VL-PGA (WS-PGA-SUB)
170602                                 TO EZ00-EZ21-TRF-PGA-CODE
                 MOVE 'M'              TO EZ00-EZ21-PGA-REQUIRED-FLAG
170602                                    EZ00-EZ21-PGA-TSC-REQ-FLAG
              ELSE
                 IF TRF-VL-PGA (WS-PGA-SUB) = 'EP8'
170602              MOVE TRF-VL-PGA (WS-PGA-SUB)
170602                                 TO EZ00-EZ21-TRF-PGA-CODE
                    MOVE 'Y'           TO EZ00-EZ21-PGA-REQUIRED-FLAG
170602                                    EZ00-EZ21-PGA-TSC-REQ-FLAG
                 ENDIF
              ENDIF
              ADD 1                    TO WS-PGA-SUB
           ENDLOOP

170602     IF EZ00-EZ21-PGA-REQUIRED-FLAG > SPACES
170602     ELSE
170602        IF TRF-SPC(114)     EQUAL '1'
170602           MOVE 'Y'              TO EZ00-EZ21-PGA-TSC-REQ-FLAG
170602                                    EZ00-EZ21-TIC-114-ON
170602        ENDIF
170602        IF TRF-SPC(115)     EQUAL '1'
170602           MOVE 'Z'              TO EZ00-EZ21-PGA-TSC-REQ-FLAG
170602                                    EZ00-EZ21-TIC-115-ON
170602        ENDIF
170602     ENDIF

           MOVE Q07-FORCED-FLAG        TO EZ00-EZ21-FORCED-FLAG
170602     MOVE 'TSC'                  TO EZ00-EZ21-PROGRAM-CODE
170602                                    EZ00-PROGRAM-CD
           MOVE 'Q07'                  TO EZ00-PARENT-TABLE-CD
           MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
           MOVE 'Y'                    TO EZ00-PS01-NO-MORE
           MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
                                          EZ00-ESCAPE-TRANS-ID
                                          EZ00-XCTL-PROG-ID

           DO 7225-WRITE-EZ00-QUEUE

           MOVE 'EZ21'                 TO WS-XCTL-TRAN
           MOVE '0'                    TO TCTUA-JOB-FLOW

           DO 8500-XCTL-TO-NEXT-PGM


17187 *****************************************************************
17187 *3590-PGA-OMC-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
17187 *                               OF CONTROL TO THE 'EZ' SERIES   *
17187 *                               OF PROGRAMS FOR OMC PROCESSING. *
17187 *****************************************************************
17187
17187  3590-PGA-OMC-PROCESSING.
17187
17187      DO 7200-DELETE-EZ00-QUEUE
17187
17187      MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
17187                                  TO PS00-PROCESS-KEY
17187                                     WS-PROCESS-KEY
17187
17187      DO 2915-GET-CIT
17187      DO 2920-GET-CIL
17187      DO 2940-CIT-TARIFF-DESC
17187      DO 2950-GET-CPR
17187
17187      INITIALIZE EZ00-QUEUE-DATA
17187
17187      MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
17187      MOVE 'N'                    TO EZ00-SIGNOFF-SW
17187
17187 *****************************************************************
17187 * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
17187 *                       WILL BE DELETED AND REBUILT, AND THE USER
17187 *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
17187 *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
17187 *                       THE 'EZ' SERIES OF PROGRAMS.
17187 * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
17187 *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
17187 *                       THAT IS AVAILABLE.
17187 *****************************************************************
17187
17187      IF PS00-MODE-INDICATOR = 'E'
17187          MOVE 'E'                TO EZ00-MODE
17187          MOVE '2'                TO EZ00-XCTL-JOB-FLOW
17187                                     EZ00-RETURN-JOB-FLOW
17187                                     EZ00-ESCAPE-JOB-FLOW
17187          MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
17187          MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
17187          MOVE CIL-VERSION-CONTROL-CPR
17187                                  TO EZ00-PDB-PROD-VER
17187          MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
17187          MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
17187      ELSE
17187          MOVE 'D'                TO EZ00-MODE
17187          MOVE '3'                TO EZ00-XCTL-JOB-FLOW
17187                                     EZ00-RETURN-JOB-FLOW
17187                                     EZ00-ESCAPE-JOB-FLOW
17187      ENDIF
17187
17187      MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
17187      IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
17187         DO 2970-GET-TCW
17187         IF A-RECORD-IS-FOUND
17187             MOVE CALL-ZAX91-INV-SEQ
17187                                  TO EZ00-INV-SEQ-NO
17187         ELSE
17187             MOVE ZEROES          TO EZ00-INV-SEQ-NO
17187         ENDIF
17187      ELSE
17187         MOVE PSMP-PS01-INV-ID (WS-SUB)
17187                                  TO EZ00-INV-SEQ-NO
17187      ENDIF
17187      MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
17187                                  TO EZ00-PARENT-TABLE-KEY
17187
17187      DO 3595-GET-Q39
17187
17187      MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
17187                                  TO EZ00-KEY-TAR
17187      MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
17187                                  TO EZ00-TARIFF-LINES
17187      MOVE PSMP-PS01-INV-ID (WS-SUB)
17187                                  TO EZ00-INV-ID
17187
17187      IF Q39-PROD-DESC-2 > SPACES
17187         MOVE Q39-PROD-DESC-2     TO EZ00-PROD-DESC-2
17187      ELSE
17187         MOVE CIL-PROD-ID         TO EZ00-PROD-ID
17187         MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
17187      ENDIF
17187
17187      MOVE 1                      TO WS-PGA-SUB
17187
17187      LOOP UNTIL WS-PGA-SUB > 20
17187         IF TRF-VL-PGA (WS-PGA-SUB) = 'OM1'
17187            MOVE 'M'              TO EZ00-EZ57-PGA-REQUIRED-FLAG
17187         ELSE
17187            IF TRF-VL-PGA (WS-PGA-SUB) = 'OM2'
17187               MOVE 'Y'           TO EZ00-EZ57-PGA-REQUIRED-FLAG
17187            ENDIF
17187         ENDIF
17187         ADD 1                    TO WS-PGA-SUB
17187      ENDLOOP
17187
17187      MOVE Q39-FORCED-FLAG        TO EZ00-EZ57-FORCED-FLAG
17187      MOVE 'Q39'                  TO EZ00-PARENT-TABLE-CD
17187      MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
17187      MOVE 'Y'                    TO EZ00-PS01-NO-MORE
17187      MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
17187                                     EZ00-ESCAPE-TRANS-ID
17187                                     EZ00-XCTL-PROG-ID
17187
17187      DO 7225-WRITE-EZ00-QUEUE
17187
17187      MOVE 'EZ57'                 TO WS-XCTL-TRAN
17187      MOVE '0'                    TO TCTUA-JOB-FLOW
17187
17187      DO 8500-XCTL-TO-NEXT-PGM


17187 ****************************************************************
17187 * 3595-GET-Q39 - READ THE Q39 TABLE BY THE PROCESS KEY LOADED  *
17187 *                ON THE PSMP QUEUE.                            *
17187 ****************************************************************
17187  3595-GET-Q39.
17187
17187      FOR FIRST 1 Q39-PS01-DVW
17187      WHERE (Q39-KEY-OMC = WS-PROCESS-KEY)
17187      WHEN NONE
17187      WHEN ERROR
17187          MOVE 'Q39'              TO CALL-ZAX33-TABLE
17187          MOVE '3595 FOR'         TO CALL-ZAX33-FUNCTION
17187          MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
17187          MOVE Q39-PS01-DVW-RA-STATUS-CODE
17187                                  TO CALL-ZAX33-P-RET-CODE
17187          MOVE Q39-PS01-DVW-RA-UPDATE
17187                                  TO CALL-ZAX33-S-RET-CODE
17187          DO 9900-FREE-SET
17187      ENDFOR


17187 *****************************************************************
17187 *3600-PGA-DEA-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
17187 *                               OF CONTROL TO THE 'EZ' SERIES   *
17187 *                               OF PROGRAMS FOR DEA PROCESSING. *
17187 *****************************************************************
17187
17187  3600-PGA-DEA-PROCESSING.
17187
17187      DO 7200-DELETE-EZ00-QUEUE
17187
17187      MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
17187                                  TO PS00-PROCESS-KEY
17187                                     WS-PROCESS-KEY
17187
17187      DO 2915-GET-CIT
17187      DO 2920-GET-CIL
17187      DO 2940-CIT-TARIFF-DESC
17187      DO 2950-GET-CPR
17187
17187      INITIALIZE EZ00-QUEUE-DATA
17187
17187      MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
17187      MOVE 'N'                    TO EZ00-SIGNOFF-SW
17187
17187 *****************************************************************
17187 * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
17187 *                       WILL BE DELETED AND REBUILT, AND THE USER
17187 *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
17187 *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
17187 *                       THE 'EZ' SERIES OF PROGRAMS.
17187 * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
17187 *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
17187 *                       THAT IS AVAILABLE.
17187 *****************************************************************
17187
17187      IF PS00-MODE-INDICATOR = 'E'
17187          MOVE 'E'                TO EZ00-MODE
17187          MOVE '2'                TO EZ00-XCTL-JOB-FLOW
17187                                     EZ00-RETURN-JOB-FLOW
17187                                     EZ00-ESCAPE-JOB-FLOW
17187          MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
17187          MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
17187          MOVE CIL-VERSION-CONTROL-CPR
17187                                  TO EZ00-PDB-PROD-VER
17187          MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
17187          MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
17187      ELSE
17187          MOVE 'D'                TO EZ00-MODE
17187          MOVE '3'                TO EZ00-XCTL-JOB-FLOW
17187                                     EZ00-RETURN-JOB-FLOW
17187                                     EZ00-ESCAPE-JOB-FLOW
17187      ENDIF
17187
17187      MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
17187      IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
17187         DO 2970-GET-TCW
17187         IF A-RECORD-IS-FOUND
17187             MOVE CALL-ZAX91-INV-SEQ
17187                                  TO EZ00-INV-SEQ-NO
17187         ELSE
17187             MOVE ZEROES          TO EZ00-INV-SEQ-NO
17187         ENDIF
17187      ELSE
17187         MOVE PSMP-PS01-INV-ID (WS-SUB)
17187                                  TO EZ00-INV-SEQ-NO
17187      ENDIF
17187      MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
17187                                  TO EZ00-PARENT-TABLE-KEY
17187
17187      DO 3610-GET-Q37
17187
17187      MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
17187                                  TO EZ00-KEY-TAR
17187      MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
17187                                  TO EZ00-TARIFF-LINES
17187      MOVE PSMP-PS01-INV-ID (WS-SUB)
17187                                  TO EZ00-INV-ID
17187
17187      IF Q37-PROD-DESC-2 > SPACES
17187         MOVE Q37-PROD-DESC-2     TO EZ00-PROD-DESC-2
17187      ELSE
17187         MOVE CIL-PROD-ID         TO EZ00-PROD-ID
17187         MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
17187      ENDIF
17187
17187      MOVE 1                      TO WS-PGA-SUB
17187
17187      LOOP UNTIL WS-PGA-SUB > 20
17187         IF TRF-VL-PGA (WS-PGA-SUB) = 'DE1'
17187            MOVE 'M'              TO EZ00-EZ73-PGA-REQUIRED-FLAG
17187         ENDIF
17187         ADD 1                    TO WS-PGA-SUB
17187      ENDLOOP
17187
17187      MOVE Q37-FORCED-FLAG        TO EZ00-EZ73-FORCED-FLAG
17187      MOVE 'Q37'                  TO EZ00-PARENT-TABLE-CD
17187      MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
17187      MOVE 'Y'                    TO EZ00-PS01-NO-MORE
17187      MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
17187                                     EZ00-ESCAPE-TRANS-ID
17187                                     EZ00-XCTL-PROG-ID
17187
17187      DO 7225-WRITE-EZ00-QUEUE
17187
17187      MOVE 'EZ73'                 TO WS-XCTL-TRAN
17187      MOVE '0'                    TO TCTUA-JOB-FLOW
17187
17187      DO 8500-XCTL-TO-NEXT-PGM


17187 ****************************************************************
17187 * 3610-GET-Q37 - READ THE Q37 TABLE BY THE PROCESS KEY LOADED  *
17187 *                ON THE PSMP QUEUE.                            *
17187 ****************************************************************
17187  3610-GET-Q37.
17187
17187      FOR FIRST 1 Q37-PS01-DVW
17187      WHERE (Q37-KEY-DEA = WS-PROCESS-KEY)
17187      WHEN NONE
17187      WHEN ERROR
17187          MOVE 'Q37'              TO CALL-ZAX33-TABLE
17187          MOVE '3610 FOR'         TO CALL-ZAX33-FUNCTION
17187          MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
17187          MOVE Q37-PS01-DVW-RA-STATUS-CODE
17187                                  TO CALL-ZAX33-P-RET-CODE
17187          MOVE Q37-PS01-DVW-RA-UPDATE
17187                                  TO CALL-ZAX33-S-RET-CODE
17187          DO 9900-FREE-SET
17187      ENDFOR


170828*****************************************************************
170828*3620-PGA-NMF-SIM-PROCESSING  - PREPARE AND EXECUTE A TRANSFER  *
170828*                               OF CONTROL TO THE 'EZ' SERIES   *
170828*                               OF PROGRAMS FOR DEA PROCESSING. *
170828*****************************************************************

170828 3620-PGA-NMF-SIM-PROCESSING.
170828
170828     DO 7200-DELETE-EZ00-QUEUE
170828
170828     MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
170828                                 TO PS00-PROCESS-KEY
170828                                    WS-PROCESS-KEY
170828
170828     DO 2915-GET-CIT
170828     DO 2920-GET-CIL
170828     DO 2940-CIT-TARIFF-DESC
170828     DO 2950-GET-CPR
170828
170828     INITIALIZE EZ00-QUEUE-DATA
170828
170828     MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
170828     MOVE 'N'                    TO EZ00-SIGNOFF-SW
170828
170828*****************************************************************
170828* RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
170828*                       WILL BE DELETED AND REBUILT, AND THE USER
170828*                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
170828*                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
170828*                       THE 'EZ' SERIES OF PROGRAMS.
170828* RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
170828*                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
170828*                       THAT IS AVAILABLE.
170828*****************************************************************
170828
170828     IF PS00-MODE-INDICATOR = 'E'
170828         MOVE 'E'                TO EZ00-MODE
170828         MOVE '2'                TO EZ00-XCTL-JOB-FLOW
170828                                    EZ00-RETURN-JOB-FLOW
170828                                    EZ00-ESCAPE-JOB-FLOW
170828         MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
170828         MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
170828         MOVE CIL-VERSION-CONTROL-CPR
170828                                 TO EZ00-PDB-PROD-VER
170828         MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
170828         MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
170828     ELSE
170828         MOVE 'D'                TO EZ00-MODE
170828         MOVE '3'                TO EZ00-XCTL-JOB-FLOW
170828                                    EZ00-RETURN-JOB-FLOW
170828                                    EZ00-ESCAPE-JOB-FLOW
170828     ENDIF
170828
170828     MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
170828     IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
170828        DO 2970-GET-TCW
170828        IF A-RECORD-IS-FOUND
170828            MOVE CALL-ZAX91-INV-SEQ
170828                                 TO EZ00-INV-SEQ-NO
170828        ELSE
170828            MOVE ZEROES          TO EZ00-INV-SEQ-NO
170828        ENDIF
170828     ELSE
170828        MOVE PSMP-PS01-INV-ID (WS-SUB)
170828                                 TO EZ00-INV-SEQ-NO
170828     ENDIF
170828     MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
170828                                 TO EZ00-PARENT-TABLE-KEY
170828
170828     DO 3630-GET-Q45
170828
170828     MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
170828                                 TO EZ00-KEY-TAR
170828     MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
170828                                 TO EZ00-TARIFF-LINES
170828     MOVE PSMP-PS01-INV-ID (WS-SUB)
170828                                 TO EZ00-INV-ID
170828
170828     IF Q45-PROD-DESC-2 > SPACES
170828        MOVE Q45-PROD-DESC-2     TO EZ00-PROD-DESC-2
170828     ELSE
170828        MOVE CIL-PROD-ID         TO EZ00-PROD-ID
170828        MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
170828     ENDIF
170828
170828     MOVE 1                      TO WS-PGA-SUB
170828
170828     LOOP UNTIL WS-PGA-SUB > 20
170828        IF TRF-VL-PGA (WS-PGA-SUB) = 'NM7'
170828           MOVE 'M'              TO EZ00-EZ76-PGA-REQUIRED-FLAG
170828        ELSE
170828           IF TRF-VL-PGA (WS-PGA-SUB) = 'NM8'
170828              MOVE 'Y'           TO EZ00-EZ76-PGA-REQUIRED-FLAG
170828           ENDIF
170828        ENDIF
170828        ADD 1                    TO WS-PGA-SUB
170828     ENDLOOP
170828
170828     MOVE Q45-FORCED-FLAG        TO EZ00-EZ76-FORCED-FLAG
170828     MOVE 'Q45'                  TO EZ00-PARENT-TABLE-CD
170828     MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
170828     MOVE 'Y'                    TO EZ00-PS01-NO-MORE
170828     MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
170828                                    EZ00-ESCAPE-TRANS-ID
170828                                    EZ00-XCTL-PROG-ID
170828
170828     DO 7225-WRITE-EZ00-QUEUE
170828
170828     MOVE 'EZ76'                 TO WS-XCTL-TRAN
170828     MOVE '0'                    TO TCTUA-JOB-FLOW
170828
170828     DO 8500-XCTL-TO-NEXT-PGM


170828****************************************************************
170828* 3630-GET-Q45 - READ THE Q45 TABLE BY THE PROCESS KEY LOADED  *
170828*                ON THE PSMP QUEUE.                            *
170828****************************************************************
170828 3630-GET-Q45.

170828     FOR FIRST 1 Q45-PS01-DVW
170828     WHERE (Q45-KEY-SIM = WS-PROCESS-KEY)
170828     WHEN NONE
170828     WHEN ERROR
170828         MOVE 'Q45'              TO CALL-ZAX33-TABLE
170828         MOVE '3630 FOR'         TO CALL-ZAX33-FUNCTION
170828         MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
170828         MOVE Q45-PS01-DVW-RA-STATUS-CODE
170828                                 TO CALL-ZAX33-P-RET-CODE
170828         MOVE Q45-PS01-DVW-RA-UPDATE
170828                                 TO CALL-ZAX33-S-RET-CODE
170828         DO 9900-FREE-SET
170828     ENDFOR


180115*****************************************************************
180115*3640-PGA-FWS-PROCESSING      - PREPARE AND EXECUTE A TRANSFER  *
180115*                               OF CONTROL TO THE 'EZ' SERIES   *
180115*                               OF PROGRAMS FOR FWS PROCESSING. *
180115*****************************************************************
180115
180115 3640-PGA-FWS-PROCESSING.

180115     DO 7200-DELETE-EZ00-QUEUE

180115     MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
180115                                 TO PS00-PROCESS-KEY
180115                                    WS-PROCESS-KEY

180115     DO 2915-GET-CIT
180115     DO 2920-GET-CIL
180115     DO 2940-CIT-TARIFF-DESC
180115     DO 2950-GET-CPR
17187
180115     INITIALIZE EZ00-QUEUE-DATA

180115     MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
180115     MOVE 'N'                    TO EZ00-SIGNOFF-SW

180115*****************************************************************
180115* RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
180115*                       WILL BE DELETED AND REBUILT, AND THE USER
180115*                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
180115*                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
180115*                       THE 'EZ' SERIES OF PROGRAMS.
180115* RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
180115*                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
180115*                       THAT IS AVAILABLE.
180115*****************************************************************

180115     IF PS00-MODE-INDICATOR = 'E'
180115         MOVE 'E'                TO EZ00-MODE
180115         MOVE '2'                TO EZ00-XCTL-JOB-FLOW
180115                                    EZ00-RETURN-JOB-FLOW
180115                                    EZ00-ESCAPE-JOB-FLOW
180115         MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
180115         MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
180115         MOVE CIL-VERSION-CONTROL-CPR
180115                                 TO EZ00-PDB-PROD-VER
180115         MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
180115         MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
180115     ELSE
180115         MOVE 'D'                TO EZ00-MODE
180115         MOVE '3'                TO EZ00-XCTL-JOB-FLOW
180115                                    EZ00-RETURN-JOB-FLOW
180115                                    EZ00-ESCAPE-JOB-FLOW
180115     ENDIF

180115     MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
180115     IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
180115        DO 2970-GET-TCW
180115        IF A-RECORD-IS-FOUND
180115            MOVE CALL-ZAX91-INV-SEQ
180115                                 TO EZ00-INV-SEQ-NO
180115        ELSE
180115            MOVE ZEROES          TO EZ00-INV-SEQ-NO
180115        ENDIF
180115     ELSE
180115        MOVE PSMP-PS01-INV-ID (WS-SUB)
180115                                 TO EZ00-INV-SEQ-NO
180115     ENDIF
180115     MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
180115                                 TO EZ00-PARENT-TABLE-KEY

180115     DO 3650-GET-Q35

180115     MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
180115                                 TO EZ00-KEY-TAR
180115     MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
180115                                 TO EZ00-TARIFF-LINES
180115     MOVE PSMP-PS01-INV-ID (WS-SUB)
180115                                 TO EZ00-INV-ID

180115     IF Q35-PROD-DESC-2 > SPACES
180115        MOVE Q35-PROD-DESC-2     TO EZ00-PROD-DESC-2
180115     ELSE
180115        MOVE CIL-PROD-ID         TO EZ00-PROD-ID
180115        MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
180115     ENDIF

180115     MOVE 1                      TO WS-PGA-SUB

180115     LOOP UNTIL WS-PGA-SUB > 20
180115        IF TRF-VL-PGA (WS-PGA-SUB) = 'FW1' OR 'FW3'
180115           MOVE 'M'              TO EZ00-EZ65-PGA-REQUIRED-FLAG
180115        ELSE
180115           IF TRF-VL-PGA (WS-PGA-SUB) = 'FW2'
180115              MOVE 'Y'           TO EZ00-EZ76-PGA-REQUIRED-FLAG
180115           ENDIF
180115        ENDIF
180115        ADD 1                    TO WS-PGA-SUB
180115     ENDLOOP

180115     MOVE Q35-FORCED-FLAG        TO EZ00-EZ65-FORCED-FLAG
180115     MOVE 'Q35'                  TO EZ00-PARENT-TABLE-CD
180115     MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
180115     MOVE 'Y'                    TO EZ00-PS01-NO-MORE
180115     MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
180115                                    EZ00-ESCAPE-TRANS-ID
180115                                    EZ00-XCTL-PROG-ID

180115     DO 7225-WRITE-EZ00-QUEUE

180115     MOVE 'EZ65'                 TO WS-XCTL-TRAN
180115     MOVE '0'                    TO TCTUA-JOB-FLOW

180115     DO 8500-XCTL-TO-NEXT-PGM


180115****************************************************************
180115* 3650-GET-Q35 - READ THE Q35 TABLE BY THE PROCESS KEY LOADED  *
180115*                ON THE PSMP QUEUE.                            *
180115****************************************************************
180115 3650-GET-Q35.

180115     FOR FIRST 1 Q35-PS01-DVW
180115     WHERE (Q35-KEY-FWS = WS-PROCESS-KEY)
180115     WHEN NONE
180115     WHEN ERROR
180115         MOVE 'Q35'              TO CALL-ZAX33-TABLE
180115         MOVE '3650 FOR'         TO CALL-ZAX33-FUNCTION
180115         MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
180115         MOVE Q35-PS01-DVW-RA-STATUS-CODE
180115                                 TO CALL-ZAX33-P-RET-CODE
180115         MOVE Q35-PS01-DVW-RA-UPDATE
180115                                 TO CALL-ZAX33-S-RET-CODE
180115         DO 9900-FREE-SET
180115     ENDFOR


23117 *****************************************************************
23117 *3660-PGA-NMF-COA-PROCESSING  - PREPARE AND EXECUTE A TRANSFER  *
23117 *                               OF CONTROL TO THE 'EZ' SERIES   *
23117 *                               OF PROGRAMS FOR NMF PROCESSING. *
23117 *****************************************************************
23117
23117  3660-PGA-NMF-COA-PROCESSING.
23117
23117      DO 7200-DELETE-EZ00-QUEUE
23117
23117      MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
23117                                  TO PS00-PROCESS-KEY
23117                                     WS-PROCESS-KEY
23117
23117      DO 2915-GET-CIT
23117      DO 2920-GET-CIL
23117      DO 2940-CIT-TARIFF-DESC
23117      DO 2950-GET-CPR
23117
23117      INITIALIZE EZ00-QUEUE-DATA
23117
23117      MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
23117      MOVE 'N'                    TO EZ00-SIGNOFF-SW
23117
23117 *****************************************************************
23117 * RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
23117 *                       WILL BE DELETED AND REBUILT, AND THE USER
23117 *                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
23117 *                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
23117 *                       THE 'EZ' SERIES OF PROGRAMS.
23117 * RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
23117 *                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
23117 *                       THAT IS AVAILABLE.
23117 *****************************************************************
23117
23117      IF PS00-MODE-INDICATOR = 'E'
23117          MOVE 'E'                TO EZ00-MODE
23117          MOVE '2'                TO EZ00-XCTL-JOB-FLOW
23117                                     EZ00-RETURN-JOB-FLOW
23117                                     EZ00-ESCAPE-JOB-FLOW
23117          MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
23117          MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
23117          MOVE CIL-VERSION-CONTROL-CPR
23117                                  TO EZ00-PDB-PROD-VER
23117          MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
23117          MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
23117      ELSE
23117          MOVE 'D'                TO EZ00-MODE
23117          MOVE '3'                TO EZ00-XCTL-JOB-FLOW
23117                                     EZ00-RETURN-JOB-FLOW
23117                                     EZ00-ESCAPE-JOB-FLOW
23117      ENDIF
23117
23117      MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
23117      IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
23117         DO 2970-GET-TCW
23117         IF A-RECORD-IS-FOUND
23117             MOVE CALL-ZAX91-INV-SEQ
23117                                  TO EZ00-INV-SEQ-NO
23117         ELSE
23117             MOVE ZEROES          TO EZ00-INV-SEQ-NO
23117         ENDIF
23117      ELSE
23117         MOVE PSMP-PS01-INV-ID (WS-SUB)
23117                                  TO EZ00-INV-SEQ-NO
23117      ENDIF
23117      MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
23117                                  TO EZ00-PARENT-TABLE-KEY
23117
23117      DO 3661-GET-Q47
23117
23117      MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
23117                                  TO EZ00-KEY-TAR
23117      MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
23117                                  TO EZ00-TARIFF-LINES
23117      MOVE PSMP-PS01-INV-ID (WS-SUB)
23117                                  TO EZ00-INV-ID
23117
23117      IF Q47-PROD-DESC-2 > SPACES
23117         MOVE Q47-PROD-DESC-2     TO EZ00-PROD-DESC-2
23117      ELSE
23117         MOVE CIL-PROD-ID         TO EZ00-PROD-ID
23117         MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
23117      ENDIF
23117
23117      MOVE 1                      TO WS-PGA-SUB
23117
23117      LOOP UNTIL WS-PGA-SUB > 20
23117         IF TRF-VL-PGA (WS-PGA-SUB) = 'AM7'
23117            MOVE 'M'              TO EZ00-EZ85-PGA-REQUIRED-FLAG
23117         ELSE
23117            IF TRF-VL-PGA (WS-PGA-SUB) = 'AM8'
23117               MOVE 'Y'           TO EZ00-EZ85-PGA-REQUIRED-FLAG
23117            ENDIF
23117         ENDIF
23117         ADD 1                    TO WS-PGA-SUB
23117      ENDLOOP
23117
23117      MOVE Q47-FORCED-FLAG        TO EZ00-EZ85-FORCED-FLAG
23117      MOVE 'Q47'                  TO EZ00-PARENT-TABLE-CD
23117      MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
23117      MOVE 'Y'                    TO EZ00-PS01-NO-MORE
23117      MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
23117                                     EZ00-ESCAPE-TRANS-ID
23117                                     EZ00-XCTL-PROG-ID
23117
23117      DO 7225-WRITE-EZ00-QUEUE
23117
23117      MOVE 'EZ85'                 TO WS-XCTL-TRAN
23117      MOVE '0'                    TO TCTUA-JOB-FLOW
23117
23117      DO 8500-XCTL-TO-NEXT-PGM


23117 ****************************************************************
23117 * 3661-GET-Q47 - READ THE Q47 TABLE BY THE PROCESS KEY LOADED  *
23117 *                ON THE PSMP QUEUE.                            *
23117 ****************************************************************
23117
23117  3661-GET-Q47.
23117
23117      FOR FIRST 1 Q47-PS01-DVW
23117      WHERE (Q47-KEY-COA = WS-PROCESS-KEY)
23117      WHEN NONE
23117      WHEN ERROR
23117          MOVE 'Q47'              TO CALL-ZAX33-TABLE
23117          MOVE '3661 FOR'         TO CALL-ZAX33-FUNCTION
23117          MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
23117          MOVE Q47-PS01-DVW-RA-STATUS-CODE
23117                                  TO CALL-ZAX33-P-RET-CODE
23117          MOVE Q47-PS01-DVW-RA-UPDATE
23117                                  TO CALL-ZAX33-S-RET-CODE
23117          DO 9900-FREE-SET
23117      ENDFOR


231205*****************************************************************
231205*3680-PGA-EPA-HFC-PROCESSING  - PREPARE AND EXECUTE A TRANSFER  *
231205*                               OF CONTROL TO THE 'EZ' SERIES   *
231205*                               OF PROGRAMS FOR HFC PROCESSING. *
231205*****************************************************************

231205 3680-PGA-EPA-HFC-PROCESSING.

231205     DO 7200-DELETE-EZ00-QUEUE

231205     MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
231205                                 TO PS00-PROCESS-KEY
231205                                    WS-PROCESS-KEY

231205     DO 2915-GET-CIT
231205     DO 2920-GET-CIL
231205     DO 2940-CIT-TARIFF-DESC
231205     DO 2950-GET-CPR

231205     INITIALIZE EZ00-QUEUE-DATA

231205     MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
231205     MOVE 'N'                    TO EZ00-SIGNOFF-SW

231205*****************************************************************
231205* RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
231205*                       WILL BE DELETED AND REBUILT, AND THE USER
231205*                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
231205*                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
231205*                       THE 'EZ' SERIES OF PROGRAMS.
231205* RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
231205*                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
231205*                       THAT IS AVAILABLE.
231205*****************************************************************

231205     IF PS00-MODE-INDICATOR = 'E'
231205         MOVE 'E'                TO EZ00-MODE
231205         MOVE '2'                TO EZ00-XCTL-JOB-FLOW
231205                                    EZ00-RETURN-JOB-FLOW
231205                                    EZ00-ESCAPE-JOB-FLOW
231205         MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
231205         MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
231205         MOVE CIL-VERSION-CONTROL-CPR
231205                                 TO EZ00-PDB-PROD-VER
231205         MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
231205         MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
231205     ELSE
231205         MOVE 'D'                TO EZ00-MODE
231205         MOVE '3'                TO EZ00-XCTL-JOB-FLOW
231205                                    EZ00-RETURN-JOB-FLOW
231205                                    EZ00-ESCAPE-JOB-FLOW
231205     ENDIF

231205     MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
231205     IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
231205        DO 2970-GET-TCW
231205        IF A-RECORD-IS-FOUND
231205            MOVE CALL-ZAX91-INV-SEQ
231205                                 TO EZ00-INV-SEQ-NO
231205        ELSE
231205            MOVE ZEROES          TO EZ00-INV-SEQ-NO
231205        ENDIF
231205     ELSE
231205        MOVE PSMP-PS01-INV-ID (WS-SUB)
231205                                 TO EZ00-INV-SEQ-NO
231205     ENDIF
231205     MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
231205                                 TO EZ00-PARENT-TABLE-KEY

231205     DO 3690-GET-Q48

231205     MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
231205                                 TO EZ00-KEY-TAR
231205     MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
231205                                 TO EZ00-TARIFF-LINES
231205     MOVE PSMP-PS01-INV-ID (WS-SUB)
231205                                 TO EZ00-INV-ID

231205     IF Q48-PROD-DESC-2 > SPACES
231205        MOVE Q48-PROD-DESC-2     TO EZ00-PROD-DESC-2
231205     ELSE
231205        MOVE CIL-PROD-ID         TO EZ00-PROD-ID
231205        MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
231205     ENDIF

231205     MOVE 1                      TO WS-PGA-SUB

231205     LOOP UNTIL WS-PGA-SUB > 20
231205        IF TRF-VL-PGA (WS-PGA-SUB) = 'EH1'
231205           MOVE 'M'              TO EZ00-EZ86-PGA-REQUIRED-FLAG
231205        ELSE
231205           IF TRF-VL-PGA (WS-PGA-SUB) = 'EH2'
231205              MOVE 'Y'           TO EZ00-EZ86-PGA-REQUIRED-FLAG
231205           ENDIF
231205        ENDIF
231205        ADD 1                    TO WS-PGA-SUB
231205     ENDLOOP

231205     MOVE Q48-FORCED-FLAG        TO EZ00-EZ86-FORCED-FLAG
231205     MOVE 'Q48'                  TO EZ00-PARENT-TABLE-CD
231205     MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
231205     MOVE 'Y'                    TO EZ00-PS01-NO-MORE
231205     MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
231205                                    EZ00-ESCAPE-TRANS-ID
231205                                    EZ00-XCTL-PROG-ID

231205     DO 7225-WRITE-EZ00-QUEUE

231205     MOVE 'EZ86'                 TO WS-XCTL-TRAN
231205     MOVE '0'                    TO TCTUA-JOB-FLOW

231205     DO 8500-XCTL-TO-NEXT-PGM


231205****************************************************************
231205* 3690-GET-Q48 - READ THE Q48 TABLE BY THE PROCESS KEY LOADED  *
231205*                ON THE PSMP QUEUE.                            *
231205****************************************************************

231205 3690-GET-Q48.

231205     FOR FIRST 1 Q48-PS01-DVW
231205     WHERE (Q48-KEY-HFC = WS-PROCESS-KEY)
231205     WHEN NONE
231205     WHEN ERROR
231205         MOVE 'Q48'              TO CALL-ZAX33-TABLE
231205         MOVE '3690 FOR'         TO CALL-ZAX33-FUNCTION
231205         MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
231205         MOVE Q48-PS01-DVW-RA-STATUS-CODE
231205                                 TO CALL-ZAX33-P-RET-CODE
231205         MOVE Q48-PS01-DVW-RA-UPDATE
231205                                 TO CALL-ZAX33-S-RET-CODE
231205         DO 9900-FREE-SET
231205     ENDFOR


241112*****************************************************************
241112*3700-PGA-CPS-PROCESSING -      PREPARE AND EXECUTE A TRANSFER  *
241112*                               OF CONTROL TO THE 'EZ' SERIES   *
241112*                               OF PROGRAMS FOR CPS PROCESSING. *
241112*****************************************************************

241112 3700-PGA-CPS-PROCESSING.

241112     DO 7200-DELETE-EZ00-QUEUE

241112     MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
241112                                 TO PS00-PROCESS-KEY
241112                                    WS-PROCESS-KEY

241112     DO 2915-GET-CIT
241112     DO 2920-GET-CIL
241112     DO 2940-CIT-TARIFF-DESC
241112     DO 2950-GET-CPR

241112     INITIALIZE EZ00-QUEUE-DATA

241112     MOVE 'Y'                    TO EZ00-QUEUE-EXISTS-FLAG
241112     MOVE 'N'                    TO EZ00-SIGNOFF-SW

241112*****************************************************************
241112* RETURN JOB FLOW '2' - UPON RETURN TO PROGRAM PS01, ALL QUEUES
241112*                       WILL BE DELETED AND REBUILT, AND THE USER
241112*                       WILL BE POSITIONED ON THE PAGE THAT HE/SHE
241112*                       WAS ON PRIOR TO TRANSFERRING CONTROL TO
241112*                       THE 'EZ' SERIES OF PROGRAMS.
241112* RETURN JOB FLOW '3' - UPON RETURN TO PROGRAM PS01, THE CURRENT
241112*                       PAGE WILL BE USED TO REDISPLAY QUEUE DATA
241112*                       THAT IS AVAILABLE.
241112*****************************************************************

241112     IF PS00-MODE-INDICATOR = 'E'
241112         MOVE 'E'                TO EZ00-MODE
241112         MOVE '2'                TO EZ00-XCTL-JOB-FLOW
241112                                    EZ00-RETURN-JOB-FLOW
241112                                    EZ00-ESCAPE-JOB-FLOW
241112         MOVE CIL-PBW-ID         TO EZ00-PDB-OWNER
241112         MOVE CIL-PROD-ID        TO EZ00-PDB-PART-NBR
241112         MOVE CIL-VERSION-CONTROL-CPR
241112                                 TO EZ00-PDB-PROD-VER
241112         MOVE CIT-TARIFF-NO      TO EZ00-KEY-TAR
241112         MOVE TRF-V1-DSCRPT      TO EZ00-TARIFF-DESC
241112     ELSE
241112         MOVE 'D'                TO EZ00-MODE
241112         MOVE '3'                TO EZ00-XCTL-JOB-FLOW
241112                                    EZ00-RETURN-JOB-FLOW
241112                                    EZ00-ESCAPE-JOB-FLOW
241112     ENDIF

241112     MOVE PS00-KEY-ENT           TO EZ00-KEY-ENT
241112     IF PSMP-PS01-INV-ID (WS-SUB) = 0000001
241112        DO 2970-GET-TCW
241112        IF A-RECORD-IS-FOUND
241112            MOVE CALL-ZAX91-INV-SEQ
241112                                 TO EZ00-INV-SEQ-NO
241112        ELSE
241112            MOVE ZEROES          TO EZ00-INV-SEQ-NO
241112        ENDIF
241112     ELSE
241112        MOVE PSMP-PS01-INV-ID (WS-SUB)
241112                                 TO EZ00-INV-SEQ-NO
241112     ENDIF
241112     MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
241112                                 TO EZ00-PARENT-TABLE-KEY

241112     DO 3710-GET-Q50

241112     MOVE PSMP-PS01-TARIFF-NO (WS-SUB)
241112                                 TO EZ00-KEY-TAR
241112     MOVE PSMP-PS01-ITEMS-MARKED (WS-SUB)
241112                                 TO EZ00-TARIFF-LINES
241112     MOVE PSMP-PS01-INV-ID (WS-SUB)
241112                                 TO EZ00-INV-ID

241112     IF Q50-PROD-DESC-2 > SPACES
241112        MOVE Q50-PROD-DESC-2     TO EZ00-PROD-DESC-2
241112     ELSE
241112        MOVE CIL-PROD-ID         TO EZ00-PROD-ID
241112        MOVE CPR-PROD-DESC       TO EZ00-PROD-DESC
241112     ENDIF

241112     MOVE 1                      TO WS-PGA-SUB

241112     LOOP UNTIL WS-PGA-SUB > 20
241112        IF TRF-VL-PGA (WS-PGA-SUB) = 'CP1'  OR
241112           TRF-VL-PGA (WS-PGA-SUB) = 'CP3'
241112           MOVE 'M'              TO EZ00-EZ86-PGA-REQUIRED-FLAG
241112        ELSE
241112           IF TRF-VL-PGA (WS-PGA-SUB) = 'CP2'  OR
241112              TRF-VL-PGA (WS-PGA-SUB) = 'CP4'
241112              MOVE 'Y'           TO EZ00-EZ86-PGA-REQUIRED-FLAG
241112           ENDIF
241112        ENDIF
241112        ADD 1                    TO WS-PGA-SUB
241112     ENDLOOP

241112     MOVE Q50-FORCED-FLAG        TO EZ00-EZ90-FORCED-FLAG
241112     MOVE 'Q50'                  TO EZ00-PARENT-TABLE-CD
241112     MOVE TRF-V1-DSCRPT          TO EZ00-TARIFF-DESC
241112     MOVE 'Y'                    TO EZ00-PS01-NO-MORE
241112     MOVE 'PS01'                 TO EZ00-RETURN-TRANS-ID
241112                                    EZ00-ESCAPE-TRANS-ID
241112                                    EZ00-XCTL-PROG-ID

241112     DO 7225-WRITE-EZ00-QUEUE

241112     MOVE 'EZ90'                 TO WS-XCTL-TRAN
241112     MOVE '0'                    TO TCTUA-JOB-FLOW

241112     DO 8500-XCTL-TO-NEXT-PGM


241112****************************************************************
241112* 3710-GET-Q50 - READ THE Q50 TABLE BY THE PROCESS KEY LOADED  *
241112*                ON THE PSMP QUEUE.                            *
241112****************************************************************

241112 3710-GET-Q50.

241112     FOR FIRST 1 Q50-PS01-DVW
241112     WHERE (Q50-KEY-CPS = WS-PROCESS-KEY)
241112     WHEN NONE
241112     WHEN ERROR
241112         MOVE 'Q50'              TO CALL-ZAX33-TABLE
241112         MOVE '3710 FOR'         TO CALL-ZAX33-FUNCTION
241112         MOVE WS-PROCESS-KEY     TO CALL-ZAX33-KEY-VAL
241112         MOVE Q50-PS01-DVW-RA-STATUS-CODE
241112                                 TO CALL-ZAX33-P-RET-CODE
241112         MOVE Q50-PS01-DVW-RA-UPDATE
241112                                 TO CALL-ZAX33-S-RET-CODE
241112         DO 9900-FREE-SET
241112     ENDFOR




171010*****************************************************************
171010* 4100-CK-FOR-PGA-NOTES - CHECK IF PGA NOTES EXIST              *
171010*****************************************************************
171010 4100-CK-FOR-PGA-NOTES.
171010     MOVE SPACES                 TO EZ00-PGA-NOTES-FOUND
171010
171010     DO 4110-READ-CIN
171010     DO 4120-READ-SHP
171010     DO 4130-READ-TCW
171010     DO 4150-READ-TPP-PDO
           EJECT


171010****************************************************************
171010* 4110-READ-CIN - GET SHIPPER PBW AND CONSIGNEE PBW SAVE IN    *
171010*      EZ00 TS QUEUE.                                          *
171010****************************************************************
171010  4110-READ-CIN.
171010
171010     FOR FIRST 1 CIN-PS01-DVW
171010       WHERE (CIN-KEY-CIN = EZ00-KEY-CIN)
171010
171010         IF CIN-PBW-ID-3 > ZEROES
171010             MOVE CIN-PBW-ID-3   TO EZ00-SHIPPER-PBW-ID
171010         ENDIF
171010
171010         IF CIN-PBW-ID-2 > ZEROES
171010             MOVE CIN-PBW-ID-2   TO EZ00-CONSIGNEE-PBW-ID
171010         ENDIF
171010
171010     WHEN NONE
171010
171010     WHEN ERROR
171010         MOVE 'CIN'              TO CALL-ZAX33-TABLE
171010         MOVE 'FOR 4110- '       TO CALL-ZAX33-FUNCTION
171010         MOVE EZ00-KEY-CIN       TO CALL-ZAX33-KEY-VAL
171010         MOVE CIN-PS01-DVW-RA-STATUS-CODE
171010                                 TO CALL-ZAX33-P-RET-CODE
171010         MOVE CIN-PS01-DVW-RA-UPDATE
171010                                 TO CALL-ZAX33-S-RET-CODE
171010
171010         FREE SET CIN-PS01-DVW
171010
171010         DO 9999-UNEXPECTED-DB-RET-CODE
171010     ENDFOR
           EJECT


171010****************************************************************
171010* 4120-READ-SHP - GET CLIENT PBW AND SAVE IN EZ00 TS QUEUE     *
171010****************************************************************
171010  4120-READ-SHP.
171010
171010     FOR FIRST 1 SHP-PS01-DVW
171010       WHERE (SHP-KEY-SHP = EZ00-KEY-SHP)
171010
171010         IF SHP-PBW-ID > ZEROES
171010             MOVE SHP-PBW-ID     TO EZ00-CLIENT-PBW-ID
171010         ENDIF
171010
171010     WHEN NONE
171010
171010     WHEN ERROR
171010         MOVE 'SHP'              TO CALL-ZAX33-TABLE
171010         MOVE 'FOR 4120- '       TO CALL-ZAX33-FUNCTION
171010         MOVE EZ00-KEY-SHP       TO CALL-ZAX33-KEY-VAL
171010         MOVE SHP-PS01-DVW-RA-STATUS-CODE
171010                                 TO CALL-ZAX33-P-RET-CODE
171010         MOVE SHP-PS01-DVW-RA-UPDATE
171010                                 TO CALL-ZAX33-S-RET-CODE
171010
171010         FREE SET SHP-PS01-DVW
171010
171010         DO 9999-UNEXPECTED-DB-RET-CODE
171010     ENDFOR
           EJECT


171010****************************************************************
171010* 4130-READ-TCW - READ TCW GET PBW'S                           *
171010****************************************************************
171010  4130-READ-TCW.
171010
171010     FOR FIRST 1 TCW-PS01-DVW
171010       WHERE (TCW-BROKER-FILER-NUMBER = PS00-FILER-CODE    AND
171010              TCW-RELEASE-NUMBER      = PS00-ENTRY-NUMBER  AND
171010              TCW-RELEASE-CHECK-DIGIT = PS00-CHECK-DIGIT   AND
171010              TCW-INV-SEQ-NO          = PS00-INV-SEQ-NO)
171010
171010         IF EZ00-CLIENT-PBW-ID = SPACES
171010             IF TCW-EBD-CLIENT-NUMBER  NUMERIC          AND
171010                TCW-EBD-CLIENT-NUMBER    > '000000000'
171010                 MOVE TCW-EBD-CLIENT-NUMBER
171010                                 TO EZ00-CLIENT-PBW-ID
171010                 DO 4160-READ-TPP-CLI
171010             ENDIF
171010         ELSE
171010             DO 4160-READ-TPP-CLI
171010         ENDIF
171010
171010         IF EZ00-SHIPPER-PBW-ID = SPACES
171010             IF TCW-EBD-SHIPPER-NUMBER NUMERIC          AND
171010                TCW-EBD-SHIPPER-NUMBER   > '000000000'
171010                 MOVE TCW-EBD-SHIPPER-NUMBER
171010                                 TO EZ00-SHIPPER-PBW-ID
171010                 DO 4170-READ-TPP-SHP
171010             ENDIF
171010         ELSE
171010             DO 4170-READ-TPP-SHP
171010         ENDIF
171010
171010         IF EZ00-CONSIGNEE-PBW-ID = SPACES
171010             IF TCW-EBD-SHIP-TO-CONS-NBR NUMERIC        AND
171010                TCW-EBD-SHIP-TO-CONS-NBR > '000000000'
171010                 MOVE TCW-EBD-SHIP-TO-CONS-NBR
171010                                 TO EZ00-CONSIGNEE-PBW-ID
171010                 DO 4180-READ-TPP-CONS
171010             ENDIF
171010         ELSE
171010             DO 4180-READ-TPP-CONS
171010         ENDIF
171010
171010     WHEN NONE
171010
171010     WHEN ERROR
171010         MOVE 'TCW'              TO CALL-ZAX33-TABLE
171010         MOVE 'FOR 4130- '       TO CALL-ZAX33-FUNCTION
171010         MOVE PS00-KEY-ENT       TO CALL-ZAX33-KEY-VAL
171010         MOVE TCW-PS01-DVW-RA-STATUS-CODE
171010                                 TO CALL-ZAX33-P-RET-CODE
171010         MOVE TCW-PS01-DVW-RA-UPDATE
171010                                 TO CALL-ZAX33-S-RET-CODE
171010
171010         FREE SET TCW-PS01-DVW
171010
171010         DO 9999-UNEXPECTED-DB-RET-CODE
171010     ENDFOR


171010*****************************************************************
171010* 4150-READ-TPP-PDO    -  CHECK IF TPP EXIST FOR PDO            *
171010*****************************************************************
171010 4150-READ-TPP-PDO
171010
171010     FOR FIRST 1 TPP-PS01-DVW
171010     WHERE (TPP-KEY-PBW = EZ00-PDB-OWNER)
171010
171010         MOVE 'Y'                TO EZ00-PGA-NOTES-FOUND
171010
171010     WHEN NONE
171010         INITIALIZE TPP-PS01-DVW-WORKAREA
171010
171010     WHEN ERROR
171010         MOVE '4150 FOR 1'       TO CALL-ZAX33-FUNCTION
171010         MOVE 'TPP'              TO CALL-ZAX33-TABLE
171010         MOVE EZ00-PDB-OWNER
171010                                 TO CALL-ZAX33-KEY-VAL
171010         MOVE TPP-PS01-DVW-RA-STATUS-CODE
171010                                 TO CALL-ZAX33-P-RET-CODE
171010         MOVE TPP-PS01-DVW-RA-UPDATE
171010                                 TO CALL-ZAX33-S-RET-CODE
171010         FREE SET TPP-PS01-DVW
171010         DO 9900-FREE-SET
171010     ENDFOR
           EJECT


171010*****************************************************************
171010* 4160-READ-TPP-CLI    -  CHECK IF TPP EXIST FOR CLI, SHP, CONS *
171010*****************************************************************
171010 4160-READ-TPP-CLI
171010
171010     FOR FIRST 1 TPP-PS01-DVW
171010     WHERE (TPP-KEY-PBW = EZ00-CLIENT-PBW-ID)
171010
171010         MOVE 'Y'                TO EZ00-PGA-NOTES-FOUND
171010
171010     WHEN NONE
171010         INITIALIZE TPP-PS01-DVW-WORKAREA
171010
171010     WHEN ERROR
171010         MOVE '4160 FOR 1'       TO CALL-ZAX33-FUNCTION
171010         MOVE 'TPP'              TO CALL-ZAX33-TABLE
171010         MOVE EZ00-CLIENT-PBW-ID
171010                                 TO CALL-ZAX33-KEY-VAL
171010         MOVE TPP-PS01-DVW-RA-STATUS-CODE
171010                                 TO CALL-ZAX33-P-RET-CODE
171010         MOVE TPP-PS01-DVW-RA-UPDATE
171010                                 TO CALL-ZAX33-S-RET-CODE
171010         FREE SET TPP-PS01-DVW
171010         DO 9900-FREE-SET
171010     ENDFOR
           EJECT


171010*****************************************************************
171010* 4170-READ-TPP-SHP    -  CHECK IF TPP EXIST FOR CLI, SHP, CONS *
171010*****************************************************************
171010 4170-READ-TPP-SHP
171010
171010     FOR FIRST 1 TPP-PS01-DVW
171010     WHERE (TPP-KEY-PBW = EZ00-SHIPPER-PBW-ID)
171010
171010         MOVE 'Y'                TO EZ00-PGA-NOTES-FOUND
171010
171010     WHEN NONE
171010         INITIALIZE TPP-PS01-DVW-WORKAREA
171010
171010     WHEN ERROR
171010         MOVE '4160 FOR 1'       TO CALL-ZAX33-FUNCTION
171010         MOVE 'TPP'              TO CALL-ZAX33-TABLE
171010         MOVE EZ00-SHIPPER-PBW-ID
171010                                 TO CALL-ZAX33-KEY-VAL
171010         MOVE TPP-PS01-DVW-RA-STATUS-CODE
171010                                 TO CALL-ZAX33-P-RET-CODE
171010         MOVE TPP-PS01-DVW-RA-UPDATE
171010                                 TO CALL-ZAX33-S-RET-CODE
171010         FREE SET TPP-PS01-DVW
171010         DO 9900-FREE-SET
171010     ENDFOR
           EJECT


171010*****************************************************************
171010* 4180-READ-TPP-CONS   -  CHECK IF TPP EXIST FOR CLI, SHP, CONS *
171010*****************************************************************
171010 4180-READ-TPP-CONS
171010
171010     FOR FIRST 1 TPP-PS01-DVW
171010     WHERE (TPP-KEY-PBW = EZ00-CONSIGNEE-PBW-ID)
171010
171010         MOVE 'Y'                TO EZ00-PGA-NOTES-FOUND
171010
171010     WHEN NONE
171010         INITIALIZE TPP-PS01-DVW-WORKAREA
171010
171010     WHEN ERROR
171010         MOVE '4180 FOR 1'       TO CALL-ZAX33-FUNCTION
171010         MOVE 'TPP'              TO CALL-ZAX33-TABLE
171010         MOVE EZ00-CONSIGNEE-PBW-ID
171010                                 TO CALL-ZAX33-KEY-VAL
171010         MOVE TPP-PS01-DVW-RA-STATUS-CODE
171010                                 TO CALL-ZAX33-P-RET-CODE
171010         MOVE TPP-PS01-DVW-RA-UPDATE
171010                                 TO CALL-ZAX33-S-RET-CODE
171010         FREE SET TPP-PS01-DVW
171010         DO 9900-FREE-SET
171010     ENDFOR
           EJECT


      *****************************************************************
      *5000-EDIT-MAP-RTN  EDIT DOCS RECIEVED DATE/TIME/ZONE
      *****************************************************************
       5000-EDIT-MAP-RTN.

           IF RELNUML > ZERO
              INSPECT RELNUMI REPLACING ALL LOW-VALUES BY SPACES
              INSPECT RELNUMI REPLACING ALL '_' BY SPACES
              IF RELNUMI = ALL '_'  OR
                 RELNUMI = SPACES

                 MOVE ZEROES             TO PS00-PS01-KEY-ENT
251126           MOVE UNPROT             TO RELNUMA
                 MOVE ALL '_'            TO RELNUMI
              ELSE
                 MOVE RELNUMI            TO PS00-PS01-KEY-ENT
251126           MOVE UNPROT             TO RELNUMA
              ENDIF
           ELSE
               IF RELNUMF > LOW-VALUES
                   MOVE WS-UNDSCR      TO RELNUMI
                   MOVE ZEROS          TO PS00-PS01-KEY-ENT
               ENDIF

251126         MOVE UNPROT             TO RELNUMA

           ENDIF


           IF SELLNEL > ZERO
               INSPECT SELLNEI REPLACING ALL '_' BY SPACES
               INSPECT SELLNEI REPLACING ALL LOW-VALUES BY SPACES

               EXEC CICS BIF DEEDIT
                         FIELD(SELLNEI)
                         LENGTH(2)
               END-EXEC

               MOVE SELLNEI            TO PS00-PS01-SELECTION
               MOVE UNPROT-PEN         TO SELLNEA
           ELSE
               IF SELLNEF > LOW-VALUES
                   MOVE WS-UNDSCR      TO SELLNEI
                   MOVE ZEROS          TO PS00-PS01-SELECTION
               ENDIF

               MOVE UNPROT-PEN         TO SELLNEA
           ENDIF


           IF VIEWL > ZERO
              INSPECT VIEWI REPLACING ALL LOW-VALUES BY SPACES
              INSPECT VIEWI REPLACING ALL '_' BY SPACES

              MOVE VIEWI               TO PS00-VIEW-SW
              MOVE UNPROT-PEN          TO VIEWA
           ELSE
              IF VIEWF > LOW-VALUES
                 MOVE WS-UNDSCR        TO VIEWI
                 MOVE SPACES           TO PS00-VIEW-SW
              ENDIF

              MOVE UNPROT-PEN          TO VIEWA
           ENDIF


      *****************************************************************
      * 5100-CHECK-ENTRY-NO - WILL USE THE ENTRY NUMBER ENTERED ON    *
      *                 SCREEN TO READ THE 'ENC' TABLE.               *
      *****************************************************************
       5100-CHECK-ENTRY-NO.

251126     IF PS00-PS01-KEY-ENT(4:8) NOT NUMERIC OR
251126        PS00-PS01-KEY-ENT(1:3) NOT > '   '
               MOVE 00443              TO WS-MSG-KEY
               MOVE -1                 TO RELNUML
251126         MOVE UNPROT-BRT-PEN-FSET
                                       TO RELNUMA
               DO 8000-SEND-MAP
           ENDIF

           MOVE PS00-PS01-KEY-ENT      TO WS-ENC-KEY

           FOR FIRST 1 ENC-WHOLE-REC
               WHERE (ENC-BROKER-CODE    = WS-ENC-KEY-BROKER-NUM   AND
                      ENC-RELEASE-NUMBER = WS-ENC-KEY-RELEASE-NUM  AND
                      ENC-CHECK-DIGIT    = WS-ENC-KEY-CHECK-DIGIT)

               WHEN NONE
251126         MOVE UNPROT-BRT-PEN-FSET
                                       TO RELNUMA
               MOVE -1                 TO RELNUML
      * ENTRY NUMBER NOT ON FILE
                  MOVE 00035           TO WS-MSG-KEY
               WHEN ERROR
                   MOVE 'ENC'          TO CALL-ZAX33-TABLE
                   MOVE '5100 FOR '    TO CALL-ZAX33-FUNCTION
                   MOVE WS-ENC-KEY     TO CALL-ZAX33-KEY-VAL
                   MOVE ENC-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
                   MOVE ENC-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
                   DO 9900-FREE-SET
           ENDFOR



16308 *****************************************************************
16308 * 5110-READ-TRI. - READS TRI TO VERIFY ENTRY IS IN DATABASE     *
16308 *****************************************************************
16308  5110-READ-TRI.
16308      FOR FIRST 1 TRI-WHOLE-REC
16308          WHERE (TRI-KEY-TRI = PS00-PS01-KEY-ENT)
16308
16308          WHEN NONE
17009             DO 5115-READ-ENT
17009             IF ENT-RELEASE-PROC-CD = 'BCS' OR
17009                ENT-RELEASE-PROC-CD = 'CS '
17009             ELSE
251126               MOVE UNPROT-BRT-PEN-FSET
16308                                  TO RELNUMA
16308                MOVE -1           TO RELNUML
16308 * ENTRY MUST BE COMPLETE OR HELD FROM VALIDATION SCREEN R30LM1
16308                MOVE 05443        TO WS-MSG-KEY
17009             ENDIF
16308          WHEN ERROR
16308              MOVE 'TRI'          TO CALL-ZAX33-TABLE
16308              MOVE '5110 FOR '    TO CALL-ZAX33-FUNCTION
16308              MOVE PS00-PS01-KEY-ENT
16308                                  TO CALL-ZAX33-KEY-VAL
16308              MOVE TRI-WHOLE-REC-RA-STATUS-CODE
16308                                  TO CALL-ZAX33-P-RET-CODE
16308              MOVE TRI-WHOLE-REC-RA-UPDATE
16308                                  TO CALL-ZAX33-S-RET-CODE
16308              DO 9900-FREE-SET
16308      ENDFOR



17009 *****************************************************************
17009 * 5115-READ-ENT. - READS ENT TO CHECK RELEASE-PROC-CD           *
17009 *****************************************************************
17009  5115-READ-ENT.
17009      FOR FIRST 1 ENT-WHOLE-REC
17009          WHERE (ENT-KEY-ENT = PS00-PS01-KEY-ENT)
17009
17009          WHEN NONE
17009             INITIALIZE ENT-WHOLE-REC-WORKAREA
17009          WHEN ERROR
17009              MOVE 'ENT'          TO CALL-ZAX33-TABLE
17009              MOVE '5115 FOR '    TO CALL-ZAX33-FUNCTION
17009              MOVE PS00-PS01-KEY-ENT
17009                                  TO CALL-ZAX33-KEY-VAL
17009              MOVE ENT-WHOLE-REC-RA-STATUS-CODE
17009                                  TO CALL-ZAX33-P-RET-CODE
17009              MOVE ENT-WHOLE-REC-RA-UPDATE
17009                                  TO CALL-ZAX33-S-RET-CODE
17009              DO 9900-FREE-SET
17009      ENDFOR



      ***************************************************************
      * 5200-DETERMINE-DATA-TO-EDIT.
      ***************************************************************
       5200-DETERMINE-DATA-TO-EDIT.

           IF PS00-PS01-SELECTION = 0
               MOVE UNPROT-NUM-BRT-PEN-FSET
                                       TO SELLNEA
               MOVE -1                 TO SELLNEL
               IF WS-MSG-KEY = 0
      * NO SELECTION MADE
                   MOVE 00272          TO WS-MSG-KEY
               ENDIF
           ENDIF

           MOVE 'N'                    TO WS-LINE-SW
           MOVE 0                      TO WS-SUB

           MOVE PS00-PS01-CURR-PAGE    TO PSMP-QUEUE-ITEM

           DO 7175-READ-PSMP-QUEUE

           LOOP
              UNTIL WS-SUB     = WS-MAX-ON-PAGE OR
                    WS-LINE-SW = 'Y'

                 ADD 1                 TO WS-SUB

                 IF PS00-PS01-SELECTION = PSMP-PS01-LINE (WS-SUB)
                     MOVE 'Y'          TO WS-LINE-SW
                 ENDIF
           ENDLOOP

           IF WS-LINE-SW = 'N'
               MOVE UNPROT-NUM-BRT-PEN-FSET
                                       TO SELLNEA
               MOVE -1                 TO SELLNEL
               IF WS-MSG-KEY = 0
      * INVALID SELECTION
                   MOVE 00108          TO WS-MSG-KEY
               ENDIF
           ENDIF


      ***************************************************************
      * 5300-EDIT-VIEW-SW.
      ***************************************************************
       5300-EDIT-VIEW-SW.

           IF PS00-VIEW-SW NOT = 'Y' AND
              PS00-VIEW-SW NOT = 'N' AND
              PS00-VIEW-SW NOT = ' '
               MOVE UNPROT-BRT-PEN-FSET
                                       TO VIEWA
               MOVE -1                 TO VIEWL
               IF WS-MSG-KEY = 0
      * ERROR- FLAG MUST BE EITHER 'N', 'Y' OR SPACE
                   MOVE 04451          TO WS-MSG-KEY
               ENDIF
           ENDIF




      ****************************************************************
      * 5800-LOAD-MAP-FIELDS - LOAD FIELDS FROM THE PSMP QUEUE TO    *
      *                        MAP.                                  *
      ****************************************************************
       5800-LOAD-MAP-FIELDS.

           MOVE PS00-PS01-TOT-HTS      TO LINNUMO
           MOVE PS00-KEY-ENT           TO RELNUMI
           IF PS00-VIEW-SW > SPACES
              MOVE PS00-VIEW-SW        TO VIEWI
           ELSE
              MOVE WS-UNDSCR           TO VIEWI
           ENDIF

           DO 7175-READ-PSMP-QUEUE

           MOVE 1                      TO WS-SUB

           LOOP UNTIL WS-SUB > WS-MAX-ON-PAGE
              IF PSMP-PS01-TARIFF-NO            (WS-SUB) > SPACES
                 MOVE PSMP-PS01-PGA-CD          (WS-SUB)
                                       TO PGACI (WS-SUB)
                 MOVE PSMP-PS01-PGM-CD          (WS-SUB)
                                       TO PGMCI (WS-SUB)
                 MOVE PROT-ASKIP       TO LINEA (WS-SUB)
                 MOVE PSMP-PS01-INV-ID          (WS-SUB)
                                       TO INVI  (WS-SUB)
                 MOVE PSMP-PS01-LINE-ID         (WS-SUB)
                                       TO CILNI (WS-SUB)
                 MOVE PSMP-PS01-ITEMS-MARKED    (WS-SUB)
                                       TO TFLNI (WS-SUB)
                 MOVE PSMP-PS01-TARIFF-NO       (WS-SUB)
                                       TO TFNMI (WS-SUB)
                 MOVE PSMP-PS01-LINE-VALUE-DISP (WS-SUB)
                                       TO VALUI (WS-SUB)
170901*          MOVE PSMP-PS01-ISO-CURRENCY-CD (WS-SUB)
170901*                                TO CURRI (WS-SUB)
                 MOVE PSMP-PS01-FORM            (WS-SUB)
                                       TO FORMI (WS-SUB)
170901           MOVE PSMP-PS01-FTN-STATUS      (WS-SUB)
170901                                 TO FSTATI(WS-SUB)
170901           MOVE PSMP-PS01-CBP-STATUS      (WS-SUB)
170901                                 TO CSTATI(WS-SUB)
              ELSE
                 MOVE PROT-ASKIP-DRK   TO LINEA (WS-SUB)
                 MOVE SPACES           TO PGACI (WS-SUB)
                                          PGMCI (WS-SUB)
                                          INVO  (WS-SUB)
                                          CILNO (WS-SUB)
                                          TFLNO (WS-SUB)
                                          TFNMI (WS-SUB)
                                          VALUI (WS-SUB)
170901*                                   CURRI (WS-SUB)
                                          FORMI (WS-SUB)
170901                                    FSTATI(WS-SUB)
170901                                    CSTATI(WS-SUB)
              ENDIF

              ADD 1                    TO WS-SUB
           ENDLOOP


      ****************************************************************
      * 6000-VERSION-PROCESS - LINKS TO ZD65 TO VERSION ALL TABLES   *
      *                        WHICH LINKS TO ZE35 FOR Q TABLES      *
      ****************************************************************
       6000-VERSION-PROCESS.
           IF PS00-MODE-INDICATOR  = 'E'
              INITIALIZE CALL-ZD65-DATA

221207        MOVE 'PS01'                 TO CALL-ZD65-FROM-PROGRAM
              MOVE PS00-KEY-ENT           TO CALL-ZD65-ENTRY-NO

              EXEC CICS LINK
                        PROGRAM('ZD65')
                        COMMAREA(CALL-ZD65-DATA)
                        LENGTH(ZD65-QUEUE-LENGTH)
              END-EXEC

              IF CALL-ZD65-RETURN-CODE = 'E'
                  MOVE 'PS01'             TO CALL-ZAX33-PROGRAM
                  MOVE 'LINK'             TO CALL-ZAX33-TABLE
                  MOVE 'ZD65 LINK'        TO CALL-ZAX33-FUNCTION
                  MOVE PS00-KEY-ENT       TO CALL-ZAX33-KEY-VAL
                  DO 9900-FREE-SET
              ENDIF
           ENDIF
           EJECT





      ****************************************************************
      * 6005-CHECK-PC1-AND-PC2 - CHECKS IF PC1 AND PC2 EXIST         *
      ****************************************************************
       6005-CHECK-PC1-AND-PC2.
           IF PS00-MODE-INDICATOR  = 'E'
              IF PS00-NEW-ENTRY-SW = 'Y'
                 MOVE 'N'            TO PS00-NEW-ENTRY-SW
                 MOVE 'N'            TO WS-FOUND-PC1-SW
                 DO 6010-READ-PC1
                 IF WS-FOUND-PC1-SW = 'N'
                    DO 6015-CREATE-PC1
                 ENDIF
                 DO 7025-REWRITE-PS00-QUEUE
              ENDIF
              DO 6000-VERSION-PROCESS
              MOVE ZEROES                TO WS-PC2-SEQ-NO
              DO 6025-READ-PC2
           ENDIF


      ****************************************************************
      * 6010-READ-PC1. READS PC1 TO UPDATE OR CREATE A PC1 RECORD    *
      ****************************************************************
       6010-READ-PC1.
           FOR FIRST 1 PC1-WHOLE-REC
           WHERE (PC1-KEY-ESM = PS00-KEY-ENT)
            ORDER DESCENDING BY PC1-KEY-GKT

               IF PC1-PROCESS-CD = 'I'
                  MOVE PC1-KEY-GKT        TO PS00-KEY-GKT
                  MOVE 'Y'                TO WS-FOUND-PC1-SW
               ENDIF




           WHEN NONE
           WHEN ERROR
               MOVE 'PC1'              TO CALL-ZAX33-TABLE
               MOVE '6010 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-ENT       TO CALL-ZAX33-KEY-VAL
               MOVE PC1-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC1-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 6015-CREATE-PC1 - CREATES NEW PC1 RECORD                     *
      ****************************************************************
       6015-CREATE-PC1.
           DO 7900-GET-KEY-PC1
           INITIALIZE PC1-WHOLE-REC-WORKAREA
           MOVE WS-LAST-GKT-KEY-N         TO PC1-KEY-GKT
                                             PS00-KEY-GKT
           MOVE PS00-KEY-ENT              TO PC1-KEY-ESM
           MOVE 'I'                       TO PC1-PROCESS-CD
           MOVE WS-CURRENT-YYYYMMDD       TO PC1-CREATE-DATE
           MOVE WS-CURRENT-TIME           TO PC1-CREATE-TIME
           MOVE WS-OPID                   TO PC1-OPID

           WRITE PC1-WHOLE-REC

           IF PC1-WHOLE-REC-RA-STATUS-CODE GREATER THAN SPACES
               MOVE 'PC1'              TO CALL-ZAX33-TABLE
               MOVE '6015 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-ENT       TO CALL-ZAX33-KEY-VAL
               MOVE PC1-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC1-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDIF


      ****************************************************************
      * 6020-UPDATE-PC1 - UPDATES THE PC1 RECORD                     *
      ****************************************************************
       6020-UPDATE-PC1.

           UPDATE PC1-WHOLE-REC

           IF PC1-WHOLE-REC-RA-STATUS-CODE GREATER THAN SPACES
               MOVE 'PC1'              TO CALL-ZAX33-TABLE
               MOVE '6020 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-ENT       TO CALL-ZAX33-KEY-VAL
               MOVE PC1-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC1-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDIF


      ****************************************************************
      * 6025-READ-PC2. READS PC2 TO UPDATE OR CREATE A PC2 RECORD    *
      ****************************************************************
       6025-READ-PC2.
           FOR FIRST 1 PC2-WHOLE-REC
           WHERE (PC2-KEY-GKT = PS00-KEY-GKT                       AND
                  PC2-KEY-Q-TABLE = PSMP-PS01-PROCESS-KEY (WS-SUB) AND
                  PC2-Q-TABLE     = PSMP-PS01-SOURCE-TABLE(WS-SUB))
            HOLD RECORDS

               MOVE 'P'                   TO PC2-ACTION-CD
               DO 6026-UPDATE-PC2


           WHEN NONE
               DO 6027-READ-PC2
           WHEN ERROR
               MOVE 'PC2'              TO CALL-ZAX33-TABLE
               MOVE '6025 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-GKT       TO CALL-ZAX33-KEY-VAL
               MOVE PC2-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC2-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR


      ****************************************************************
      * 6026-UPDATE-PC2 - UPDATES THE PC2 RECORD                     *
      ****************************************************************
       6026-UPDATE-PC2.
           MOVE WS-CURRENT-YYYYMMDD       TO PC2-LAST-UPDATE-DATE
           MOVE WS-CURRENT-TIME           TO PC2-LAST-UPDATE-TIME
           MOVE WS-OPID                   TO PC2-OPID-2

           UPDATE PC2-WHOLE-REC

           IF PC2-WHOLE-REC-RA-STATUS-CODE GREATER THAN SPACES
               MOVE 'PC2'              TO CALL-ZAX33-TABLE
               MOVE '6026 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PSMP-PS01-PROCESS-KEY (WS-SUB)
                                       TO CALL-ZAX33-KEY-VAL
               MOVE PC2-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC2-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDIF


      ****************************************************************
      * 6027-READ-PC2. READS PC2 FOR LAST SEQUENCE FOR NEW CREATE    *
      ****************************************************************
       6027-READ-PC2.
           FOR FIRST 1 PC2-WHOLE-REC
           WHERE (PC2-KEY-GKT = PS00-KEY-GKT)
               ORDER DESCENDING PC2-KEY-PC2

               IF PC2-SEQ-NO   NUMERIC AND
                  PC2-SEQ-NO   > ZEROES
                  MOVE PC2-SEQ-NO     TO WS-PC2-SEQ-NO
               ELSE
                  MOVE ZEROES         TO WS-PC2-SEQ-NO
               ENDIF


           WHEN NONE
               MOVE ZEROES         TO WS-PC2-SEQ-NO
           WHEN ERROR
               MOVE 'PC2'              TO CALL-ZAX33-TABLE
               MOVE '6027 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-GKT       TO CALL-ZAX33-KEY-VAL
               MOVE PC2-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC2-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDFOR

           DO 6030-CREATE-PC2



      ****************************************************************
      * 6030-CREATE-PC2 - CREATES NEW PC2 RECORD                     *
      ****************************************************************
       6030-CREATE-PC2.
           INITIALIZE PC2-WHOLE-REC-WORKAREA
           MOVE PS00-KEY-GKT              TO PC2-KEY-GKT
           ADD +1                         TO WS-PC2-SEQ-NO
           MOVE WS-PC2-SEQ-NO             TO PC2-SEQ-NO
           MOVE WS-PROCESS-KEY            TO PC2-KEY-Q-TABLE
           MOVE PS00-KEY-ENT              TO PC2-KEY-ESM
           MOVE CIC-LINE-ID-2             TO PC2-LINE-ID-ESL
           MOVE CIT-TAR-LINE-ID           TO PC2-TAR-LINE-ID-EST
           MOVE 'P'                       TO PC2-ACTION-CD
           MOVE EZ00-PARENT-TABLE-CD      TO PC2-Q-TABLE
           MOVE PSMP-PS01-PGA-CD (WS-SUB) TO PC2-AGENCY-CD
           MOVE PSMP-PS01-PGM-CD (WS-SUB) TO PC2-PROGRAM-CD
           MOVE PSMP-PS01-TARIFF-NO(WS-SUB)
                                          TO PC2-TARIFF-NO
           MOVE WS-CURRENT-YYYYMMDD       TO PC2-CREATE-DATE
           MOVE WS-CURRENT-TIME           TO PC2-CREATE-TIME
           MOVE WS-OPID                   TO PC2-OPID

           WRITE PC2-WHOLE-REC

           IF PC2-WHOLE-REC-RA-STATUS-CODE GREATER THAN SPACES
               MOVE 'PC2'              TO CALL-ZAX33-TABLE
               MOVE '6030 FOR'         TO CALL-ZAX33-FUNCTION
               MOVE PS00-KEY-GKT       TO CALL-ZAX33-KEY-VAL
               MOVE PC2-WHOLE-REC-RA-STATUS-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE PC2-WHOLE-REC-RA-UPDATE
                                       TO CALL-ZAX33-S-RET-CODE
               DO 9900-FREE-SET
           ENDIF







      ****************************************************************
      * 7000-WRITE-PS00-QUEUE.  WRITES TO THE PS00 (MAIN) TS QUEUE.  *
      ****************************************************************
       7000-WRITE-PS00-QUEUE.

           MOVE +1                     TO PS00-QUEUE-ITEM
           MOVE 'Y'                    TO PS00-QUEUE-EXISTS-FLAG

           EXEC CICS WRITEQ TS
                     QUEUE (PS00-QUEUE-NAME)
                     FROM  (PS00-QUEUE-DATA)
                     ITEM  (PS00-QUEUE-ITEM)
                     LENGTH(PS00-QUEUE-LENGTH)
           END-EXEC
           EJECT

      ****************************************************************
      * 7025-REWRITE-PS00-QUEUE.  WRITES TO THE PS00 TS QUEUE.       *
      ****************************************************************
       7025-REWRITE-PS00-QUEUE.

           MOVE +1                     TO PS00-QUEUE-ITEM

           EXEC CICS WRITEQ TS
                     QUEUE (PS00-QUEUE-NAME)
                     FROM  (PS00-QUEUE-DATA)
                     ITEM  (PS00-QUEUE-ITEM)
                     LENGTH(PS00-QUEUE-LENGTH)
                     REWRITE
           END-EXEC

      ****************************************************************
      * 7050-READ-PS00-QUEUE.  READS THE PS00 TS QUEUE.              *
      ****************************************************************
       7050-READ-PS00-QUEUE.

           MOVE +1                     TO PS00-QUEUE-ITEM

           EXEC CICS READQ TS
                     QUEUE (PS00-QUEUE-NAME)
                     INTO  (PS00-QUEUE-DATA)
                     ITEM  (PS00-QUEUE-ITEM)
                     LENGTH(PS00-QUEUE-LENGTH)
                     NOHANDLE
           END-EXEC



      ****************************************************************
      * 7075-DELETE-PS00-QUEUE. DELETES MAIN APPLICATION QUEUE.      *
      ****************************************************************
       7075-DELETE-PS00-QUEUE.

           EXEC CICS DELETEQ TS
                     QUEUE (PS00-QUEUE-NAME)
                     NOHANDLE
           END-EXEC


      ****************************************************************
      * 7100-DELETE-PSMP-QUEUE. DELETES MAIN APPLICATION QUEUE WHEN  *
      *  USER SELECTS PF1 TO SIGN OFF.                               *
      ****************************************************************
       7100-DELETE-PSMP-QUEUE.

           EXEC CICS DELETEQ TS
                     QUEUE (PSMP-QUEUE-NAME)
                     NOHANDLE
           END-EXEC

      ****************************************************************
      * 7125-WRITE-PSMP-QUEUE.  WRITES TO THE PGMP TS QUEUE          *
      ****************************************************************
       7125-WRITE-PSMP-QUEUE.

           EXEC CICS WRITEQ TS
                     QUEUE (PSMP-QUEUE-NAME)
                     FROM  (PSMP-QUEUE-DATA)
                     ITEM  (PSMP-QUEUE-ITEM)
                     LENGTH(PSMP-QUEUE-LENGTH)
           END-EXEC
           EJECT

      ****************************************************************
      * 7150-REWRITE-PSMP-QUEUE.  WRITES TO THE R3MJ TS QUEUE.       *
      ****************************************************************

       7150-REWRITE-PSMP-QUEUE.

           EXEC CICS WRITEQ TS
                     QUEUE (PSMP-QUEUE-NAME)
                     FROM  (PSMP-QUEUE-DATA)
                     ITEM  (PSMP-QUEUE-ITEM)
                     LENGTH(PSMP-QUEUE-LENGTH)
                     REWRITE
           END-EXEC

       7175-READ-PSMP-QUEUE.

           EXEC CICS READQ TS
                     QUEUE (PSMP-QUEUE-NAME)
                     INTO  (PSMP-QUEUE-DATA)
                     ITEM  (PSMP-QUEUE-ITEM)
                     LENGTH(PSMP-QUEUE-LENGTH)
                     NOHANDLE
           END-EXEC


      ****************************************************************
      * 7200-DELETE-EZ00-QUEUE. DELETES EZ00 QUEUE                   *
      ****************************************************************
       7200-DELETE-EZ00-QUEUE.

           EXEC CICS DELETEQ TS
                     QUEUE (EZ00-QUEUE-NAME)
                     NOHANDLE
           END-EXEC


      ****************************************************************
      * 7225-WRITE-EZ00-QUEUE. WRITES EZ00 QUEUE                     *
      ****************************************************************
       7225-WRITE-EZ00-QUEUE.

           MOVE +1                     TO EZ00-QUEUE-ITEM

           EXEC CICS WRITEQ TS
                     QUEUE  (EZ00-QUEUE-NAME)
                     FROM   (EZ00-QUEUE-DATA)
                     ITEM   (EZ00-QUEUE-ITEM)
                     LENGTH (EZ00-QUEUE-LENGTH)
           END-EXEC

      *****************************************************************
      * 7500-DELETE-TCAU-QUEUE - DELETES THE TCAU TEMP STORAGE QUEUE. *
      *****************************************************************

       7500-DELETE-TCAU-QUEUE.

           EXEC CICS DELETEQ TS
                     QUEUE(TCAU-QUEUE-NAME)
                     NOHANDLE
           END-EXEC
           EJECT


      *****************************************************************
      * 7520-WRITE-TCAU-QUEUE - DELETES THE TCAU TEMP STORAGE QUEUE. *
      *****************************************************************

       7520-WRITE-TCAU-QUEUE.

           MOVE +1                     TO TCAU-QUEUE-ITEM

           EXEC CICS WRITEQ TS
                     QUEUE  (TCAU-QUEUE-NAME)
                     FROM   (TCAU-QUEUE-DATA)
                     LENGTH (TCAU-QUEUE-LENGTH)
                     ITEM   (TCAU-QUEUE-ITEM)
           END-EXEC


      *****************************************************************
      * 7600-DELETE-R20A-QUEUE - DELETES THE R20A TEMP STORAGE QUEUE. *
      *****************************************************************

       7600-DELETE-R20A-QUEUE.

           EXEC CICS DELETEQ TS
                     QUEUE(R20A-QUEUE-NAME)
                     NOHANDLE
           END-EXEC
           EJECT


      ****************************************************************
      * 7620-WRITE-R20A-QUEUE - WRITES THE R20A QUEUE.               *
      ****************************************************************
       7620-WRITE-R20A-QUEUE.

           MOVE +1                     TO R20A-QUEUE-ITEM

           EXEC CICS WRITEQ TS
                     QUEUE   (R20A-QUEUE-NAME)
                     FROM    (R20A-QUEUE-DATA)
                     ITEM    (R20A-QUEUE-ITEM)
                     LENGTH  (R20A-QUEUE-LENGTH)
           END-EXEC
           EJECT


17009 ****************************************************************
17009 * 7800-CHECK-SECURITY - CHECKS TABLE TO SEE IF OPID ON IT.     *
17009 ****************************************************************
17009 *7800-CHECK-SECURITY.
17009 *
17009 *    FOR FIRST 1 OPF-WHOLE-REC
17009 *    WHERE (OPF-CATEGORY-CD = 'PGA'   AND
17009 *           OPF-DATA        = WS-OPID)
17009 *
17009 *        MOVE 'Y'                TO PS00-SECURITY-SW
17009 *
17009 *    WHEN NONE
17009 *        MOVE 'N'                TO PS00-SECURITY-SW
17009 *    WHEN ERROR
17009 *        MOVE 'OPF'              TO CALL-ZAX33-TABLE
17009 *        MOVE '7800 FOR'         TO CALL-ZAX33-FUNCTION
17009 *        MOVE WS-OPID            TO CALL-ZAX33-KEY-VAL
17009 *        MOVE OPF-WHOLE-REC-RA-STATUS-CODE
17009 *                                TO CALL-ZAX33-P-RET-CODE
17009 *        MOVE OPF-WHOLE-REC-RA-UPDATE
17009 *                                TO CALL-ZAX33-S-RET-CODE
17009 *        DO 9900-FREE-SET
17009 *    ENDFOR

           EJECT


      ****************************************************************
      * 7900-GET-KEY-PC1 - GETS THE GKT FOR PC1                      *
      ****************************************************************
       7900-GET-KEY-PC1.

           INITIALIZE CALL-ZAX21-DATA

           MOVE 'PGA-CORRECTIONS-HDR          '
                                       TO CALL-ZAX21-GKT-KEY

           EXEC CICS LINK
                     PROGRAM ('ZA21')
                     COMMAREA(CALL-ZAX21-DATA)
                     LENGTH  (ZAX21-LENGTH)
           END-EXEC

           IF CALL-ZAX21-P-RET-CODE > SPACES
               MOVE 'GKT'              TO CALL-ZAX33-TABLE
               MOVE CALL-ZAX21-FUNCTION
                                       TO CALL-ZAX33-FUNCTION
               MOVE CALL-ZAX21-GKT-KEY TO CALL-ZAX33-KEY-VAL
               MOVE CALL-ZAX21-P-RET-CODE
                                       TO CALL-ZAX33-P-RET-CODE
               MOVE CALL-ZAX21-S-RET-CODE
                                       TO CALL-ZAX33-S-RET-CODE
               MOVE 'PS01'             TO CALL-ZAX33-PROGRAM
               DO 9900-FREE-SET
           ELSE
               MOVE CALL-ZAX21-LAST-KEY-USED
                                       TO WS-LAST-GKT-KEY-N
           ENDIF

           EJECT


      ****************************************************************
      * 8000-SEND-MAP - ISSUES ERROR MESSAGE IF REQUIRED AND SENDS   *
      *  MAP PSM011 TO THE USER.                                     *
      ****************************************************************
       8000-SEND-MAP.

           IF PS00-FROM-APP22-SW = 'Y'
              MOVE PROT-ASKIP          TO RELNUMA
              MOVE PROT-ASKIP-DRK      TO PF9LITA
           ENDIF

           MOVE PROT-ASKIP-DRK      TO PF12LITA

           MOVE PROT-ASKIP-DRK         TO PF2LITA
           MOVE PROT-ASKIP-DRK         TO PF6LITA

           MOVE SPACES                 TO MSGO

           IF WS-MSG-KEY = ZEROES
              IF TCTUA-JOB-FLOW = '0'
                 MOVE -1                  TO RELNUML
              ELSE
                 MOVE -1                  TO SELLNEL
              ENDIF
           ENDIF

           IF WS-MSG-KEY GREATER THAN ZEROES
               DO 9901-READ-DISMSG
           ENDIF

           IF WS-MSG-KEY = 00997
               MOVE WS-IN-USE-MSG      TO MSGO
               MOVE PROT-BRT-PEN       TO MSGA
           ENDIF

           DO 7025-REWRITE-PS00-QUEUE

           IF TCTUA-JOB-FLOW = '0' OR '2' OR '3'
               MOVE '1'                TO TCTUA-JOB-FLOW
               EXEC CICS SEND
                         MAP('PSM011')
                         FROM(PSM011I)
                         CURSOR
                         ERASE
               END-EXEC
           ELSE
               EXEC CICS SEND
                         MAP('PSM011')
                         FROM(PSM011I)
                         DATAONLY
                         CURSOR
               END-EXEC
           ENDIF

           EXEC CICS RETURN
                     TRANSID  ('PS01')
           END-EXEC

           GOBACK
           EJECT

      *****************************************************************
      * 8200-RECEIVE-MAP-PSM011 - RECEIVES MAP DQM011 INTO WORKING    *
      * STORAGE DSECT PSM011I.                                        *
      *****************************************************************
       8200-RECEIVE-MAP-PSM011.

           EXEC CICS RECEIVE
                     MAP('PSM011')
           END-EXEC
           EJECT

      *****************************************************************
      * 8500-XCTL-TO-NEXT-PGM - TRANSFERS CONTROL TO THE REQUESTED    *
      * PROGRAM IN WS-XCTL-TRAN                                       *
      *****************************************************************
       8500-XCTL-TO-NEXT-PGM.

           DO 6005-CHECK-PC1-AND-PC2

           EXEC CICS XCTL
                     PROGRAM(WS-XCTL-TRAN)
           END-EXEC
           EJECT

      *****************************************************************
      * 9900-FREE-SET - CALLED WHEN AN ERROR OCCURS WHILE PERFORMING  *
      * A DATABASE OPERATION.  ALL DATAVIEWS ARE FREE SET AND THE     *
      * ERROR ROUTINE IS CALLED.                                      *
      *****************************************************************
       9900-FREE-SET.

           DO 9999-UNEXPECTED-DB-RET-CODE

-INC ZAX17PDD                                                                  %
