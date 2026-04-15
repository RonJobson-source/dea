# PS01 - PGA Display Selection

## Purpose

This program displays all lines with PGA (Partner Government Agency) data for customs/import-export shipments.

## Environment

- CICS transaction processing program
- Uses Datacom database
- Written by Ryan Brooks in July 2016
- Last modified 11/26/25 for filer code changes

## Main Functionality

### 1. Display PGA Data

Retrieves and displays all Partner Government Agency records associated with a specific entry/shipment number

### 2. Multiple Agency Support

Handles data from numerous PGAs, including:

- FDA (Food and Drug Administration) - Q19
- TTB (Alcohol and Tobacco Tax and Trade Bureau) - Q20
- APHIS (Animal and Plant Health Inspection Service) - Q21
- DEA (Drug Enforcement Administration) - Q37
- FWS (Fish and Wildlife Service) - Q35
- NMFS (National Marine Fisheries Service) - Q45, Q47
- EPA (Environmental Protection Agency) - Q48
- CPSC (Consumer Product Safety Commission) - Q50
- And many others (Q01, Q07, Q08, Q10, Q15, Q16, Q29-Q33, Q39, Q46)

### 3. User Navigation

Allows users to:

- View paginated lists of PGA requirements
- Select specific PGA records for detailed viewing/editing
- Transfer control to specialized "EZ" series programs (EZ11, EZ29, etc.) for specific agency processing

### 4. Data Management

- Builds queues (PSMP) to manage display data
- Reads from multiple database tables (CIC, CIL, CIT, CPR, TRI, SEA, PC1, PC2, etc.)
- Handles both display and edit modes

## EZ73 Transfer Control Flow (DEA Processing)

### Conditions Required

#### 1. Entry Validation (Must Pass Before Loading)
- **TRI table record** must exist for the entry, **OR**
- **ENT table** must have `ENT-RELEASE-PROC-CD` = **'BCS'** or **'CS '**
  - Validated in routine `5110-READ-TRI` (ps01.cbl:8697-8722)
  - If TRI record not found AND ENT release code is not 'BCS' or 'CS ', error 05443 is displayed: "ENTRY MUST BE COMPLETE OR HELD FROM VALIDATION SCREEN R30LM1"
  - This check happens at initialization (line 596) and when entering a new entry number (line 4818)

#### 2. User Selection
- User must select a line on the PS01 screen where the PGA code = **'DEA'** (Drug Enforcement Administration)
- This triggers routine `3600-PGA-DEA-PROCESSING` (ps01.cbl:4916-4917)

#### 3. Database Records
- **Q37 table records** must exist for the shipment
  - Records are retrieved by shipment number in routine `0380-CHECK-FOR-Q37`
  - The Q37 table stores DEA-specific data

#### 4. Optional Tariff Code Validation
- The program checks if the tariff has PGA code **'DE1'** in any of the 20 tariff PGA slots
- If found, sets `EZ00-EZ73-PGA-REQUIRED-FLAG` to **'M'** (ps01.cbl:7611-7612)

### Input Data Required

The following data is populated into the **EZ00-QUEUE** before transferring control:

#### From PS01 Processing:
- `PS00-PROCESS-KEY` - Current process key
- `PS00-KEY-ENT` - Entry number
- `PSMP-PS01-PROCESS-KEY(WS-SUB)` - Selected line's process key
- `PSMP-PS01-INV-ID(WS-SUB)` - Invoice ID
- `PSMP-PS01-TARIFF-NO(WS-SUB)` - Tariff number
- `PSMP-PS01-ITEMS-MARKED(WS-SUB)` - Number of items marked

#### From Database Tables:

**CIT (Tariff Line):**
- `CIT-TARIFF-NO` → `EZ00-KEY-TAR`
- `TRF-V1-DSCRPT` → `EZ00-TARIFF-DESC` (Tariff description)
- `TRF-VL-PGA` array is scanned for 'DE1' code

**CIL (Invoice Line):**
- `CIL-PBW-ID` → `EZ00-PDB-OWNER` (Owner ID)
- `CIL-PROD-ID` → `EZ00-PROD-ID` OR `EZ00-PDB-PART-NBR` (Product ID)
- `CIL-VERSION-CONTROL-CPR` → `EZ00-PDB-PROD-VER` (Product version)

**CPR (Product):**
- `CPR-PROD-DESC` → `EZ00-PROD-DESC` (Product description)

**Q37 (DEA-specific data):**
- `Q37-PROD-DESC-2` → `EZ00-PROD-DESC-2` (if exists, alternative product description)
- `Q37-FORCED-FLAG` → `EZ00-EZ73-FORCED-FLAG`

**TCW (if invoice ID = 0000001):**
- Calls `2970-GET-TCW` to get the actual invoice sequence number
- `CALL-ZAX91-INV-SEQ` → `EZ00-INV-SEQ-NO`

#### Mode Settings:

**Edit Mode** (if `PS00-MODE-INDICATOR = 'E'`):
- `EZ00-MODE` = 'E'
- `EZ00-XCTL-JOB-FLOW` = '2' (rebuild queues on return)

**Display Mode** (otherwise):
- `EZ00-MODE` = 'D'  
- `EZ00-XCTL-JOB-FLOW` = '3' (redisplay current page on return)

#### Control Information:
- `EZ00-PARENT-TABLE-CD` = 'Q37'
- `EZ00-RETURN-TRANS-ID` = 'PS01'
- `EZ00-ESCAPE-TRANS-ID` = 'PS01'
- `EZ00-XCTL-PROG-ID` = 'PS01'
- `TCTUA-JOB-FLOW` = '0'

### Transfer Execution

After all data is loaded into the EZ00 queue (via routine `7225-WRITE-EZ00-QUEUE`), the program:

1. Sets `WS-XCTL-TRAN` = **'EZ73'** (ps01.cbl:7627)
2. Calls `8500-XCTL-TO-NEXT-PGM` to perform the CICS transfer control
3. EZ73 program processes the DEA-specific requirements for the selected line item

### Return Flow

When EZ73 completes processing:

- **Job Flow '2' (Edit Mode)**: Returns to PS01, deletes and rebuilds all queues, positions user on the page they were on prior to transfer
- **Job Flow '3' (Display Mode)**: Returns to PS01, redisplays the current page using existing queue data

### Database Queries to Find Test Entries

To find entries that will trigger the EZ73 DEA processing path, use the following simplified queries (2 tables max per query):

#### Workflow 1: Find Basic DEA Entry (SIMPLEST)

**Step 1: Find DEA records**
```sql
-- Get shipment numbers with DEA data
SELECT Q37-KEY-SHP, Q37-KEY-DEA, Q37-INV-ID, Q37-LINE-ID
FROM Q37
WHERE Q37-KEY-SHP > 0
LIMIT 10;
```
*Save the Q37-KEY-SHP values (shipment numbers)*

**Step 2: Get entry numbers from shipments**
```sql
-- Get entry number from shipment (use shipment# from Step 1)
SELECT SEA-KEY-ENT, SEA-KEY-SHP, SEA-SHIPMENT-TYPE-CD
FROM SEA
WHERE SEA-KEY-SHP = [shipment# from Step 1]
  AND SEA-SHIPMENT-TYPE-CD = 'TGI';
```
*Save the SEA-KEY-ENT value (entry number)*

**Step 3: Check TRI validation**
```sql
-- Check if entry has TRI record (use entry# from Step 2)
SELECT TRI-KEY-TRI, TRI-KEY-ENT
FROM TRI
WHERE TRI-KEY-TRI = [entry# from Step 2];
```
*If this returns a record, validation PASSES - use this entry number in PS01*

**Step 4: Check ENT validation (only if Step 3 found no TRI record)**
```sql
-- Check ENT release code (use entry# from Step 2)
SELECT ENT-KEY-ENT, ENT-RELEASE-PROC-CD
FROM ENT
WHERE ENT-KEY-ENT = [entry# from Step 2]
  AND (ENT-RELEASE-PROC-CD = 'BCS' OR ENT-RELEASE-PROC-CD = 'CS ');
```
*If this returns a record, validation PASSES - use this entry number in PS01*

---

#### Workflow 2: Find DEA Entry With Validation (RECOMMENDED)

**Step 1: Get shipments with Q37 and entry info**
```sql
-- Join Q37 and SEA to get entry numbers
SELECT SEA-KEY-ENT, SEA-KEY-SHP, Q37-KEY-DEA, Q37-INV-ID, Q37-LINE-ID
FROM SEA
INNER JOIN Q37 ON SEA-KEY-SHP = Q37-KEY-SHP
WHERE SEA-SHIPMENT-TYPE-CD = 'TGI'
LIMIT 50;
```
*Save the SEA-KEY-ENT values (entry numbers)*

**Step 2: Check which entries have TRI records**
```sql
-- Check TRI validation (use entry# from Step 1)
SELECT TRI-KEY-TRI
FROM TRI
WHERE TRI-KEY-TRI IN ([entry numbers from Step 1]);
```
*Entries found here PASS validation - use these in PS01*

**Step 3: For entries NOT found in Step 2, check ENT**
```sql
-- Check ENT validation (use entries NOT found in Step 2)
SELECT ENT-KEY-ENT, ENT-RELEASE-PROC-CD
FROM ENT
WHERE ENT-KEY-ENT IN ([entries NOT in TRI from Step 2])
  AND (ENT-RELEASE-PROC-CD = 'BCS' OR ENT-RELEASE-PROC-CD = 'CS ');
```
*Entries found here also PASS validation - use these in PS01*

---

#### Workflow 3: Find DEA Entry With DE1 Tariff Code (ADVANCED)

**Step 1: Find tariffs with DE1 PGA code**
```sql
-- Get tariff numbers with DE1 code
SELECT TARIFF-NO, TRF-VL-PGA
FROM TRF
WHERE TRF-VL-PGA LIKE '%DE1%'
LIMIT 20;
```
*Save the TARIFF-NO values*

**Step 2: Find Q37 records with those tariffs**
```sql
-- Join Q37 and CIT to match tariffs
SELECT Q37-KEY-SHP, Q37-KEY-DEA, Q37-KEY-CIT, CIT-TARIFF-NO
FROM Q37
INNER JOIN CIT ON Q37-KEY-CIT = CIT-KEY-CIT
WHERE CIT-TARIFF-NO IN ([tariff numbers from Step 1])
LIMIT 20;
```
*Save the Q37-KEY-SHP values (shipment numbers)*

**Step 3: Get entry numbers from those shipments**
```sql
-- Get entry numbers from shipments
SELECT SEA-KEY-ENT, SEA-KEY-SHP
FROM SEA
WHERE SEA-KEY-SHP IN ([shipment numbers from Step 2])
  AND SEA-SHIPMENT-TYPE-CD = 'TGI';
```
*Save the SEA-KEY-ENT values (entry numbers)*

**Step 4: Validate with TRI**
```sql
-- Check TRI validation
SELECT TRI-KEY-TRI
FROM TRI
WHERE TRI-KEY-TRI IN ([entry numbers from Step 3]);
```
*Entries found here PASS - use in PS01*

**Step 5: Validate remaining with ENT (if Step 4 didn't find all)**
```sql
-- Check ENT validation for entries not in TRI
SELECT ENT-KEY-ENT, ENT-RELEASE-PROC-CD
FROM ENT
WHERE ENT-KEY-ENT IN ([entries NOT found in Step 4])
  AND (ENT-RELEASE-PROC-CD = 'BCS' OR ENT-RELEASE-PROC-CD = 'CS ');
```
*Entries found here also PASS - use in PS01*

---

#### Quick Reference: Single-Step Lookups

**Just find ANY DEA shipment:**
```sql
SELECT Q37-KEY-SHP FROM Q37 LIMIT 1;
```

**Get entry from shipment:**
```sql
SELECT SEA-KEY-ENT FROM SEA 
WHERE SEA-KEY-SHP = [shipment#] AND SEA-SHIPMENT-TYPE-CD = 'TGI';
```

**Check if entry is valid (TRI):**
```sql
SELECT TRI-KEY-TRI FROM TRI WHERE TRI-KEY-TRI = [entry#];
```

**Check if entry is valid (ENT backup):**
```sql
SELECT ENT-RELEASE-PROC-CD FROM ENT 
WHERE ENT-KEY-ENT = [entry#] 
  AND (ENT-RELEASE-PROC-CD = 'BCS' OR ENT-RELEASE-PROC-CD = 'CS ');
```

**Important Notes:**
- All workflows include **TRI/ENT validation** steps to ensure entries will pass the `5110-READ-TRI` validation
- An entry must have either:
  - A **TRI record** (entry is in the database), OR
  - An **ENT record** with `RELEASE-PROC-CD = 'BCS'` or `'CS '` (Broker Clearance System or Clearance System)
- Without passing this validation, PS01 will display error 05443: "ENTRY MUST BE COMPLETE OR HELD FROM VALIDATION SCREEN R30LM1"
- **Workflow 1** is simplest for quick testing - finds any valid DEA entry
- **Workflow 2** is recommended for production use - pre-validates entries before testing
- **Workflow 3** exercises the complete EZ73 code path including the 'DE1' tariff validation loop (ps01.cbl:7610-7615)
- All queries are limited to 2-table joins to work with dqry tool limitations

## Summary

This is a central navigation/selection program in what appears to be a larger customs entry processing system.
