# PS01 → EZ73 DEA Processing Flow

## System Architecture Diagram

```mermaid
flowchart TD
    Start([User Enters Entry Number in PS01]) --> ValidateEntry{Entry Validation<br/>5110-READ-TRI}
    
    ValidateEntry -->|Check TRI| HasTRI{TRI Record<br/>Exists?}
    HasTRI -->|Yes| LoadPS01[Load PS01 Display Screen]
    HasTRI -->|No| CheckENT{ENT Record<br/>RELEASE-PROC-CD<br/>= 'BCS' or 'CS'?}
    CheckENT -->|Yes| LoadPS01
    CheckENT -->|No| Error1[Display Error 05443:<br/>Entry Must Be Complete]
    
    LoadPS01 --> ReadTables[Read Database Tables:<br/>- Q37 DEA records<br/>- CIC Invoice<br/>- CIL Line Items<br/>- CIT Tariff Lines]
    
    ReadTables --> BuildQueue[Build PSMP Queue<br/>Display PGA Lines]
    
    BuildQueue --> DisplayScreen[Display PS01 Screen<br/>Show All PGA Lines]
    
    DisplayScreen --> UserSelect{User Selects<br/>Line with<br/>PGA='DEA'?}
    
    UserSelect -->|No| DisplayScreen
    UserSelect -->|Yes| DEAProcess[3600-PGA-DEA-PROCESSING]
    
    DEAProcess --> CheckQ37{Q37 Records<br/>Exist?<br/>0380-CHECK-FOR-Q37}
    
    CheckQ37 -->|No| DisplayScreen
    CheckQ37 -->|Yes| ReadCIT[Read CIT Tariff Table<br/>Get Tariff Info]
    
    ReadCIT --> CheckDE1{Check for<br/>DE1 PGA Code<br/>in TRF-VL-PGA<br/>Array?}
    
    CheckDE1 -->|Found DE1| SetFlag1[EZ00-EZ73-PGA-REQUIRED-FLAG = 'M']
    CheckDE1 -->|Not Found| SetFlag2[Continue Without Flag]
    
    SetFlag1 --> ReadCIL
    SetFlag2 --> ReadCIL[Read CIL Invoice Line<br/>Get Product Info]
    
    ReadCIL --> ReadCPR[Read CPR Product Table<br/>Get Product Description]
    
    ReadCPR --> ReadQ37[Read Q37 DEA Table<br/>Get DEA-Specific Data]
    
    ReadQ37 --> CheckInv{Invoice ID<br/>= 0000001?}
    
    CheckInv -->|Yes| GetTCW[Call 2970-GET-TCW<br/>Get Actual Invoice Seq]
    CheckInv -->|No| PopulateQueue
    
    GetTCW --> PopulateQueue[Populate EZ00 Queue:<br/>7225-WRITE-EZ00-QUEUE]
    
    PopulateQueue --> SetMode{PS00-MODE<br/>= 'E'?}
    
    SetMode -->|Edit Mode| SetEdit[EZ00-MODE = 'E'<br/>EZ00-XCTL-JOB-FLOW = '2']
    SetMode -->|Display Mode| SetDisplay[EZ00-MODE = 'D'<br/>EZ00-XCTL-JOB-FLOW = '3']
    
    SetEdit --> SetControl
    SetDisplay --> SetControl[Set Control Info:<br/>- PARENT-TABLE-CD = 'Q37'<br/>- RETURN-TRANS-ID = 'PS01'<br/>- ESCAPE-TRANS-ID = 'PS01']
    
    SetControl --> Transfer[WS-XCTL-TRAN = 'EZ73'<br/>8500-XCTL-TO-NEXT-PGM]
    
    Transfer --> EZ73[EZ73 Program<br/>Processes DEA Requirements]
    
    EZ73 --> ReturnCheck{Job Flow?}
    
    ReturnCheck -->|Job Flow '2'<br/>Edit Mode| Rebuild[Return to PS01<br/>Delete & Rebuild Queues<br/>Position on Prior Page]
    ReturnCheck -->|Job Flow '3'<br/>Display Mode| Redisplay[Return to PS01<br/>Redisplay Current Page]
    
    Rebuild --> DisplayScreen
    Redisplay --> DisplayScreen
    
    style Start fill:#e1f5e1
    style EZ73 fill:#fff4e1
    style Error1 fill:#ffe1e1
    style Transfer fill:#e1e5ff
    style ValidateEntry fill:#ffe1f5
    style UserSelect fill:#ffe1f5
    style CheckQ37 fill:#ffe1f5
    style CheckDE1 fill:#ffe1f5
    style SetMode fill:#ffe1f5
    style ReturnCheck fill:#ffe1f5
```

## EZ00 Queue Data Map

```mermaid
flowchart LR
    subgraph PS01_Data[PS01 Processing Data]
        PS_KEY[PS00-PROCESS-KEY]
        PS_ENT[PS00-KEY-ENT]
        PS_PROC[PSMP-PS01-PROCESS-KEY]
        PS_INV[PSMP-PS01-INV-ID]
        PS_TAR[PSMP-PS01-TARIFF-NO]
        PS_MARK[PSMP-PS01-ITEMS-MARKED]
    end
    
    subgraph DB_Data[Database Table Data]
        CIT_TAR[CIT-TARIFF-NO]
        TRF_DESC[TRF-V1-DSCRPT]
        TRF_PGA[TRF-VL-PGA Array]
        CIL_OWNER[CIL-PBW-ID]
        CIL_PROD[CIL-PROD-ID]
        CIL_VER[CIL-VERSION-CONTROL-CPR]
        CPR_DESC[CPR-PROD-DESC]
        Q37_DESC[Q37-PROD-DESC-2]
        Q37_FLAG[Q37-FORCED-FLAG]
    end
    
    subgraph EZ00_Queue[EZ00 Queue Structure]
        EZ_TAR[EZ00-KEY-TAR]
        EZ_TDESC[EZ00-TARIFF-DESC]
        EZ_PGA[EZ00-EZ73-PGA-REQUIRED-FLAG]
        EZ_OWN[EZ00-PDB-OWNER]
        EZ_PROD[EZ00-PROD-ID /<br/>EZ00-PDB-PART-NBR]
        EZ_PVER[EZ00-PDB-PROD-VER]
        EZ_PDESC[EZ00-PROD-DESC]
        EZ_PDESC2[EZ00-PROD-DESC-2]
        EZ_FORCE[EZ00-EZ73-FORCED-FLAG]
        EZ_MODE[EZ00-MODE]
        EZ_FLOW[EZ00-XCTL-JOB-FLOW]
        EZ_PARENT[EZ00-PARENT-TABLE-CD]
        EZ_RET[EZ00-RETURN-TRANS-ID]
    end
    
    PS01_Data --> EZ00_Queue
    DB_Data --> EZ00_Queue
    
    CIT_TAR -.-> EZ_TAR
    TRF_DESC -.-> EZ_TDESC
    TRF_PGA -.DE1 Check.-> EZ_PGA
    CIL_OWNER -.-> EZ_OWN
    CIL_PROD -.-> EZ_PROD
    CIL_VER -.-> EZ_PVER
    CPR_DESC -.-> EZ_PDESC
    Q37_DESC -.-> EZ_PDESC2
    Q37_FLAG -.-> EZ_FORCE
    
    style EZ00_Queue fill:#fff4e1
    style PS01_Data fill:#e1f5e1
    style DB_Data fill:#e1e5ff
```

## Database Table Relationships

```mermaid
erDiagram
    SEA ||--o{ Q37 : "has DEA records"
    SEA ||--|| TRI : "validated by"
    SEA ||--|| ENT : "or validated by"
    Q37 ||--|| CIT : "references tariff"
    CIT ||--|| TRF : "tariff details"
    Q37 ||--|| CIL : "references line"
    CIL ||--|| CPR : "product info"
    
    SEA {
        int SEA-KEY-ENT PK
        int SEA-KEY-SHP
        string SEA-SHIPMENT-TYPE-CD
    }
    
    Q37 {
        int Q37-KEY-SHP FK
        int Q37-KEY-DEA PK
        int Q37-KEY-CIT FK
        int Q37-INV-ID
        int Q37-LINE-ID
        string Q37-PGA-LINE-STATUS-CD
        string Q37-DISCLAIMED-CD
        string Q37-PROD-DESC-2
        string Q37-FORCED-FLAG
    }
    
    TRI {
        int TRI-KEY-TRI PK
        int TRI-KEY-ENT
    }
    
    ENT {
        int ENT-KEY-ENT PK
        string ENT-RELEASE-PROC-CD
    }
    
    CIT {
        int CIT-KEY-CIT PK
        string CIT-TARIFF-NO
    }
    
    TRF {
        string TRF-TARIFF-NO PK
        string TRF-V1-DSCRPT
        string TRF-VL-PGA
    }
    
    CIL {
        int CIL-LINE-ID PK
        string CIL-PBW-ID
        string CIL-PROD-ID
        string CIL-VERSION-CONTROL-CPR
    }
    
    CPR {
        string CPR-PROD-ID PK
        string CPR-PROD-DESC
    }
```

## Validation Flow Sequence

```mermaid
sequenceDiagram
    actor User
    participant PS01
    participant TRI_Table
    participant ENT_Table
    participant Q37_Table
    participant EZ73
    
    User->>PS01: Enter Entry Number
    PS01->>TRI_Table: Read TRI Record for Entry
    
    alt TRI Record Exists
        TRI_Table-->>PS01: TRI-KEY-TRI Found
        PS01->>PS01: Validation PASSED
    else No TRI Record
        TRI_Table-->>PS01: Not Found
        PS01->>ENT_Table: Read ENT Record
        alt ENT has BCS or CS
            ENT_Table-->>PS01: RELEASE-PROC-CD = 'BCS'/'CS'
            PS01->>PS01: Validation PASSED
        else Invalid ENT
            ENT_Table-->>PS01: Invalid or Not Found
            PS01-->>User: Error 05443: Entry Must Be Complete
        end
    end
    
    PS01->>Q37_Table: Read Q37 DEA Records
    Q37_Table-->>PS01: Return DEA Lines
    PS01-->>User: Display PGA Lines
    
    User->>PS01: Select DEA Line
    PS01->>PS01: Populate EZ00 Queue
    PS01->>EZ73: Transfer Control (XCTL)
    EZ73->>EZ73: Process DEA Requirements
    EZ73->>PS01: Return Control
    PS01-->>User: Display Updated Screen
```

## How to View This Diagram

1. **GitHub/GitLab**: Push this file and view it - Mermaid renders automatically
2. **VS Code**: Install "Markdown Preview Mermaid Support" extension
3. **Online**: Copy the mermaid code blocks and paste at [mermaid.live](https://mermaid.live)
4. **Obsidian/Notion**: Most markdown tools support Mermaid natively

## Legend

- **Green boxes**: Entry/start points
- **Yellow boxes**: External program calls (EZ73)
- **Red boxes**: Error conditions
- **Blue boxes**: Control transfer points
- **Pink diamonds**: Decision points
