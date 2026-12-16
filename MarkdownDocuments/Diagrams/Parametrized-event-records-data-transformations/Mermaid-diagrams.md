
## Design

```mermaid

%%{init: {"theme": "dark", "themeVariables": {"background": "#171717", "lineColor": "#B0B0B0", "edgeLabelBackground": "#262626"}}}%%
flowchart LR
    %% Specifications
    DS[/Data specification/]
    CS[/Computations<br/>specification/]
    OI[/Outliers identifier/]

    %% Main workflow
    GD[Get event and entity<br/>data in long form]
    IC[Ingest computations<br/>specifications]
    GR[Group records by<br/>entity ID and variable]
    TS[Make time series<br/>for each group]
    OB[Find outlier<br/>boundaries per<br/>variable]
    AG[Aggregate the time<br/>series according to<br/>the computation<br/>specifications]
    NM[Normalize the time<br/>series according to<br/>the computation<br/>specifications]

    %% Data tables
    EA[(Entity attributes<br/>data)]
    LA[(Location attributes<br/>data)]
    ER[(Event records<br/>data)]
    VA[(Variable attributes<br/>data)]

    %% Data schemas
    EAS@{ shape: doc, label: "EntityID, Attribute, Value" }
    LAS@{ shape: doc, label: "LocationID, Attribute, Value" }
    ERS@{ shape: doc, label: "EntityID, LocationID, ObservationTime, Variable, Value" }
    VAS@{ shape: doc, label: "Variable, Unit, Description" }

    %% Results and additional computations
    CM[Make EntityID vs time<br/>interval contingency<br/>matrices]
    GTS[Get time series]
    GCM[Get contingency<br/>matrices]

    %% Specification dependencies
    DS --> GD
    CS --> IC
    OI --> OB

    %% Main execution workflow
    GD --> IC
    IC --> GR
    GR --> TS
    TS --> AG
    AG --> NM

    %% Outlier processing
    TS --> OB
    OB --> AG

    %% Data dependencies
    GD <-.-> EA
    GD <-.-> LA
    GD <-.-> ER
    GD <-.-> VA

    %% Data schema associations
    EA -.- EAS
    LA -.- LAS
    ER -.- ERS
    VA -.- VAS

    %% Results extraction
    AG --> CM
    NM --> CM
    AG --> GTS
    NM --> GTS
    CM --> GCM

    %% Dark-mode styling
    classDef specification fill:#51451B,stroke:#D9BC56,color:#FFF0B3,stroke-width:1.5px
    classDef data fill:#164E52,stroke:#56BFC5,color:#D5F5F6,stroke-width:1.5px
    classDef ingestion fill:#185C63,stroke:#65D5DC,color:#E0FFFF,stroke-width:1.5px
    classDef workflow fill:#30343B,stroke:#9199A6,color:#EEEEEE,stroke-width:1.5px
    classDef schema fill:#292D33,stroke:#828A96,color:#D5DAE2,stroke-width:1px
    classDef result fill:#354B20,stroke:#A3CC63,color:#E4F5C5,stroke-width:1.5px

    class DS,CS,OI specification
    class EA,LA,ER,VA data
    class GD,IC ingestion
    class GR,TS,OB,AG,NM,CM workflow
    class EAS,LAS,ERS,VAS schema
    class GTS,GCM result

    linkStyle default stroke:#B0B0B0,stroke-width:1.5px
```

----

## Repeated execution

```mermaid
%%{init: {"theme": "dark", "themeVariables": {"background": "#171717", "lineColor": "#B0B0B0", "edgeLabelBackground": "#262626"}}}%%
flowchart LR
    ERD[(Event records data)]
    SPLIT[Split data into training<br/>and testing parts]
    TRAIN[(Event records<br/>training data)]
    TEST[(Event records<br/>test data)]

    SPEC@{ shape: doc, label: "Computation<br/>specification" }

    ERT1[[ERTMon<br/>pipeline<br/>workflow]]
    CM[Contingency<br/>matrix]
    CT[[Classifier training]]
    NV[(Normalization<br/>values)]

    ERT2[[ERTMon<br/>pipeline workflow<br/>for test data]]
    CTEST[[Classifier testing]]
    TR([Test results])

    SAT{Satisfactory<br/>results?}
    PARAM[Select new<br/>parametrization]

%% Main workflow
    SPLIT --> ERT1
    ERT1 --> CT
    CT --> ERT2
    ERT2 --> CTEST
    CTEST --> TR

%% Data and specification dependencies
    ERD -.-> SPLIT
    SPLIT -.-> TRAIN
    SPLIT -.-> TEST

    TRAIN -.-> ERT1
    TEST -.-> ERT2

    SPEC -.-> ERT1
    SPEC -.-> ERT2

    ERT1 -.-> CM
    CM -.-> CT

    ERT1 -.-> NV
    NV -.-> ERT2

%% Evaluation and repeated execution
    TR --> SAT
    SAT -->|Yes| TR
    SAT -->|No| PARAM
    PARAM --> ERT1
    PARAM -.-> SPEC

%% Dark-mode styling
    classDef data fill:#164E52,stroke:#56BFC5,color:#D5F5F6,stroke-width:1.5px
    classDef input fill:#193F55,stroke:#64A9CC,color:#D5EDF9,stroke-width:1.5px
    classDef process fill:#633A22,stroke:#E99B61,color:#FFE0C2,stroke-width:1.5px
    classDef workflow fill:#30343B,stroke:#9199A6,color:#EEEEEE,stroke-width:1.5px
    classDef result fill:#51451B,stroke:#D9BC56,color:#FFF0B3,stroke-width:1.5px

    class TRAIN,TEST,CM,NV data
    class ERD input
    class SPLIT,CT,CTEST process
    class ERT1,ERT2,PARAM,SAT workflow
    class SPEC,TR result

    linkStyle default stroke:#B0B0B0,stroke-width:1.5px

```