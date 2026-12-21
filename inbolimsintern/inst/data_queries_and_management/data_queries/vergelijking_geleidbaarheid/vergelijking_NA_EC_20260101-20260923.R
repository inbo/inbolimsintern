library(inbolimsintern)
library(tidyverse)
library(DBI)
library(readxl)

conn <- limsdb_connect()
qry <- "
SELECT 
    PROJECT, 
    TEXT_ID, 
    [NATRIUM],
    [EC_LAB],
    [EC_VELD],
    [OTHER] AS OTHER_NAME 
FROM 
(
    SELECT 
        s.PROJECT, 
        s.TEXT_ID, 
        CASE 
            WHEN r.NAME = 'EC' THEN 'EC_LAB'
            WHEN r.NAME = 'EC.25' THEN 'EC_LAB'
            WHEN r.NAME = 'EC25.VELD' THEN 'EC_VELD'
            WHEN r.NAME = 'Na' THEN 'NATRIUM'  
            ELSE 'OTHER'
        END AS NAME, -- Added column alias
        try_cast(replace(r.ENTRY, ',', '.') as float) as ENTRY
    FROM sample s 
    INNER JOIN test t ON t.SAMPLE_NUMBER = s.SAMPLE_NUMBER 
    INNER JOIN result r ON t.TEST_NUMBER = r.TEST_NUMBER
    WHERE r.ENTERED_ON > '2026-01-01'
      AND s.PRODUCT = 'WATER'
      AND (r.ANALYSIS NOT LIKE 'QC%' AND r.ANALYSIS NOT LIKE 'ICP_CEC%')
      AND s.PROJECT IS NOT NULL
      AND r.STATUS = 'A'
      AND t.STATUS = 'A'
      AND (r.NAME LIKE 'Na%' OR r.NAME LIKE 'EC%')
      AND r.REPORTABLE = 'T'
) AS SourceTable
PIVOT
(
    MAX(ENTRY)
    FOR NAME IN ([NATRIUM], [EC_LAB], [EC_VELD], [OTHER]) -- Matched CASE outputs
) AS PivotTable
ORDER BY PROJECT, TEXT_ID;
"
    
data <- DBI::dbGetQuery(conn, qry) |> 
  select(-OTHER_NAME)
write_excel_csv2(data, "ec_en_natrium.csv")

ggplot(data, aes(x = EC_LAB, y = EC_VELD)) + geom_point() + geom_smooth()
ggsave("EC veld vs EC lab.png")
ggplot(data, aes(x = EC_LAB, y = NATRIUM)) + geom_point() + geom_smooth()
ggsave("EC lab vs NATRIUM.png")
    