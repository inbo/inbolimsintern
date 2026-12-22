WITH LatestComp AS (
    SELECT
        c.ANALYSIS,
        c.NAME,
        c.CLAMP_LOW,
        REPLACE(REPLACE(c.NAME, NCHAR(0x00B5), N'u'), NCHAR(0x03BC), N'u') AS CLEAN_NAME
    FROM component c
    INNER JOIN (
        SELECT ANALYSIS, NAME, MAX(VERSION) AS MaxVer
        FROM component
        WHERE ANALYSIS = {{ANALYSIS}}
        GROUP BY ANALYSIS, NAME
    ) cm ON cm.ANALYSIS = c.ANALYSIS AND cm.NAME = c.NAME AND cm.MaxVer = c.VERSION
    WHERE c.ANALYSIS = {{ANALYSIS}}
      AND (
          c.NAME IN ({{COMPONENTS}})
          OR REPLACE(REPLACE(c.NAME, NCHAR(0x00B5), N'u'), NCHAR(0x03BC), N'u') IN ({{COMPONENTS}})
      )
),
LatestProd AS (
    SELECT NAME, MAX(VERSION) AS ProdVersion
    FROM product
    GROUP BY NAME
),
FilteredResults AS (
    SELECT
        CAST(
            DENSE_RANK() OVER (
                PARTITION BY r.ANALYSIS, s.SAMPLE_NAME, r.NAME
                ORDER BY b.C_DATE_BATCHRUN DESC, bo.BATCH DESC
            ) AS INT
        ) AS RECENT_BATCH_RANK,
        s.SAMPLE_NUMBER,
        s.TEXT_ID,
        s.SAMPLE_TYPE,
        qcs.QC_TYPE,
        s.SAMPLE_NAME,
        bo.BATCH,
        bo.ORDER_NUMBER,
        r.ANALYSIS,
        lc.CLEAN_NAME AS NAME,
        lc.CLAMP_LOW,
        r.NUMERIC_ENTRY,
        r.ENTRY AS RAW_ENTRY,
        r.ENTERED_ON,
        r.UNITS,
        ps.C_CERTIFIED_VALUE,
        ps.C_CERTIFIED_SD,
        ps.C_CTR_X,
        ps.C_CTR_SD,
        ps.PRODUCT,
        ps.VERSION,
        b.C_DATE_BATCHRUN
    FROM LatestComp lc
    INNER JOIN result r ON r.ANALYSIS = lc.ANALYSIS AND r.NAME = lc.NAME
    INNER JOIN test t ON t.TEST_NUMBER = r.TEST_NUMBER
    INNER JOIN sample s ON s.SAMPLE_NUMBER = t.SAMPLE_NUMBER
    INNER JOIN qc_samples qcs ON qcs.NAME = s.SAMPLE_NAME
    INNER JOIN batch_objects bo ON bo.OBJECT_ID = t.TEST_NUMBER
    INNER JOIN batch b ON b.NAME = bo.BATCH
    INNER JOIN LatestProd lp ON lp.NAME = s.PRODUCT
    LEFT JOIN product_spec ps
        ON ps.PRODUCT = s.PRODUCT
        AND ps.VERSION = lp.ProdVersion
        AND ps.GRADE = s.PRODUCT_GRADE
        AND ps.ANALYSIS = t.ANALYSIS
        AND ps.COMPONENT = r.NAME
    WHERE t.ANALYSIS = {{ANALYSIS}}
      AND r.NUMERIC_ENTRY IS NOT NULL
      AND s.SAMPLE_TYPE <> 'DUP'
      AND r.STATUS IN ('E', 'M', 'A')
      AND ps.C_CTR_ADD = 'T'
      {{DATE_FILTER}}
),
RecentSubset AS (
    SELECT *
    FROM FilteredResults
    WHERE RECENT_BATCH_RANK <= {{MAX_POINTS}}
)
SELECT
    CAST(
        DENSE_RANK() OVER (
            PARTITION BY ANALYSIS, SAMPLE_NAME, NAME
            ORDER BY C_DATE_BATCHRUN ASC, BATCH ASC
        ) AS INT
    ) AS BATCHNR,
    CAST(
        ROW_NUMBER() OVER (
            PARTITION BY BATCH, ANALYSIS, NAME, SAMPLE_NAME
            ORDER BY ENTERED_ON ASC
        ) AS INT
    ) AS REPLICATE_NUMBER,
    SAMPLE_NUMBER,
    TEXT_ID,
    SAMPLE_TYPE,
    QC_TYPE,
    SAMPLE_NAME,
    BATCH,
    ORDER_NUMBER,
    ANALYSIS,
    NAME,
    CLAMP_LOW,
    NUMERIC_ENTRY,
    COALESCE(TRY_CAST(REPLACE(RAW_ENTRY, ',', '.') AS FLOAT), CAST(NUMERIC_ENTRY AS FLOAT)) AS ENTRY,
    ENTERED_ON,
    UNITS,
    C_CERTIFIED_VALUE,
    C_CERTIFIED_SD,
    C_CTR_X,
    C_CTR_SD,
    PRODUCT,
    VERSION,
    C_DATE_BATCHRUN,
    (ANALYSIS + '---' + SAMPLE_NAME + '---' + NAME) AS combi,
    MIN(ORDER_NUMBER) OVER (PARTITION BY ANALYSIS, SAMPLE_NAME, NAME) AS FIRST_ORDER_NUMBER,
    CASE
        WHEN ORDER_NUMBER = MIN(ORDER_NUMBER) OVER (PARTITION BY ANALYSIS, SAMPLE_NAME, NAME)
        THEN 1 ELSE 0
    END AS FIRST_ENTRY
FROM RecentSubset
ORDER BY ANALYSIS ASC, NAME ASC, SAMPLE_NAME ASC, BATCHNR ASC, ORDER_NUMBER ASC;
