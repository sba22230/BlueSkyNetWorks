SET NOCOUNT ON;

IF OBJECT_ID('tempdb..#poster_updates') IS NOT NULL
    DROP TABLE #poster_updates;

IF OBJECT_ID('tempdb..#poster_update_batch') IS NOT NULL
    DROP TABLE #poster_update_batch;

SELECT PosterID
INTO #poster_updates
FROM dbo.posters
WHERE NULLIF(LTRIM(RTRIM(description)), N'') IS NOT NULL;

CREATE TABLE #poster_update_batch
(
    PosterID int NOT NULL PRIMARY KEY
);

SELECT COUNT(*) AS rows_to_update FROM #poster_updates;

DECLARE @BatchRows AS INT = 1;
DECLARE @RowsUpdated AS INT;

WHILE @BatchRows > 0
BEGIN
    DELETE FROM #poster_update_batch;

    INSERT INTO #poster_update_batch (PosterID)
    SELECT TOP (200) PosterID
    FROM #poster_updates
    ORDER BY PosterID;

    SET @BatchRows = @@ROWCOUNT;

    IF @BatchRows > 0
    BEGIN
        UPDATE p
        SET desc_embbeded = dbo.GenerateDescriptionEmbedding(p.description)
        FROM dbo.posters AS p
        INNER JOIN #poster_update_batch AS b
            ON b.PosterID = p.PosterID;

        SET @RowsUpdated = @@ROWCOUNT;

        DELETE u
        FROM #poster_updates AS u
        INNER JOIN #poster_update_batch AS b
            ON b.PosterID = u.PosterID;

        PRINT CONCAT('Updated ', @RowsUpdated, ' rows');
    END;
END;

IF OBJECT_ID('tempdb..#todo') IS NOT NULL
    DROP TABLE #todo;

SELECT
    did,
    MAX(handle) AS handle,
    MAX(description) AS description
INTO #todo
FROM dbo.reposts_raw
WHERE NULLIF(LTRIM(RTRIM(description)), N'') IS NOT NULL
  AND NOT EXISTS
  (
      SELECT 1
      FROM dbo.posters p
      WHERE p.did = reposts_raw.did
  )
GROUP BY did;

select count(*) as rows_to_insert from #todo;

DECLARE @RowsInserted AS INT = 1;

WHILE @RowsInserted > 0
    BEGIN
        WITH Batch
        AS   (SELECT   TOP (200) *
              FROM     #todo
              WHERE NOT EXISTS
                      (
                          SELECT 1
                          FROM dbo.posters p
                          WHERE p.did = #todo.did
                      )
              ORDER BY did)
        INSERT INTO dbo.posters (
            did,
            handle,
            description,
            desc_embbeded
        )
        SELECT did,
               handle,
               description,
               dbo.GenerateDescriptionEmbedding(description)
        FROM   Batch;
        SET @RowsInserted = @@ROWCOUNT;
        PRINT CONCAT('Inserted ', @RowsInserted, ' rows');
    END