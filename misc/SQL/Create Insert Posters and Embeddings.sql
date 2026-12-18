USE [BlueSkyNet];
GO

SET ANSI_NULLS ON;
GO

SET QUOTED_IDENTIFIER ON;
GO

CREATE OR ALTER PROCEDURE [dbo].[InsertEmbeddings]
AS
BEGIN
    SET NOCOUNT ON;

    DECLARE @Sql nvarchar(max);
    DECLARE @UpdatedThisBatch int;

IF OBJECT_ID('tempdb..#poster_updates') IS NOT NULL
    DROP TABLE #poster_updates;

IF OBJECT_ID('tempdb..#poster_update_batch') IS NOT NULL
    DROP TABLE #poster_update_batch;

IF EXISTS
(
    SELECT r.did
    FROM dbo.reposts_raw AS r
    WHERE r.did IS NOT NULL
      AND NOT EXISTS
      (
          SELECT 1
          FROM dbo.posters AS p
          WHERE p.did = r.did
      )
    GROUP BY r.did
    HAVING COUNT(r.handle) = 0
)
BEGIN
    ;THROW 50001, N'Cannot add missing posters because reposts_raw has a DID with no handle.', 1;
END;

EXEC sys.sp_executesql N'
    DROP INDEX IF EXISTS [VectorIndex-cosine] ON [dbo].[posters];
    DROP INDEX IF EXISTS [VectorIndex-euclidean] ON [dbo].[posters];';

IF EXISTS
(
    SELECT 1
    FROM sys.vector_indexes
    WHERE object_id = OBJECT_ID(N'dbo.posters')
)
BEGIN
    ;THROW 50002, N'Poster vector indexes remain after the drop attempt; embedding updates were not run.', 1;
END;

SET @Sql = N'
    ;WITH ranked_reposts AS
    (
        SELECT
            r.did,
            r.handle,
            r.description,
            ROW_NUMBER() OVER
            (
                PARTITION BY r.did
                ORDER BY
                    CASE WHEN r.description IS NULL THEN 1 ELSE 0 END,
                    r.handle,
                    r.description
            ) AS rn
        FROM dbo.reposts_raw AS r
        WHERE r.did IS NOT NULL
          AND r.handle IS NOT NULL
    )
    INSERT INTO dbo.posters (did, handle, description)
    SELECT
        r.did,
        r.handle,
        COALESCE(r.description, N''Null'')
    FROM ranked_reposts AS r
    WHERE r.rn = 1
      AND NOT EXISTS
      (
          SELECT 1
          FROM dbo.posters AS p
          WHERE p.did = r.did
      );';

EXEC sys.sp_executesql @Sql;

SELECT PosterID
INTO #poster_updates
FROM dbo.posters
WHERE desc_embedded IS NULL
  AND NULLIF(LTRIM(RTRIM(description)), N'') IS NOT NULL;

CREATE TABLE #poster_update_batch
(
    PosterID INT NOT NULL PRIMARY KEY
);

SELECT COUNT(*) AS rows_to_update
FROM #poster_updates;

DECLARE @BatchRows INT = 1;
DECLARE @RowsUpdated INT = 0;

WHILE @BatchRows > 0
BEGIN
    DELETE FROM #poster_update_batch;

    INSERT INTO #poster_update_batch (PosterID)
    SELECT TOP (500) PosterID
    FROM #poster_updates
    ORDER BY PosterID;

    SET @BatchRows = @@ROWCOUNT;

    IF @BatchRows > 0
    BEGIN
        SET @Sql = N'
            UPDATE p
            SET desc_embedded = dbo.GenerateDescriptionEmbedding(p.description)
            FROM dbo.posters AS p
            INNER JOIN #poster_update_batch AS b
                ON b.PosterID = p.PosterID
            WHERE p.desc_embedded IS NULL;

            SET @UpdatedThisBatch = @@ROWCOUNT;';

        EXEC sys.sp_executesql
            @Sql,
            N'@UpdatedThisBatch int OUTPUT',
            @UpdatedThisBatch = @UpdatedThisBatch OUTPUT;

        SET @RowsUpdated += @UpdatedThisBatch;

        DELETE u
        FROM #poster_updates AS u
        INNER JOIN #poster_update_batch AS b
            ON b.PosterID = u.PosterID;
    END
END;

PRINT CONCAT('Updated ', @RowsUpdated, ' rows');

    EXEC sys.sp_executesql N'
        CREATE VECTOR INDEX [VectorIndex-cosine]
            ON [dbo].[posters] ([desc_embedded])
            WITH
            (
                TYPE = ''DISKANN'',
                METRIC = ''COSINE''
            );';
END;
GO
