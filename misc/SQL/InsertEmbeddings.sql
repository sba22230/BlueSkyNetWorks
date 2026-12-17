SET NOCOUNT ON;

IF EXISTS (SELECT 1
           FROM   sys.columns
           WHERE  object_id = OBJECT_ID(N'dbo.posters')
                  AND name = N'desc_embedded'
                  AND is_nullable = 0)
    ALTER TABLE dbo.posters ALTER COLUMN desc_embedded VECTOR(384, float32) NULL;

IF OBJECT_ID('tempdb..#poster_updates') IS NOT NULL
    DROP TABLE #poster_updates;

IF OBJECT_ID('tempdb..#poster_update_batch') IS NOT NULL
    DROP TABLE #poster_update_batch;

-- Drop the existing vector index to avoid conflicts during updates
DROP INDEX [VectorIndex-cosine]
    ON [dbo].[posters];

-- To go update the posters table with new posters from reposts_raw


GO
SELECT PosterID
INTO   #poster_updates
FROM   dbo.posters
WHERE  desc_embedded IS NULL
       AND NULLIF (LTRIM (
                       RTRIM (description)
                   ), N'') IS NOT NULL;

CREATE TABLE #poster_update_batch (
    PosterID INT NOT NULL PRIMARY KEY
);

SELECT COUNT(*) AS rows_to_update
FROM   #poster_updates;

DECLARE @BatchRows AS INT = 1;

DECLARE @RowsUpdated AS INT;

WHILE @BatchRows > 0
    BEGIN
        DELETE #poster_update_batch;
        INSERT INTO #poster_update_batch (
            PosterID
        )
        SELECT   TOP (500) PosterID
        FROM     #poster_updates
        ORDER BY PosterID;
        SET @BatchRows = @@ROWCOUNT;
        IF @BatchRows > 0
            BEGIN
                UPDATE p
                SET    desc_embedded = dbo.GenerateDescriptionEmbedding(p.description)
                FROM   dbo.posters AS p
                       INNER JOIN
                       #poster_update_batch AS b
                       ON b.PosterID = p.PosterID
                WHERE  p.desc_embedded IS NULL;
                SET @RowsUpdated = @@ROWCOUNT;
                DELETE u
                FROM   #poster_updates AS u
                       INNER JOIN
                       #poster_update_batch AS b
                       ON b.PosterID = u.PosterID;
            END
    END

PRINT CONCAT('Updated ', @RowsUpdated, ' rows');

-- recreate the vector index after updates are complete
CREATE VECTOR INDEX [VectorIndex-euclidean]
    ON [dbo].[posters] ([desc_embedded]) WITH (
    TYPE = 'DISKANN',
    METRIC = 'EUCLIDEAN'
);


GO