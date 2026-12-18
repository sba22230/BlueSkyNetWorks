USE [BlueSkyNet];
GO

SET ANSI_NULLS ON;
GO

SET QUOTED_IDENTIFIER ON;
GO

CREATE OR ALTER PROCEDURE [dbo].[InsertLocation]
AS
BEGIN
    SET NOCOUNT ON;
    SET XACT_ABORT ON;

IF NOT EXISTS
(
    SELECT 1
    FROM sys.fulltext_indexes AS fti
    INNER JOIN sys.fulltext_index_columns AS ftic
        ON ftic.object_id = fti.object_id
    INNER JOIN sys.columns AS c
        ON c.object_id = ftic.object_id
       AND c.column_id = ftic.column_id
    WHERE fti.object_id = OBJECT_ID(N'dbo.posters')
      AND fti.is_enabled = 1
      AND c.name = N'description'
)
BEGIN
    ;THROW 51000, N'An enabled Full-Text index on dbo.posters.description is required.', 1;
END;

IF OBJECT_ID('tempdb..#poster_vector_indexes') IS NOT NULL
    DROP TABLE #poster_vector_indexes;

CREATE TABLE #poster_vector_indexes
(
    index_name sysname COLLATE DATABASE_DEFAULT NOT NULL PRIMARY KEY,
    vector_column sysname COLLATE DATABASE_DEFAULT NOT NULL,
    distance_metric nvarchar(20) COLLATE DATABASE_DEFAULT NOT NULL,
    vector_index_type nvarchar(20) COLLATE DATABASE_DEFAULT NOT NULL
);

INSERT INTO #poster_vector_indexes
    (index_name, vector_column, distance_metric, vector_index_type)
SELECT i.name, c.name, vi.distance_metric, vi.vector_index_type
FROM sys.vector_indexes AS vi
INNER JOIN sys.indexes AS i
    ON i.object_id = vi.object_id
   AND i.index_id = vi.index_id
INNER JOIN sys.index_columns AS ic
    ON ic.object_id = vi.object_id
   AND ic.index_id = vi.index_id
INNER JOIN sys.columns AS c
    ON c.object_id = ic.object_id
   AND c.column_id = ic.column_id
WHERE vi.object_id = OBJECT_ID(N'dbo.posters');

IF EXISTS (SELECT 1 FROM #poster_vector_indexes)
   AND (SELECT COUNT_BIG(*) FROM dbo.posters WHERE desc_embedded IS NOT NULL) < 100
BEGIN
    ;THROW 51001, N'At least 100 non-NULL poster embeddings are required to rebuild the poster vector index.', 1;
END;

IF EXISTS
(
    SELECT 1
    FROM #poster_vector_indexes
    WHERE vector_index_type <> N'DiskANN'
       OR distance_metric NOT IN (N'COSINE', N'DOT', N'EUCLIDEAN')
)
BEGIN
    ;THROW 51002, N'A poster vector index has an unsupported type or metric and cannot be rebuilt safely.', 1;
END;

DECLARE @VectorIndexSql nvarchar(max);

IF OBJECT_ID('tempdb..#hybrid_location_phrase_matches') IS NOT NULL
    DROP TABLE #hybrid_location_phrase_matches;
IF OBJECT_ID('tempdb..#location_phrase_rankings') IS NOT NULL
    DROP TABLE #location_phrase_rankings;

CREATE TABLE #location_phrase_rankings
(
    PosterID int NOT NULL,
    PhraseID int NOT NULL,
    SearchType varchar(10) COLLATE DATABASE_DEFAULT NOT NULL,
    SearchRank int NOT NULL,
    SearchDistance float NULL,
    CONSTRAINT PK_location_phrase_rankings PRIMARY KEY (PosterID, PhraseID, SearchType)
);

DECLARE @PhraseID int;
DECLARE @Phrase nvarchar(200);
DECLARE @PhraseVector vector(384);
DECLARE @SearchCondition nvarchar(4000);
DECLARE @Sql nvarchar(max);
DECLARE @VectorSearchSql nvarchar(max);
DECLARE @VectorIndexVersion int;
DECLARE @VectorTopN int = 250;
DECLARE @FullTextTopN int = 250;
DECLARE @RrfK int = 60;

SELECT @VectorIndexVersion = MAX(TRY_CONVERT(int, JSON_VALUE(build_parameters, '$.Version')))
FROM sys.vector_indexes
WHERE object_id = OBJECT_ID(N'dbo.posters');

DECLARE location_phrase_cursor CURSOR LOCAL FAST_FORWARD FOR
    SELECT location_phrase_id, phrase, phrase_embedding
    FROM dbo.location_phrase
    WHERE active = 1
      AND NULLIF(LTRIM(RTRIM(phrase)), N'') IS NOT NULL
    ORDER BY location_phrase_id;

OPEN location_phrase_cursor;
FETCH NEXT FROM location_phrase_cursor INTO @PhraseID, @Phrase, @PhraseVector;

WHILE @@FETCH_STATUS = 0
BEGIN
    SET @SearchCondition = N'"' + REPLACE(@Phrase, N'"', N'""') + N'"';
    SET @Sql = N'
        ;WITH FreeTextMatches AS
        (
            SELECT
                p.PosterID,
                ROW_NUMBER() OVER (ORDER BY ft.[RANK] DESC, p.PosterID) AS SearchRank
            FROM FREETEXTTABLE(dbo.posters, description, @SearchCondition) AS ft
            INNER JOIN dbo.posters AS p
                ON p.did = ft.[KEY]
        )
        INSERT INTO #location_phrase_rankings
            (PosterID, PhraseID, SearchType, SearchRank)
        SELECT PosterID, @PhraseID, ''freetext'', SearchRank
        FROM FreeTextMatches
        WHERE SearchRank <= @FullTextTopN;

        INSERT INTO #location_phrase_rankings
            (PosterID, PhraseID, SearchType, SearchRank)
        SELECT
            p.PosterID,
            @PhraseID,
            ''contains'',
            ROW_NUMBER() OVER (ORDER BY ct.[RANK] DESC, p.PosterID)
        FROM CONTAINSTABLE(dbo.posters, description, @SearchCondition, @FullTextTopN) AS ct
        INNER JOIN dbo.posters AS p
            ON p.did = ct.[KEY];';

    EXEC sys.sp_executesql
        @Sql,
        N'@PhraseID int, @SearchCondition nvarchar(4000), @FullTextTopN int',
        @PhraseID = @PhraseID,
        @SearchCondition = @SearchCondition,
        @FullTextTopN = @FullTextTopN;

    IF @PhraseVector IS NOT NULL
    BEGIN
        SET @Sql = N'
            ;WITH DotMatches AS
            (
                SELECT TOP (@VectorTopN)
                    p.PosterID,
                    VECTOR_DISTANCE(''dot'', @PhraseVector, p.desc_embedded) AS SearchDistance
                FROM dbo.posters AS p
                WHERE p.desc_embedded IS NOT NULL
                ORDER BY SearchDistance, p.PosterID
            ), RankedDotMatches AS
            (
                SELECT
                    PosterID,
                    SearchDistance,
                    ROW_NUMBER() OVER (ORDER BY SearchDistance, PosterID) AS SearchRank
                FROM DotMatches
            )
            INSERT INTO #location_phrase_rankings
                (PosterID, PhraseID, SearchType, SearchRank, SearchDistance)
            SELECT PosterID, @PhraseID, ''dot'', SearchRank, SearchDistance
            FROM RankedDotMatches;

            ;WITH EuclideanMatches AS
            (
                SELECT TOP (@VectorTopN)
                    p.PosterID,
                    VECTOR_DISTANCE(''euclidean'', @PhraseVector, p.desc_embedded) AS SearchDistance
                FROM dbo.posters AS p
                WHERE p.desc_embedded IS NOT NULL
                ORDER BY SearchDistance, p.PosterID
            ), RankedEuclideanMatches AS
            (
                SELECT
                    PosterID,
                    SearchDistance,
                    ROW_NUMBER() OVER (ORDER BY SearchDistance, PosterID) AS SearchRank
                FROM EuclideanMatches
            )
            INSERT INTO #location_phrase_rankings
                (PosterID, PhraseID, SearchType, SearchRank, SearchDistance)
            SELECT PosterID, @PhraseID, ''euclidean'', SearchRank, SearchDistance
            FROM RankedEuclideanMatches;';

        EXEC sys.sp_executesql
            @Sql,
            N'@PhraseID int, @PhraseVector vector(384), @VectorTopN int',
            @PhraseID = @PhraseID,
            @PhraseVector = @PhraseVector,
            @VectorTopN = @VectorTopN;

        SET @VectorSearchSql = N'';

        IF @VectorIndexVersion >= 3
        BEGIN
            SET @VectorSearchSql = N'
                INSERT INTO #location_phrase_rankings
                    (PosterID, PhraseID, SearchType, SearchRank, SearchDistance)
                SELECT
                    vector_results.PosterID,
                    @PhraseID,
                    ''cosine'',
                    ROW_NUMBER() OVER (ORDER BY vector_results.distance, vector_results.PosterID),
                    vector_results.distance
                FROM
                (
                    SELECT TOP (@VectorTopN) WITH APPROXIMATE
                        p.PosterID,
                        s.distance
                    FROM VECTOR_SEARCH
                    (
                        TABLE = dbo.posters AS p,
                        COLUMN = desc_embedded,
                        SIMILAR_TO = @PhraseVector,
                        METRIC = ''cosine''
                    ) AS s
                    ORDER BY s.distance
                ) AS vector_results;';
        END
        ELSE
        BEGIN
            SET @VectorSearchSql = N'
                INSERT INTO #location_phrase_rankings
                    (PosterID, PhraseID, SearchType, SearchRank, SearchDistance)
                SELECT
                    vector_results.PosterID,
                    @PhraseID,
                    ''cosine'',
                    ROW_NUMBER() OVER (ORDER BY vector_results.distance, vector_results.PosterID),
                    vector_results.distance
                FROM
                (
                    SELECT TOP (@VectorTopN)
                        p.PosterID,
                        s.distance
                    FROM VECTOR_SEARCH
                    (
                        TABLE = dbo.posters AS p,
                        COLUMN = desc_embedded,
                        SIMILAR_TO = @PhraseVector,
                        METRIC = ''cosine'',
                        TOP_N = @VectorTopN
                    ) AS s
                    ORDER BY s.distance
                ) AS vector_results;';
        END;

        EXEC sys.sp_executesql
            @VectorSearchSql,
            N'@PhraseID int, @PhraseVector vector(384), @VectorTopN int',
            @PhraseID = @PhraseID,
            @PhraseVector = @PhraseVector,
            @VectorTopN = @VectorTopN;
    END;

    FETCH NEXT FROM location_phrase_cursor INTO @PhraseID, @Phrase, @PhraseVector;
END;

CLOSE location_phrase_cursor;
DEALLOCATE location_phrase_cursor;

CREATE TABLE #hybrid_location_phrase_matches
(
    PosterID int NOT NULL,
    PhraseID int NOT NULL,
    FullTextRank int NULL,
    VectorRank int NULL,
    VectorDistance float NULL,
    RrfScore float NOT NULL,
    CONSTRAINT PK_hybrid_location_phrase_matches PRIMARY KEY (PosterID, PhraseID)
);

INSERT INTO #hybrid_location_phrase_matches
    (PosterID, PhraseID, FullTextRank, VectorRank, VectorDistance, RrfScore)
SELECT
    rankings.PosterID,
    rankings.PhraseID,
    MIN(CASE WHEN rankings.SearchType IN ('freetext', 'contains') THEN rankings.SearchRank END),
    MIN(CASE WHEN rankings.SearchType IN ('dot', 'euclidean', 'cosine') THEN rankings.SearchRank END),
    MIN(CASE WHEN rankings.SearchType = 'cosine' THEN rankings.SearchDistance END),
    CAST(SUM(1.0 / (@RrfK + rankings.SearchRank)) / (5.0 / (@RrfK + 1)) AS float)
FROM #location_phrase_rankings AS rankings
GROUP BY rankings.PosterID, rankings.PhraseID;

IF OBJECT_ID('tempdb..#BestCandidate') IS NOT NULL
    DROP TABLE #BestCandidate;

DECLARE @LocationUpdateSql nvarchar(max);

BEGIN TRY
    ;WITH ScoredMatches AS
    (
        SELECT
            m.PosterID,
            lp.country_code,
            lp.jurisdiction,
            lp.region,
            lp.locality,
            lp.phrase,
            lp.location_phrase_id,
            CASE WHEN m.FullTextRank IS NULL THEN 'vector_mention' ELSE lp.evidence_type END AS evidence_type,
            m.FullTextRank,
            m.VectorRank,
            m.VectorDistance,
            CAST(lp.evidence_weight AS float)
                * CASE WHEN lp.ambiguous_term = 1 THEN 0.5 ELSE 1.0 END
                * m.RrfScore AS EvidenceScore
        FROM #hybrid_location_phrase_matches AS m
        INNER JOIN dbo.location_phrase AS lp
            ON lp.location_phrase_id = m.PhraseID
        WHERE lp.active = 1
    ),
    LocationEvidence AS
    (
        SELECT
            sm.PosterID,
            sm.country_code,
            sm.jurisdiction,
            sm.region,
            sm.locality,
            MAX(CASE WHEN sm.evidence_type = 'current' THEN sm.EvidenceScore END) AS CurrentScore,
            MAX(CASE WHEN sm.evidence_type = 'origin' THEN sm.EvidenceScore END) AS OriginScore,
            MAX(CASE WHEN sm.evidence_type = 'negative' THEN sm.EvidenceScore END) AS NegativeScore,
            MAX(CASE WHEN sm.evidence_type NOT IN ('current', 'origin', 'negative') THEN sm.EvidenceScore END) AS MentionScore,
            MIN(CASE WHEN sm.evidence_type = 'current' THEN sm.VectorDistance END) AS CurrentDistance,
            MIN(CASE WHEN sm.evidence_type = 'origin' THEN sm.VectorDistance END) AS OriginDistance,
            MIN(CASE WHEN sm.evidence_type = 'negative' THEN sm.VectorDistance END) AS NegativeDistance,
            MIN(CASE WHEN sm.evidence_type NOT IN ('current', 'origin', 'negative') THEN sm.VectorDistance END) AS MentionDistance,
            MIN(CASE WHEN sm.evidence_type = 'current' THEN sm.FullTextRank END) AS CurrentFullTextRank,
            MIN(CASE WHEN sm.evidence_type = 'current' THEN sm.VectorRank END) AS CurrentVectorRank,
            MIN(CASE WHEN sm.evidence_type = 'origin' THEN sm.FullTextRank END) AS OriginFullTextRank,
            MIN(CASE WHEN sm.evidence_type = 'origin' THEN sm.VectorRank END) AS OriginVectorRank,
            MIN(CASE WHEN sm.evidence_type = 'negative' THEN sm.FullTextRank END) AS NegativeFullTextRank,
            MIN(CASE WHEN sm.evidence_type = 'negative' THEN sm.VectorRank END) AS NegativeVectorRank,
            MIN(CASE WHEN sm.evidence_type NOT IN ('current', 'origin', 'negative') THEN sm.FullTextRank END) AS MentionFullTextRank,
            MIN(CASE WHEN sm.evidence_type NOT IN ('current', 'origin', 'negative') THEN sm.VectorRank END) AS MentionVectorRank,
            STRING_AGG(CONVERT(nvarchar(max), sm.phrase), N'; ')
                WITHIN GROUP (ORDER BY sm.EvidenceScore DESC, sm.FullTextRank DESC, sm.location_phrase_id) AS Evidence
        FROM ScoredMatches AS sm
        GROUP BY
            sm.PosterID,
            sm.country_code,
            sm.jurisdiction,
            sm.region,
            sm.locality
    ),
    LocationCandidates AS
    (
        SELECT
            le.PosterID,
            le.country_code,
            le.jurisdiction,
            le.region,
            le.locality,
            le.Evidence,
            CASE
                WHEN le.CurrentScore IS NOT NULL THEN 4
                WHEN le.OriginScore IS NOT NULL THEN 3
                WHEN le.MentionScore IS NOT NULL THEN 2
                WHEN le.NegativeScore IS NOT NULL THEN 1
                ELSE 0
            END AS EvidencePriority,
            CASE
                WHEN le.CurrentScore IS NOT NULL THEN le.CurrentScore
                WHEN le.OriginScore IS NOT NULL THEN le.OriginScore
                WHEN le.MentionScore IS NOT NULL THEN le.MentionScore
                ELSE le.NegativeScore
            END AS EvidenceScore,
            CASE
                WHEN le.CurrentScore IS NOT NULL THEN le.CurrentDistance
                WHEN le.OriginScore IS NOT NULL THEN le.OriginDistance
                WHEN le.MentionScore IS NOT NULL THEN le.MentionDistance
                ELSE le.NegativeDistance
            END AS VectorDistance,
            CASE
                WHEN le.CurrentScore IS NOT NULL THEN le.CurrentFullTextRank
                WHEN le.OriginScore IS NOT NULL THEN le.OriginFullTextRank
                WHEN le.MentionScore IS NOT NULL THEN le.MentionFullTextRank
                ELSE le.NegativeFullTextRank
            END AS FullTextRank,
            CASE
                WHEN le.CurrentScore IS NOT NULL THEN le.CurrentVectorRank
                WHEN le.OriginScore IS NOT NULL THEN le.OriginVectorRank
                WHEN le.MentionScore IS NOT NULL THEN le.MentionVectorRank
                ELSE le.NegativeVectorRank
            END AS VectorRank
        FROM LocationEvidence AS le
    ),
    NonRedundantCandidates AS
    (
        SELECT lc.*
        FROM LocationCandidates AS lc
        WHERE NOT
        (
            lc.locality IS NULL
            AND EXISTS
            (
                SELECT 1
                FROM LocationCandidates AS specific
                WHERE specific.PosterID = lc.PosterID
                  AND specific.EvidencePriority = lc.EvidencePriority
                  AND ISNULL(specific.country_code, N'') = ISNULL(lc.country_code, N'')
                  AND ISNULL(specific.jurisdiction, N'') = ISNULL(lc.jurisdiction, N'')
                  AND ISNULL(specific.region, N'') = ISNULL(lc.region, N'')
                  AND specific.locality IS NOT NULL
            )
        )
    ),
    RankedCandidates AS
    (
        SELECT
            lc.*,
            ROW_NUMBER() OVER
            (
                PARTITION BY lc.PosterID
                ORDER BY
                    lc.EvidencePriority DESC,
                    lc.EvidenceScore DESC,
                    CASE WHEN lc.VectorDistance IS NULL THEN 1 ELSE 0 END,
                    lc.VectorDistance ASC,
                    CASE WHEN lc.locality IS NULL THEN 1 ELSE 0 END,
                    lc.country_code,
                    lc.jurisdiction,
                    lc.region,
                    lc.locality
            ) AS CandidateRank,
            LEAD(lc.EvidencePriority) OVER
            (
                PARTITION BY lc.PosterID
                ORDER BY
                    lc.EvidencePriority DESC,
                    lc.EvidenceScore DESC,
                    CASE WHEN lc.VectorDistance IS NULL THEN 1 ELSE 0 END,
                    lc.VectorDistance ASC,
                    CASE WHEN lc.locality IS NULL THEN 1 ELSE 0 END,
                    lc.country_code,
                    lc.jurisdiction,
                    lc.region,
                    lc.locality
            ) AS NextPriority,
            LEAD(lc.EvidenceScore) OVER
            (
                PARTITION BY lc.PosterID
                ORDER BY
                    lc.EvidencePriority DESC,
                    lc.EvidenceScore DESC,
                    CASE WHEN lc.VectorDistance IS NULL THEN 1 ELSE 0 END,
                    lc.VectorDistance ASC,
                    CASE WHEN lc.locality IS NULL THEN 1 ELSE 0 END,
                    lc.country_code,
                    lc.jurisdiction,
                    lc.region,
                    lc.locality
            ) AS NextScore,
            LEAD(lc.Evidence) OVER
            (
                PARTITION BY lc.PosterID
                ORDER BY
                    lc.EvidencePriority DESC,
                    lc.EvidenceScore DESC,
                    CASE WHEN lc.VectorDistance IS NULL THEN 1 ELSE 0 END,
                    lc.VectorDistance ASC,
                    CASE WHEN lc.locality IS NULL THEN 1 ELSE 0 END,
                    lc.country_code,
                    lc.jurisdiction,
                    lc.region,
                    lc.locality
            ) AS NextEvidence
        FROM NonRedundantCandidates AS lc
    )
    SELECT *
    INTO #BestCandidate
    FROM RankedCandidates
    WHERE CandidateRank = 1;

    IF EXISTS (SELECT 1 FROM #poster_vector_indexes)
    BEGIN
        SELECT @VectorIndexSql = STRING_AGG
        (
            CONVERT(nvarchar(max), N'DROP INDEX ' + QUOTENAME(index_name COLLATE DATABASE_DEFAULT) + N' ON dbo.posters;') COLLATE DATABASE_DEFAULT,
            N' '
        )
        FROM #poster_vector_indexes;

        PRINT N'Temporarily removing poster vector indexes to permit the location update.';
        EXEC sys.sp_executesql @VectorIndexSql;

        IF EXISTS
        (
            SELECT 1
            FROM sys.vector_indexes
            WHERE object_id = OBJECT_ID(N'dbo.posters')
        )
        BEGIN
            ;THROW 51003, N'Poster vector indexes remain after the drop attempt; location update was not run.', 1;
        END;
    END;

    BEGIN TRANSACTION;

    SET @LocationUpdateSql = N'
        UPDATE p
        SET
            p.location_country_code = CASE
                WHEN bc.PosterID IS NULL OR bc.EvidencePriority = 1
                  OR (bc.NextPriority = bc.EvidencePriority AND bc.EvidenceScore - bc.NextScore <= 0.05)
                    THEN NULL
                ELSE bc.country_code
            END,
            p.location_jurisdiction = CASE
                WHEN bc.PosterID IS NULL OR bc.EvidencePriority = 1
                  OR (bc.NextPriority = bc.EvidencePriority AND bc.EvidenceScore - bc.NextScore <= 0.05)
                    THEN NULL
                ELSE bc.jurisdiction
            END,
            p.location_region = CASE
                WHEN bc.PosterID IS NULL OR bc.EvidencePriority = 1
                  OR (bc.NextPriority = bc.EvidencePriority AND bc.EvidenceScore - bc.NextScore <= 0.05)
                    THEN NULL
                ELSE bc.region
            END,
            p.location_locality = CASE
                WHEN bc.PosterID IS NULL OR bc.EvidencePriority = 1
                  OR (bc.NextPriority = bc.EvidencePriority AND bc.EvidenceScore - bc.NextScore <= 0.05)
                    THEN NULL
                ELSE bc.locality
            END,
            p.location_status = CASE
                WHEN bc.PosterID IS NULL THEN ''unknown''
                WHEN bc.EvidencePriority = 1 THEN ''outside_ireland''
                WHEN bc.NextPriority = bc.EvidencePriority AND bc.EvidenceScore - bc.NextScore <= 0.05 THEN ''conflicting''
                WHEN bc.EvidencePriority = 4 AND bc.country_code IN (''IE'', ''GB'') THEN ''in_ireland''
                WHEN bc.EvidencePriority = 4 AND bc.country_code IS NOT NULL THEN ''outside_ireland''
                WHEN bc.EvidencePriority = 3 THEN ''origin_only''
                ELSE ''probable''
            END,
            p.location_confidence = CASE
                WHEN bc.PosterID IS NULL
                  OR (bc.NextPriority = bc.EvidencePriority AND bc.EvidenceScore - bc.NextScore <= 0.05)
                    THEN NULL
                ELSE bc.EvidenceScore
            END,
            p.location_method = CASE
                WHEN bc.PosterID IS NULL THEN ''no_match''
                WHEN bc.EvidencePriority = 1 THEN ''hybrid-rrf-negative''
                WHEN bc.NextPriority = bc.EvidencePriority AND bc.EvidenceScore - bc.NextScore <= 0.05 THEN ''hybrid-rrf-conflict''
                WHEN bc.FullTextRank IS NOT NULL AND bc.VectorRank IS NOT NULL THEN ''hybrid-rrf-both''
                WHEN bc.VectorRank IS NOT NULL THEN ''hybrid-rrf-vector''
                ELSE ''hybrid-rrf-fulltext''
            END,
            p.location_evidence = CASE
                WHEN bc.PosterID IS NULL THEN NULL
                WHEN bc.NextPriority = bc.EvidencePriority AND bc.EvidenceScore - bc.NextScore <= 0.05
                    THEN LEFT(CONCAT(bc.Evidence, N''; competing: '', bc.NextEvidence), 500)
                ELSE LEFT(bc.Evidence, 500)
            END,
            p.location_rule_version = ''hybrid-rrf-v3'',
            p.location_model_version = CASE
                WHEN bc.PosterID IS NULL THEN ''none''
                ELSE ''FiveSource-RRF''
            END,
            p.location_classified_at = SYSUTCDATETIME()
        FROM dbo.posters AS p
        LEFT JOIN #BestCandidate AS bc
            ON bc.PosterID = p.PosterID;';

    EXEC sys.sp_executesql @LocationUpdateSql;

    COMMIT TRANSACTION;

    IF EXISTS (SELECT 1 FROM #poster_vector_indexes)
    BEGIN
        SELECT @VectorIndexSql = STRING_AGG
        (
            CONVERT(nvarchar(max),
                N'CREATE VECTOR INDEX ' + QUOTENAME(index_name COLLATE DATABASE_DEFAULT)
                + N' ON dbo.posters (' + QUOTENAME(vector_column COLLATE DATABASE_DEFAULT) + N')'
                + N' WITH (METRIC = ''' + distance_metric COLLATE DATABASE_DEFAULT + N''', TYPE = ''' + vector_index_type COLLATE DATABASE_DEFAULT + N''');') COLLATE DATABASE_DEFAULT,
            N' '
        )
        FROM #poster_vector_indexes;

        PRINT N'Rebuilding poster vector indexes after the location update.';
        EXEC sys.sp_executesql @VectorIndexSql;
    END;
END TRY
BEGIN CATCH
    IF @@TRANCOUNT > 0
        ROLLBACK TRANSACTION;

    IF OBJECT_ID('tempdb..#poster_vector_indexes') IS NOT NULL
       AND EXISTS (SELECT 1 FROM #poster_vector_indexes)
    BEGIN
        SELECT @VectorIndexSql = STRING_AGG
        (
            CONVERT(nvarchar(max),
                N'CREATE VECTOR INDEX ' + QUOTENAME(pvi.index_name COLLATE DATABASE_DEFAULT)
                + N' ON dbo.posters (' + QUOTENAME(pvi.vector_column COLLATE DATABASE_DEFAULT) + N')'
                + N' WITH (METRIC = ''' + pvi.distance_metric COLLATE DATABASE_DEFAULT + N''', TYPE = ''' + pvi.vector_index_type COLLATE DATABASE_DEFAULT + N''');') COLLATE DATABASE_DEFAULT,
            N' '
        )
        FROM #poster_vector_indexes AS pvi
        WHERE NOT EXISTS
        (
            SELECT 1
            FROM sys.indexes AS i
            WHERE i.object_id = OBJECT_ID(N'dbo.posters')
              AND i.name COLLATE DATABASE_DEFAULT = pvi.index_name
        );

        IF @VectorIndexSql IS NOT NULL
        BEGIN
            PRINT N'Restoring poster vector indexes after the failed location update.';
            EXEC sys.sp_executesql @VectorIndexSql;
        END;
    END;

    THROW;
END CATCH;

END;
GO
