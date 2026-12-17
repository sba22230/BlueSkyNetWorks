 -- ============================================================================
-- SECTION 2: CLOSENESS CENTRALITY
-- ============================================================================
-- Closeness: average shortest path distance from a node to all others
-- Inverse of mean distance; nodes with shorter paths to others have higher closeness
-- For directed graphs, we compute reachability-based closeness

USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[sp_ComputeCloseness]    Script Date: 30/01/2026 10:19:14 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO

-- ============================================================================
-- BlueSkyNetWorks: SQL Server Graph Table Metrics Computation
-- ============================================================================
-- This script computes network metrics using T-SQL graph table queries
-- and stores results back in the Person table for retrieval by R
-- ============================================================================

-- ============================================================================
-- SECTION 1: DEGREE METRICS (In-Degree, Out-Degree, Total Degree)
-- ============================================================================

-- Degree metrics: count incoming and outgoing edges
-- in_degree/out_degree are graph edge multiplicities.
-- reposts_received/reposts_made are engagement counts with the same edge orientation:
-- Reposted: reposter ($from_id) -> original author ($to_id).
CREATE OR ALTER PROCEDURE [dbo].[sp_ComputeDegreeMetrics]
AS
BEGIN
    SET NOCOUNT ON;

    ;WITH degree_counts AS (
        SELECT
            p.$node_id AS node_id,
            COALESCE(in_count.counted, 0) AS in_degree,
            COALESCE(out_count.counted, 0) AS out_degree
        FROM dbo.Person AS p
        LEFT JOIN (
            SELECT $to_id AS node_id, COUNT(*) AS counted
            FROM dbo.Reposted
            GROUP BY $to_id
        ) AS in_count ON in_count.node_id = p.$node_id
        LEFT JOIN (
            SELECT $from_id AS node_id, COUNT(*) AS counted
            FROM dbo.Reposted
            GROUP BY $from_id
        ) AS out_count ON out_count.node_id = p.$node_id
    )
    UPDATE p
    SET p.in_degree = d.in_degree,
        p.out_degree = d.out_degree,
        p.total_degree = d.in_degree + d.out_degree,
        p.reposts_received = d.in_degree,
        p.reposts_made = d.out_degree
    FROM dbo.Person AS p
    JOIN degree_counts AS d ON d.node_id = p.$node_id;
END;
GO
-- ============================================================================
-- SECTION 2: CLOSENESS CENTRALITY
-- ============================================================================
-- Closeness: average shortest path distance from a node to all others
-- Inverse of mean distance; nodes with shorter paths to others have higher closeness
-- For directed graphs, we compute reachability-based closeness

CREATE OR ALTER   PROCEDURE [dbo].[sp_ComputeCloseness]
AS
BEGIN
    SET NOCOUNT ON;

    -- closeness is computed as outgoing reachability:
    -- reposter -> original author
    CREATE TABLE #closeness_temp (
        handle NVARCHAR(255) NOT NULL PRIMARY KEY,
        avg_distance FLOAT,
        closeness FLOAT,
        closeness_norm FLOAT
    );

    -- For each person, use breadth-first search for true all-reachable-node distances.
    DECLARE @person_handle NVARCHAR(255);
    DECLARE @person_id NVARCHAR(1000);
    DECLARE @node_count INT = (SELECT COUNT(*) FROM dbo.Person);
    DECLARE person_cursor CURSOR FOR 
        SELECT handle, $node_id FROM dbo.Person;

    OPEN person_cursor;
    FETCH NEXT FROM person_cursor INTO @person_handle, @person_id;

    WHILE @@FETCH_STATUS = 0
    BEGIN
        DECLARE @sum_distances FLOAT = 0;
        DECLARE @reachable INT = 0;

        CREATE TABLE #visited (
            node_id NVARCHAR(1000) NOT NULL PRIMARY KEY,
            distance INT NOT NULL
        );
        CREATE TABLE #frontier (
            node_id NVARCHAR(1000) NOT NULL PRIMARY KEY
        );

        INSERT INTO #frontier(node_id)
        SELECT DISTINCT r.$to_id
        FROM dbo.Reposted AS r
        WHERE r.$from_id = @person_id;

        DECLARE @distance INT = 1;

        WHILE EXISTS (SELECT 1 FROM #frontier)
        BEGIN
            INSERT INTO #visited(node_id, distance)
            SELECT f.node_id, @distance
            FROM #frontier AS f
            WHERE f.node_id <> @person_id
              AND NOT EXISTS (
                  SELECT 1 FROM #visited AS v
                  WHERE v.node_id = f.node_id
              );

            DELETE FROM #frontier;

            INSERT INTO #frontier(node_id)
            SELECT DISTINCT r.$to_id
            FROM dbo.Reposted AS r
            JOIN #visited AS v ON v.node_id = r.$from_id
            WHERE v.distance = @distance
              AND r.$to_id <> @person_id
              AND NOT EXISTS (
                  SELECT 1 FROM #visited AS old_v
                  WHERE old_v.node_id = r.$to_id
              );

            SET @distance += 1;
        END;

        SELECT
            @reachable = COUNT(*),
            @sum_distances = COALESCE(SUM(CAST(distance AS FLOAT)), 0)
        FROM #visited;

        DECLARE @avg_dist FLOAT =
            CASE WHEN @reachable > 0 THEN @sum_distances / @reachable ELSE 0 END;
        DECLARE @closeness FLOAT =
            CASE WHEN @sum_distances > 0 THEN @reachable / @sum_distances ELSE 0 END;
        DECLARE @closeness_norm FLOAT =
            CASE
                WHEN @sum_distances > 0 AND @node_count > 1
                    THEN (@closeness * CAST(@reachable AS FLOAT) / (@node_count - 1))
                ELSE 0
            END;

        INSERT INTO #closeness_temp
        VALUES (@person_handle, @avg_dist, @closeness, @closeness_norm);

        DROP TABLE #frontier;
        DROP TABLE #visited;

        FETCH NEXT FROM person_cursor INTO @person_handle, @person_id;
    END;

    CLOSE person_cursor;
    DEALLOCATE person_cursor;

    -- Update Person table with closeness values
    UPDATE p
    SET closeness = c.closeness,
        closeness_norm = c.closeness_norm
    FROM dbo.Person p
    JOIN #closeness_temp c ON p.handle = c.handle;

    DROP TABLE #closeness_temp;
END;
GO

-- ============================================================================
-- SECTION 3: LOCAL CLUSTERING COEFFICIENT
-- ============================================================================
-- Clustering: for each node, what fraction of its neighbors' neighbors are also neighbors?
-- Measures local density of triangles (triadic closure)

USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[sp_ComputeClusteringCoefficient]    Script Date: 30/01/2026 10:20:13 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO


-- ============================================================================
-- SECTION 3: LOCAL CLUSTERING COEFFICIENT
-- ============================================================================
-- Clustering: for each node, what fraction of its neighbors' neighbors are also neighbors?
-- Measures local density of triangles (triadic closure)

CREATE OR ALTER   PROCEDURE [dbo].[sp_ComputeClusteringCoefficient]
AS
BEGIN
    CREATE TABLE #clustering_temp (
        handle NVARCHAR(255) NOT NULL PRIMARY KEY,
        local_clustering FLOAT
    );

    -- For each person, count triangles involving that person
    -- Triangle: A -> B -> C -> A (or any direction)
    DECLARE @person_handle NVARCHAR(255);
    DECLARE @person_id NVARCHAR(1000) --UNIQUEIDENTIFIER;
    DECLARE @out_neighbors INT;
    DECLARE @possible_edges INT;
    DECLARE @actual_triangles INT;
    DECLARE person_cursor CURSOR FOR 
        SELECT handle, $node_id FROM dbo.Person;

    OPEN person_cursor;
    FETCH NEXT FROM person_cursor INTO @person_handle, @person_id;

    WHILE @@FETCH_STATUS = 0
    BEGIN
        -- Get neighbors of this person (both in and out)
        DECLARE @neighbors TABLE (node_id NVARCHAR(1000) ); --UNIQUEIDENTIFIER
        DELETE FROM @neighbors;
        INSERT INTO @neighbors
        SELECT DISTINCT $from_id FROM dbo.Reposted WHERE $to_id = @person_id
        UNION
        SELECT DISTINCT $to_id FROM dbo.Reposted WHERE $from_id = @person_id;

        SELECT @out_neighbors = COUNT(*) FROM @neighbors;

        -- Maximum possible edges between neighbors
        SET @possible_edges = @out_neighbors * (@out_neighbors - 1) / 2;

        -- Count unique undirected neighbor-neighbor edges.
        -- Parallel repost edges must not inflate the clustering coefficient.
        SELECT @actual_triangles = COUNT(*)
        FROM @neighbors n1
        JOIN @neighbors n2
          ON n1.node_id < n2.node_id
        WHERE EXISTS (
            SELECT 1
            FROM dbo.Reposted r
            WHERE r.$from_id = n1.node_id
              AND r.$to_id = n2.node_id
        )
           OR EXISTS (
            SELECT 1
            FROM dbo.Reposted r
            WHERE r.$from_id = n2.node_id
              AND r.$to_id = n1.node_id
        );

        -- Clustering coefficient
        INSERT INTO #clustering_temp
        VALUES (@person_handle, 
                CASE WHEN @possible_edges > 0 
                     THEN CAST(@actual_triangles AS FLOAT) / @possible_edges 
                     ELSE 0 END);

        FETCH NEXT FROM person_cursor INTO @person_handle, @person_id;
    END;

    CLOSE person_cursor;
    DEALLOCATE person_cursor;

    -- Update Person table
    UPDATE p
    SET local_clustering = c.local_clustering
    FROM dbo.Person p
    JOIN #clustering_temp c ON p.handle = c.handle;

    DROP TABLE #clustering_temp;
END;
GO

-- ============================================================================
-- SECTION 4: SIMPLE BETWEENNESS CENTRALITY (Via Shortest Paths)
-- ============================================================================
-- Two-hop edge betweenness: counts source-target pairs that traverse an edge
-- in exactly two directed hops. It is explicitly an approximation.
-- True all-pairs edge betweenness is computed by the R igraph pipeline.

USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[sp_ComputeEdgeBetweenness]    Script Date: 30/01/2026 10:21:37 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO

CREATE OR ALTER   PROCEDURE [dbo].[sp_ComputeEdgeBetweenness]
AS
BEGIN
    SET NOCOUNT ON;

    CREATE TABLE #edge_betweenness (
        repost_id NVARCHAR(1000) NOT NULL PRIMARY KEY,
        betweenness FLOAT
    );

    -- Count distinct (source, destination) pairs with exactly two directed hops.
    INSERT INTO #edge_betweenness
    SELECT 
        r.$edge_id,
        COUNT(DISTINCT CONCAT(p1.handle, '|', p3.handle)) AS betweenness
    FROM dbo.Reposted r
    JOIN dbo.Person p1 ON r.$from_id = p1.$node_id
    JOIN dbo.Person p2 ON r.$to_id = p2.$node_id
    JOIN dbo.Reposted r2 ON p2.$node_id = r2.$from_id
    JOIN dbo.Person p3 ON r2.$to_id = p3.$node_id
    WHERE p1.$node_id <> p3.$node_id
    GROUP BY r.$edge_id;

    UPDATE r
    SET betweenness = c.betweenness
    FROM dbo.Reposted AS r
    JOIN #edge_betweenness AS c ON r.$edge_id = c.repost_id;

    DROP TABLE #edge_betweenness;
END;
GO

-- ============================================================================
-- SECTION 5: NETWORK-LEVEL METRICS
-- ============================================================================

USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[sp_ComputeNetworkMetrics]    Script Date: 30/01/2026 10:22:05 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO


-- ============================================================================
-- SECTION 5: NETWORK-LEVEL METRICS
-- ============================================================================

CREATE OR ALTER   PROCEDURE [dbo].[sp_ComputeNetworkMetrics]
    @network_stats NVARCHAR(MAX) OUTPUT
AS
BEGIN
    DECLARE @node_count INT;
    DECLARE @edge_count INT;
    DECLARE @density FLOAT;
    DECLARE @reciprocity FLOAT;
    DECLARE @avg_degree FLOAT;
    

    -- Total nodes
    SELECT @node_count = COUNT(*) FROM dbo.Person;

    -- Total edges
    SELECT @edge_count = COUNT(*) FROM dbo.Reposted;

    -- Density = edges / (nodes * (nodes-1)) for directed graphs
    SET @density = CASE 
        WHEN @node_count > 1 
        THEN CAST(@edge_count AS FLOAT) / (@node_count * (@node_count - 1))
        ELSE 0 
    END;

    -- Reciprocity: % of edges that have a reciprocal edge
    DECLARE @reciprocal_edges INT;
    SELECT @reciprocal_edges = COUNT(*)
    FROM dbo.Reposted r1
    WHERE EXISTS (
        SELECT 1 FROM dbo.Reposted r2
        WHERE r1.$from_id = r2.$to_id AND r1.$to_id = r2.$from_id
    );
    SET @reciprocity = CASE WHEN @edge_count > 0 
                           THEN CAST(@reciprocal_edges AS FLOAT) / @edge_count 
                           ELSE 0 END;

    -- Average degree
    SET @avg_degree = CASE WHEN @node_count > 0 
                          THEN CAST(2 * @edge_count AS FLOAT) / @node_count 
                          ELSE 0 END;

    -- Format as JSON for easy R consumption
    SET @network_stats = (
        SELECT 
            @node_count AS nodes,
            @edge_count AS edges,
            @density AS density,
            @reciprocity AS reciprocity,
            @avg_degree AS avg_degree
        FOR JSON PATH, WITHOUT_ARRAY_WRAPPER
    );

    RETURN 0;
END;

GO




-- ============================================================================
-- SECTION 6: INFLUENCE METRICS (Activity-Based Ranking)
-- ============================================================================
-- Simple influence score based on posts authored, reposts made, and reposts received

USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[sp_ComputeInfluenceScore]    Script Date: 30/01/2026 10:22:55 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO

CREATE OR ALTER   PROCEDURE [dbo].[sp_ComputeInfluenceScore]
AS
BEGIN
    -- Normalize activity metrics and compute composite influence score
    DECLARE @max_posts INT;
    DECLARE @max_reposts_made INT;
    DECLARE @max_reposts_received INT;

    SELECT 
        @max_posts = MAX(posts_authored),
        @max_reposts_made = MAX(reposts_made),
        @max_reposts_received = MAX(reposts_received)
    FROM dbo.Person;

    UPDATE dbo.Person
    SET influence_score = (
        0.3 * (CAST(COALESCE(posts_authored, 0) AS FLOAT) / NULLIF(@max_posts, 0)) +
        0.3 * (CAST(COALESCE(reposts_made, 0) AS FLOAT) / NULLIF(@max_reposts_made, 0)) +
        0.4 * (CAST(COALESCE(reposts_received, 0) AS FLOAT) / NULLIF(@max_reposts_received, 0))
    ) * 100  -- Scale to 0-100
    WHERE @max_posts > 0 OR @max_reposts_made > 0 OR @max_reposts_received > 0;
END;
GO

-- =============================================================================
-- SECTION 6: STORED PROCEDURES FOR COMMON QUERIES
-- =============================================================================

-- Procedure: Insert global metrics from R output
USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[InsertGlobalMetrics]    Script Date: 30/01/2026 11:06:53 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO

-- Procedure: Insert global metrics from R output
-- See InsertGlobalMetrics.sql

-- Procedure: Get top influencers by various measures
USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[GetTopInfluencers]    Script Date: 30/01/2026 11:07:26 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO


-- Procedure: Get top influencers by various measures
CREATE OR ALTER PROCEDURE [dbo].[GetTopInfluencers]
    @top_n INT = 20,
    @metric_name NVARCHAR(50) = 'pagerank'  -- 'pagerank', 'betweenness', 'authority', 'degree'
AS
BEGIN
    IF @top_n < 1
        THROW 50002, '@top_n must be at least 1.', 1;

    IF @metric_name = 'pagerank'
        SELECT TOP (@top_n) 
            handle, pagerank, in_degree, out_degree, 
            reposts_received, reposts_made, community
        FROM dbo.Person
        WHERE pagerank IS NOT NULL
        ORDER BY pagerank DESC;
    
    ELSE IF @metric_name = 'betweenness'
        SELECT TOP (@top_n) 
            handle, betweenness, total_degree, 
            reposts_received, reposts_made, community
        FROM dbo.Person
        WHERE betweenness IS NOT NULL
        ORDER BY betweenness DESC;
    
    ELSE IF @metric_name = 'authority'
        SELECT TOP (@top_n) 
            handle, authority_score, in_degree, 
            reposts_received, posts_authored, community
        FROM dbo.Person
        WHERE authority_score IS NOT NULL
        ORDER BY authority_score DESC;
    
    ELSE IF @metric_name = 'degree'
        SELECT TOP (@top_n) 
            handle, total_degree, in_degree, out_degree,
            reposts_received, reposts_made, community
        FROM dbo.Person
        WHERE total_degree IS NOT NULL
        ORDER BY total_degree DESC;
    
    ELSE
        RAISERROR('Invalid metric_name. Use: pagerank, betweenness, authority, or degree', 16, 1);
END;
GO




-- Procedure: Insert community statistics
CREATE OR ALTER PROCEDURE [dbo].[insert_community_stats]
    @metric_snapshot_id INT = NULL
AS
BEGIN
    SET NOCOUNT ON;

    IF @metric_snapshot_id IS NULL
        SELECT TOP (1) @metric_snapshot_id = metric_id
        FROM dbo.GlobalNetworkMetrics
        ORDER BY analysis_timestamp DESC;

    IF @metric_snapshot_id IS NULL
        THROW 50003, 'No metric snapshot exists; run InsertGlobalMetrics first.', 1;

    IF NOT EXISTS (
        SELECT 1
        FROM dbo.GlobalNetworkMetrics
        WHERE metric_id = @metric_snapshot_id
    )
        THROW 50004, 'The specified metric snapshot does not exist.', 1;

    ;WITH CommunityMembers AS (
        SELECT
            p.community AS community_id,
            COUNT(DISTINCT p.handle) AS community_size,
            AVG(CONVERT(FLOAT, p.in_degree) + CONVERT(FLOAT, p.out_degree)) AS avg_internal_degree,
            AVG(p.pagerank) AS avg_pagerank,
            AVG(p.authority_score) AS avg_authority,
            AVG(p.betweenness) AS avg_betweenness,
            AVG(p.local_clustering) AS avg_local_clustering
        FROM dbo.Person AS p
        WHERE p.community IS NOT NULL
        GROUP BY p.community
    ),
    CommunityEdges AS (
        SELECT
            p_from.community AS from_community_id,
            p_to.community AS to_community_id,
            r.posted_on
        FROM dbo.Reposted AS r
        JOIN dbo.Person AS p_from
            ON r.$from_id = p_from.$node_id
        JOIN dbo.Person AS p_to
            ON r.$to_id = p_to.$node_id
    ),
    CommunityEdgeCounts AS (
        SELECT
            from_community_id AS community_id,
            SUM(CASE WHEN from_community_id = to_community_id THEN CONVERT(FLOAT, 1) ELSE CONVERT(FLOAT, 0) END) AS internal_edges
        FROM CommunityEdges
        WHERE from_community_id IS NOT NULL
        GROUP BY from_community_id
    ),
    CommunityEdgeDates AS (
        SELECT
            endpoint.community_id,
            MIN(e.posted_on) AS earliest_post,
            MAX(e.posted_on) AS latest_post
        FROM CommunityEdges AS e
        CROSS APPLY (VALUES (e.from_community_id), (e.to_community_id)) AS endpoint(community_id)
        WHERE endpoint.community_id IS NOT NULL
        GROUP BY endpoint.community_id
    ),
    CommunityData AS (
        SELECT
            @metric_snapshot_id AS metric_snapshot_id,
            m.community_id,
            m.community_size,
            COALESCE(ec.internal_edges, 0) AS internal_edges,
            COALESCE(m.avg_internal_degree, 0) AS avg_internal_degree,
            COALESCE(m.avg_pagerank, 0) AS avg_pagerank,
            COALESCE(m.avg_authority, 0) AS avg_authority,
            COALESCE(m.avg_betweenness, 0) AS avg_betweenness,
            COALESCE(m.avg_local_clustering, 0) AS avg_local_clustering,
            ed.earliest_post,
            ed.latest_post
        FROM CommunityMembers AS m
        LEFT JOIN CommunityEdgeCounts AS ec
            ON ec.community_id = m.community_id
        LEFT JOIN CommunityEdgeDates AS ed
            ON ed.community_id = m.community_id
    )
    MERGE dbo.CommunityStats AS tgt
    USING CommunityData AS src
        ON tgt.metric_snapshot_id = src.metric_snapshot_id
       AND tgt.community_id = src.community_id
    WHEN MATCHED THEN
        UPDATE SET
            tgt.community_size = src.community_size,
            tgt.internal_edges = src.internal_edges,
            tgt.avg_internal_degree = src.avg_internal_degree,
            tgt.avg_pagerank = src.avg_pagerank,
            tgt.avg_authority = src.avg_authority,
            tgt.avg_betweenness = src.avg_betweenness,
            tgt.avg_local_clustering = src.avg_local_clustering,
            tgt.earliest_post = src.earliest_post,
            tgt.latest_post = src.latest_post
    WHEN NOT MATCHED THEN
        INSERT (
            metric_snapshot_id,
            community_id,
            community_size,
            internal_edges,
            avg_internal_degree,
            avg_pagerank,
            avg_authority,
            avg_betweenness,
            avg_local_clustering,
            earliest_post,
            latest_post
        )
        VALUES (
            src.metric_snapshot_id,
            src.community_id,
            src.community_size,
            src.internal_edges,
            src.avg_internal_degree,
            src.avg_pagerank,
            src.avg_authority,
            src.avg_betweenness,
            src.avg_local_clustering,
            src.earliest_post,
            src.latest_post
        );
END;
GO

-- Procedure: Get community summary
USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[GetCommunitySummary]    Script Date: 30/01/2026 11:07:47 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO


-- Procedure: Get community summary
CREATE OR ALTER PROCEDURE [dbo].[GetCommunitySummary]
    @metric_snapshot_id INT = NULL
AS
BEGIN
    -- If no snapshot specified, use most recent
    IF @metric_snapshot_id IS NULL
        SET @metric_snapshot_id = (
            SELECT TOP 1 metric_id FROM dbo.GlobalNetworkMetrics 
            ORDER BY analysis_timestamp DESC
        );
    
    SELECT 
        cs.community_id,
        cs.community_size,
        cs.internal_edges,
        cs.avg_internal_degree,
        cs.avg_pagerank,
        cs.avg_authority,
        cs.avg_local_clustering,
        COUNT(DISTINCT p.handle) AS member_count,
        tm.top_members
    FROM dbo.CommunityStats cs
    LEFT JOIN dbo.Person p ON p.community = cs.community_id
    CROSS APPLY (
        SELECT STRING_AGG(top_member.handle, ', ')
               WITHIN GROUP (ORDER BY top_member.pagerank DESC) AS top_members
        FROM (
            SELECT TOP (10) p2.handle, p2.pagerank
            FROM dbo.Person p2
            WHERE p2.community = cs.community_id
              AND p2.pagerank IS NOT NULL
            ORDER BY p2.pagerank DESC
        ) AS top_member
    ) AS tm
    WHERE cs.metric_snapshot_id = @metric_snapshot_id
    GROUP BY cs.community_id, cs.community_size, cs.internal_edges, 
             cs.avg_internal_degree, cs.avg_pagerank, cs.avg_authority,
             cs.avg_local_clustering, tm.top_members
    ORDER BY cs.community_size DESC;
END;
GO




-- Procedure: Compare metrics across analysis runs
USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[CompareMetricsOverTime]    Script Date: 30/01/2026 11:08:07 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO


-- Procedure: Compare metrics across analysis runs
CREATE OR ALTER PROCEDURE [dbo].[CompareMetricsOverTime]
    @top_n INT = 10
AS
BEGIN
    SET NOCOUNT ON;

    IF @top_n < 1
        THROW 50001, '@top_n must be at least 1.', 1;

    SELECT 
        TOP (@top_n)
        gm.analysis_timestamp,
        gm.network_size,
        gm.edge_count,
        gm.density,
        gm.global_clustering,
        gm.avg_path_length,
        gm.num_communities,
        gm.modularity,
        gm.giant_component_pct
    FROM dbo.GlobalNetworkMetrics gm
    ORDER BY gm.analysis_timestamp DESC;
END;
GO


USE [BlueSkyNet]
GO

/****** Object:  StoredProcedure [dbo].[sp_ComputeEdgeBetweenness]    Script Date: 30/01/2026 15:48:49 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO


CREATE OR ALTER     PROCEDURE [dbo].[sp_ComputeEdgeweight]
AS
BEGIN
    SET NOCOUNT ON;

    UPDATE r
    SET r.weight = CASE
        WHEN r.edgeEnds IS NULL
         AND r.repost_event_at IS NULL
         AND r.posted_on IS NULL
         AND r.edgeStarts IS NULL
        THEN 1.0
        ELSE EXP(-0.01 * CASE
            WHEN DATEDIFF(DAY,
                    COALESCE(r.edgeEnds, r.repost_event_at, r.posted_on, r.edgeStarts),
                    SYSUTCDATETIME()) > 0
            THEN DATEDIFF(DAY,
                    COALESCE(r.edgeEnds, r.repost_event_at, r.posted_on, r.edgeStarts),
                    SYSUTCDATETIME())
            ELSE 0
        END)
    END
    FROM dbo.Reposted AS r;
END;
GO

