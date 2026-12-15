USE [BlueSkyNet]
GO

/****** Object:  Table [dbo].[NetworkLevelMetrics]    Script Date: 15/12/2026 09:50:12 ******/
IF  EXISTS (SELECT * FROM sys.objects WHERE object_id = OBJECT_ID(N'[dbo].[NetworkLevelMetrics]') AND type in (N'U'))
DROP TABLE [dbo].[NetworkLevelMetrics]
GO

/****** Object:  Table [dbo].[NetworkLevelMetrics]    Script Date: 15/12/2026 09:50:12 ******/
SET ANSI_NULLS ON
GO

SET QUOTED_IDENTIFIER ON
GO

CREATE TABLE [dbo].[NetworkLevelMetrics](
	[analysis_timestamp] [float] NULL,
	[method] [nvarchar](255) NULL,
	[network_size] [float] NULL,
	[edge_count] [int] NULL,
	[dyad_count] [float] NULL,
	[density] [float] NULL,
	[mutual_pairs] [float] NULL,
	[asymetric_pairs] [float] NULL,
	[isolated_nodes] [float] NULL,
	[diameter] [float] NULL,
	[avg_path_length] [float] NULL,
	[neighbours_average] [float] NULL,
	[reciprocity_default] [float] NULL,
	[reciprocity_ratio] [float] NULL,
	[average_in_degree] [float] NULL,
	[average_out_degree] [float] NULL,
	[most_replied_to] [nvarchar](255) NULL,
	[most_active_replier] [nvarchar](255) NULL,
	[num_components] [int] NULL,
	[largest_component_size] [int] NULL,
	[giant_component_pct] [float] NULL,
	[transitivity_val] [float] NULL,
	[avg_local_clustering] [float] NULL,
	[centralization_in] [float] NULL
) ON [DataFile]
GO

