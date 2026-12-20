////////////////////////////////////////////////////////////////////////////
//	Module 		: level_graph.cpp
//	Created 	: 02.10.2001
//  Modified 	: 11.11.2003
//	Author		: Oles Shihkovtsov, Dmitriy Iassenev
//	Description : Level graph
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "level_graph.h"
#include "../../../../xrEngine/AI/level_graph_format.h"

const char* LEVEL_GRAPH_NAME = "level.ai";

CLevelGraph::CLevelGraph(const char* filename) : m_reader(nullptr)
{
	string256 file_name;
	xr_strconcat(file_name, filename, LEVEL_GRAPH_NAME);
	m_reader = FS.r_open(file_name);
	m_header = &EmptyHeader;
	m_nodes = nullptr;
	m_row_length = m_column_length = m_max_x = m_max_z = 0;
	if (m_reader == nullptr || m_reader->length() < sizeof(CHeader))
	{
		Msg("! CLevelGraph: AI-map '%s' is missing or has a truncated header; using an empty graph", file_name);
		FS.r_close(m_reader);
		return;
	}

	m_header = (CHeader*)m_reader->pointer();
	LevelGraphFormat::Limits limits = {};
	const bool supported = LevelGraphFormat::GetLimits(header().version(), limits);
	const u64 nodeBytes = u64(header().vertex_count()) * limits.RecordSize;
	const bool complete = u64(m_reader->length() - sizeof(CHeader)) >= nodeBytes;
	if (!supported || header().vertex_count() == 0 || header().cell_size() <= 0.f || !complete)
	{
		Msg("! CLevelGraph: AI-map '%s' has unsupported version %u or truncated node data; using an empty graph", file_name, header().version());
		FS.r_close(m_reader);
		m_header = &EmptyHeader;
		return;
	}

	m_reader->advance(sizeof(CHeader));
	m_nodes = new CVertex[header().vertex_count()];
	for (u32 index = 0; index < header().vertex_count(); ++index)
	{
		LevelGraphFormat::ReadNode(*m_reader, header().version(), m_nodes[index]);
	}

	m_row_length = iFloor((header().box().max.z - header().box().min.z) / header().cell_size() + EPS_L + 1.5f);
	m_column_length = iFloor((header().box().max.x - header().box().min.x) / header().cell_size() + EPS_L + 1.5f);
	m_access_mask.assign(header().vertex_count(), true);
	unpack_xz(vertex_position(header().box().max), m_max_x, m_max_z);
}

CLevelGraph::~CLevelGraph()
{
	FS.r_close(m_reader);
	xr_delete(m_nodes);
}
