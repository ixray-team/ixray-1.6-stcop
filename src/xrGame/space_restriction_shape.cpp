////////////////////////////////////////////////////////////////////////////
//	Module 		: space_restriction_shape.cpp
//	Created 	: 17.08.2004
//  Modified 	: 27.08.2004
//	Author		: Dmitriy Iassenev
//	Description : Space restriction shape
////////////////////////////////////////////////////////////////////////////

#include "StdAfx.h"
#include "space_restriction_shape.h"
#include "ai_space.h"
#include "level_graph.h"
#include "space_restrictor.h"
#include "graph_engine.h"
#include "RestrictionVertexRange.h"
#include "ImUtils/AIGridEditor.h"

struct CBorderMergePredicate {
	CSpaceRestrictionShape			*m_restriction;
	Fvector2						m_center;
	float							m_max_distance_sqr;

	IC			CBorderMergePredicate	(CSpaceRestrictionShape *restriction)
	{
		m_restriction				= restriction;
		Fvector						center;
		restriction->m_restrictor->Center(center);
		m_center.set				(center.x,center.z);
		m_max_distance_sqr			= _sqr(restriction->m_restrictor->Radius() + ai().level_graph().header().cell_size());
	}

	IC	void	operator()				(const ILevelGraph::CVertex &vertex) const
	{
		float						x, z;
		ai().level_graph().unpack_xz(vertex.position(),x,z);
		if (_sqr(x - m_center.x) + _sqr(z - m_center.y) > m_max_distance_sqr)
			return;

		if (m_restriction->inside(ai().level_graph().vertex_id(&vertex),true) && !m_restriction->inside(ai().level_graph().vertex_id(&vertex),false))
			m_restriction->m_border.push_back	(ai().level_graph().vertex_id(&vertex));
	}

	IC	bool operator()					(u32 level_vertex_id) const
	{
		return						(m_restriction->inside(level_vertex_id,false));
	}

	void Collect(const Fvector& Start, const Fvector& EndPosition) const
	{
		const auto& Graph = ai().level_graph();
		if (Device.IsEditorMode() || Graph.EditorRevision != 0 || !Graph.HasNativeVertexOrder() || HasAIGridEditorPatch())
		{
			Graph.iterate_vertices(Start, EndPosition, *this);
			return;
		}
		const u32 Count = Graph.header().vertex_count();
		if (Count == 0)
		{
			return;
		}
		const auto* Nodes = Graph.vertex(u32(0));
		const auto* Begin = Nodes;
		const auto* End = Nodes + Count;
		if (Graph.valid_vertex_position(Start))
		{
			Begin = std::lower_bound(Nodes, End, Graph.vertex_position(Start).xz(), [](const ILevelGraph::CVertex& Node, u32 Key)
			{
				return Node.position().xz() < Key;
			});
		}
		if (Graph.valid_vertex_position(EndPosition))
		{
			End = std::upper_bound(Nodes, End, Graph.vertex_position(EndPosition).xz(), [](u32 Key, const ILevelGraph::CVertex& Node)
			{
				return Key < Node.position().xz();
			});
			if (End != Nodes + Count)
			{
				++End;
			}
		}
		const float Radius = _sqrt(m_max_distance_sqr);
		const float CellSize = Graph.header().cell_size();
		const float OriginZ = Graph.header().box().min.z;
		const int FirstZ = std::max(0, iFloor((m_center.y - Radius - OriginZ) / CellSize) - 1);
		const int LastZ = std::min(int(Graph.row_length()) - 1, iCeil((m_center.y + Radius - OriginZ) / CellSize) + 1);
		if (FirstZ <= LastZ)
		{
			RestrictionVertexRange::Visit(Begin, End, Graph.row_length(), u32(FirstZ), u32(LastZ), *this);
		}
	}
};


#ifdef DEBUG
struct CShapeTestPredicate {
	CSpaceRestrictionShape			*m_restriction;

	IC			CShapeTestPredicate		(CSpaceRestrictionShape *restriction)
	{
		m_restriction				= restriction;
	}

	IC	void	operator()				(const ILevelGraph::CVertex &vertex) const
	{
		if (m_restriction->inside(ai().level_graph().vertex_id(&vertex),false))
			m_restriction->m_test_storage.push_back(ai().level_graph().vertex_id(&vertex));
	}
};
#endif


void CSpaceRestrictionShape::fill_shape		(const CCF_Shape::shape_def &shape)
{
	Fvector							start,dest;
	switch (shape.type) {
		case 0 : {
			start.sub				(Fvector().set(shape.data.sphere.P),Fvector().set(shape.data.sphere.R,0.f,shape.data.sphere.R));
			dest.add				(Fvector().set(shape.data.sphere.P),Fvector().set(shape.data.sphere.R,0.f,shape.data.sphere.R));
			start.add				(m_restrictor->Position());
			dest.add				(m_restrictor->Position());
			break;
		}
		case 1 : {
			Fvector					points[8] = {
				Fvector().set(-.5f,-.5f,-.5f),
				Fvector().set(-.5f,-.5f,+.5f),
				Fvector().set(-.5f,+.5f,-.5f),
				Fvector().set(-.5f,+.5f,+.5f),
				Fvector().set(+.5f,-.5f,-.5f),
				Fvector().set(+.5f,-.5f,+.5f),
				Fvector().set(+.5f,+.5f,-.5f),
				Fvector().set(+.5f,+.5f,+.5f)
			};
			start					= Fvector().set(flt_max,flt_max,flt_max);
			dest					= Fvector().set(flt_min,flt_min,flt_min);
			Fmatrix					Q;
			Q.mul_43				(m_restrictor->XFORM(),shape.data.Box.box);
			Fvector					temp;
			for (int i=0; i<8; ++i) {
                Q.transform_tiny	(temp,points[i]);
				start.x				= std::min(start.x,temp.x);
				start.y				= std::min(start.y,temp.y);
				start.z				= std::min(start.z,temp.z);
				dest.x				= std::max(dest.x,temp.x);
				dest.y				= std::max(dest.y,temp.y);
				dest.z				= std::max(dest.z,temp.z);
			}
			break;
		}
		default : NODEFAULT;
	}
	CBorderMergePredicate(this).Collect(start, dest);

#ifdef DEBUG
	ai().level_graph().iterate_vertices(start,dest,CShapeTestPredicate(this));
#endif
}

void CSpaceRestrictionShape::build_border	()
{
	m_border.clear					();
	CCF_Shape						*shape = smart_cast<CCF_Shape*>(m_restrictor->collidable.model);
	VERIFY							(shape);
	xr_vector<CCF_Shape::shape_def>::const_iterator	I = shape->Shapes().begin();
	xr_vector<CCF_Shape::shape_def>::const_iterator	E = shape->Shapes().end();
	for ( ; I != E; ++I)
		fill_shape					(*I);
	
	{
		m_border.erase				(
			std::remove_if(
				m_border.begin(),
				m_border.end(),
				CBorderMergePredicate(this)
			),
			m_border.end()
		);
	}

	process_borders					();

	//VERIFY3							(!border().empty(),"space restrictor has no border",*m_restrictor->cName());

#ifdef DEBUG
	test_correctness				();
#endif
}

#ifdef DEBUG
void CSpaceRestrictionShape::test_correctness	()
{
	m_correct					= true;
	
	if (m_test_storage.empty()) return;

	// leave only unique nodes in m_test_storage
	std::sort					(m_test_storage.begin(),m_test_storage.end());
	m_test_storage.erase		(
		std::unique(
			m_test_storage.begin(),
			m_test_storage.end()
		),
		m_test_storage.end()
	);
	
	
	// flood
	ai().level_graph().set_mask		(border());

	xr_vector<u32>					nodes;
	ai().level_graph().Search(m_test_storage.back(), m_test_storage.back(), nodes,6000,0xFFFFFFFF,65530);
	ai().level_graph().clear_mask	(border());
	
	// compare
	m_correct						= (m_test_storage.size() == nodes.size());
	


	//////////////////////////////////////////////////////////////////////////
	// SHOW NODES THAT NOT FLOODED
	//////////////////////////////////////////////////////////////////////////
	
	//if (!m_correct && (xr_strcmp(*m_restrictor->cName(), "agr_factory_hold_restrictor") == 0)) {
	//	bool flood_less = m_test_storage.size() > nodes.size();

	//	Msg("NOT Correct restrictor: [%s], flood less = [%u] Dump unique nodes: ", *m_restrictor->cName(), flood_less);

	//	xr_vector<u32>::iterator src_b, src_e, tgt_b, tgt_e;
	//	
	//	u32 index = 1;
	//	if (m_test_storage.size() > nodes.size()) {
	//		src_b = m_test_storage.begin();
	//		src_e = m_test_storage.end();
	//		tgt_b = nodes.begin();
	//		tgt_e = nodes.end();
	//	} else {
	//		src_b = nodes.begin();
	//		src_e = nodes.end();
	//		tgt_b = m_test_storage.begin();
	//		tgt_e = m_test_storage.end();
	//	}
	//	
	//	xr_vector<u32>::iterator I = src_b;
	//	xr_vector<u32>::iterator E = src_e;

	//	for (; I != E; ++I) {
	//		xr_vector<u32>::iterator II = tgt_b;
	//		xr_vector<u32>::iterator EE = tgt_e;

	//		bool b_found = false;				
	//		for (; II != EE; ++II) {
	//			if ((*I) == (*II)) {
	//				b_found = true;
	//				break;
	//			}
	//		}

	//		if (!b_found) {
	//			Msg("Node%u :: index[%u]:: position[%f,%f,%f]", index, (*I), VPUSH(ai().level_graph().vertex_position((*I))));
	//			index ++;
	//		}

	//	}
	//}
}
#endif

bool CSpaceRestrictionShape::inside	(const Fsphere &sphere)
{
	VERIFY							(m_restrictor);
	return							(m_restrictor->inside(sphere));
}

shared_str	CSpaceRestrictionShape::name() const
{
	VERIFY							(m_restrictor);
	return							(m_restrictor->cName());
}

Fsphere CSpaceRestrictionShape::sphere	() const
{
	Fsphere							result;
	m_restrictor->Center			(result.P);
	result.R						= m_restrictor->Radius();
	return							(result);
}
