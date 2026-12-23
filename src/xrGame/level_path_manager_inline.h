////////////////////////////////////////////////////////////////////////////
//	Module 		: level_path_manager.h
//	Created 	: 02.10.2001
//  Modified 	: 12.11.2003
//	Author		: Dmitriy Iassenev
//	Description : Level path manager inline functions
////////////////////////////////////////////////////////////////////////////

#pragma once

extern xr_atomic_bool g_LogStalkerBehavior;

#define TEMPLATE_SPECIALIZATION template <\
	typename _VertexEvaluator,\
	typename _vertex_id_type,\
	typename _index_type\
>

#define CLevelManagerTemplate CBasePathManager<ILevelGraph,_VertexEvaluator,_vertex_id_type,_index_type>

TEMPLATE_SPECIALIZATION
IC	CLevelManagerTemplate::CBasePathManager	(CRestrictedObject *object) :
	inherited(object)
{
}

TEMPLATE_SPECIALIZATION
IC	void CLevelManagerTemplate::reinit(const ILevelGraph *graph)
{
	inherited::reinit			(graph);
}

TEMPLATE_SPECIALIZATION
IC	bool CLevelManagerTemplate::actual() const
{
	return						(inherited::actual(this->m_object->object().ai_location().level_vertex_id(), this->dest_vertex_id()));
}

TEMPLATE_SPECIALIZATION
IC	void CLevelManagerTemplate::build_path	(const _vertex_id_type start_vertex_id, const _vertex_id_type dest_vertex_id)
{
	PROF_EVENT("Build Path/Level Path");
	
	THROW						(ai().level_graph().valid_vertex_id(start_vertex_id) && ai().level_graph().valid_vertex_id(dest_vertex_id));
	
	const bool TraceSearch = g_LogStalkerBehavior.load(std::memory_order_relaxed) &&
		(this->m_failed_start_vertex_id != start_vertex_id || this->m_failed_dest_vertex_id != dest_vertex_id);
	CTimer SearchTimer;
	if (TraceSearch)
	{
		SearchTimer.Start();
	}
	inherited::build_path		(start_vertex_id,dest_vertex_id);

	if (TraceSearch)
	{
		const float SearchMilliseconds = SearchTimer.GetElapsed_ms_f();
		if (this->failed() || SearchMilliseconds >= 5.f)
		{
			const u32 IterationLimit = this->m_object->LevelPathIterationLimit(this->evaluator()->max_iteration_count);
			Msg("[ai_path] level npc=%s frame=%u start=%u dest=%u result=%s ms=%.3f iteration_limit=%u",
				*this->m_object->object().cName(), Device.dwFrame, start_vertex_id, dest_vertex_id,
				this->failed() ? "failed" : "ok", SearchMilliseconds, IterationLimit);
		}
	}

#ifdef DEBUG
	if (this->failed()) {
		Msg						("! NPC %s couldn't build path from \n~ [%d][%f][%f][%f]\n~ to\n~ [%d][%f][%f][%f]",*this->m_object->object().cName(),start_vertex_id,VPUSH(ai().level_graph().vertex_position(start_vertex_id)),dest_vertex_id,VPUSH(ai().level_graph().vertex_position(dest_vertex_id)));
	}
#endif
}

TEMPLATE_SPECIALIZATION
IC	void CLevelManagerTemplate::before_search			(const _vertex_id_type start_vertex_id, const _vertex_id_type dest_vertex_id)
{
	if (this->m_object) {
		this->m_object->add_border	(start_vertex_id,dest_vertex_id);
		VERIFY					(!this->m_object->applied() || ai().level_graph().is_accessible(start_vertex_id));
		VERIFY					(!this->m_object->applied() || ai().level_graph().is_accessible(dest_vertex_id));
	}
}

TEMPLATE_SPECIALIZATION
IC	void CLevelManagerTemplate::after_search			()
{
	if (this->m_object)
		this->m_object->remove_border();
}

TEMPLATE_SPECIALIZATION
IC	bool CLevelManagerTemplate::check_vertex			(const _vertex_id_type vertex_id) const
{
	return						(inherited::check_vertex(vertex_id) && (!this->m_object || this->object().accessible(vertex_id)));
}

TEMPLATE_SPECIALIZATION
IC	void CLevelManagerTemplate::on_restrictions_change	()
{
	this->m_failed_start_vertex_id	= _vertex_id_type(-1);
	this->m_failed_dest_vertex_id		= _vertex_id_type(-1);
}

#undef TEMPLATE_SPECIALIZATION
#undef CLevelManagerTemplate

