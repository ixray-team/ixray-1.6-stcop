////////////////////////////////////////////////////////////////////////////
//	Module 		: restricted_object_obstacle.h
//	Created 	: 18.08.2004
//  Modified 	: 23.08.2004
//	Author		: Dmitriy Iassenev
//	Description : Restricted object with obstacles' avoidance
////////////////////////////////////////////////////////////////////////////

#pragma once

#include "restricted_object.h"

class obstacles_query;

class CRestrictedObjectObstacle : public CRestrictedObject {
private:
	typedef CRestrictedObject	inherited;

private:
	obstacles_query				&m_static_query;
	const obstacles_query		&m_dynamic_query;

private:
			void				apply						(const obstacles_query &query, const u32 &start_vertex_id) const;
			void				apply						(const obstacles_query &query, const Fvector &start_position, const Fvector &dest_position) const;
			void				apply						(const obstacles_query &query, const u32 &start_vertex_id, const u32 &dest_vertex_id) const;

public:
	CRestrictedObjectObstacle(const CRestrictedObjectObstacle& other) = delete;
	CRestrictedObjectObstacle& operator=(const CRestrictedObjectObstacle& other) = delete;

								CRestrictedObjectObstacle	(CCreature *object, obstacles_query &static_query, const obstacles_query &dynamic_query);
	virtual	void				add_border					(u32 start_vertex_id, float radius) const;
	virtual	void				add_border					(const Fvector &start_position, const Fvector &dest_position) const;
	virtual	void				add_border					(u32 start_vertex_id, u32 dest_vertex_id) const;
	virtual	void				remove_border				() const;

	static constexpr u32 ObstacleSearchLimit = 4096;
	u32 LevelPathIterationLimit(u32 Limit) const override;

	IC	const obstacles_query	&static_query				() const
	{
		VERIFY					(!applied());
		return					(m_static_query);
	}

	IC	const obstacles_query	&dynamic_query				() const
	{
		VERIFY					(!applied());
		return					(m_dynamic_query);
	}
};
