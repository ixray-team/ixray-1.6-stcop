////////////////////////////////////////////////////////////////////////////
//	Module 		: level_graph_vertex.cpp
//	Created 	: 02.10.2001
//  Modified 	: 11.11.2003
//	Author		: Oles Shihkovtsov, Dmitriy Iassenev
//	Description : Level graph vertex functions
////////////////////////////////////////////////////////////////////////////

#include "stdafx.h"
#include "level_graph.h"
#include "game_level_cross_table.h"

float ILevelGraph::distance(const Fvector &position, const ILevelGraph::CVertex *vertex) const
{
	SContour				_contour;
	contour					(_contour,vertex);

	// calculate minimal distance
	float					best,dist;
	best					= distance(position,_contour.v1,_contour.v2);
	dist					= distance(position,_contour.v2,_contour.v3);
	if (dist < best)
		best				= dist;

	dist					= distance(position,_contour.v3,_contour.v4);
	if (dist < best)
		best				= dist;

	dist					= distance(position,_contour.v4,_contour.v1);
	if (dist < best)
		best				= dist;

	return					(best);
}

void ILevelGraph::choose_point(const Fvector &start_point, const Fvector &finish_point, const SContour &_contour, int node_id, Fvector &temp_point, int &saved_index) const
{
	SContour					tNextContour;
	SSegment					tNextSegment;
	Fvector						tCheckPoint1 = start_point, tCheckPoint2 = start_point, tIntersectPoint;
	contour						(tNextContour,node_id);
	intersect					(tNextSegment,tNextContour,_contour);
	u32							dwIntersect = intersect(start_point.x,start_point.z,finish_point.x,finish_point.z,tNextSegment.v1.x,tNextSegment.v1.z,tNextSegment.v2.x,tNextSegment.v2.z,&tIntersectPoint.x,&tIntersectPoint.z);
	if (!dwIntersect)
		return;
	for (int i=0; i<4; ++i) {
		switch (i) {
			case 0 : {
				tCheckPoint1	= tNextContour.v1;
				tCheckPoint2	= tNextContour.v2;
				break;
					 }
			case 1 : {
				tCheckPoint1	= tNextContour.v2;
				tCheckPoint2	= tNextContour.v3;
				break;
					 }
			case 2 : {
				tCheckPoint1	= tNextContour.v3;
				tCheckPoint2	= tNextContour.v4;
				break;
					 }
			case 3 : {
				tCheckPoint1	= tNextContour.v4;
				tCheckPoint2	= tNextContour.v1;
				break;
					 }
			default : NODEFAULT;
		}
		dwIntersect				= intersect(start_point.x,start_point.z,finish_point.x,finish_point.z,tCheckPoint1.x,tCheckPoint1.z,tCheckPoint2.x,tCheckPoint2.z,&tIntersectPoint.x,&tIntersectPoint.z);
		if (dwIntersect == LevelGraph::eLineIntersectionIntersect) {
			if (finish_point.distance_to_xz(tIntersectPoint) < finish_point.distance_to_xz(temp_point) + EPS_L) {
				temp_point = tIntersectPoint;
				saved_index = node_id;
			}
		}
		else
			if (dwIntersect == LevelGraph::eLineIntersectionEqual) {
				if (start_point.distance_to_xz(tCheckPoint1) > start_point.distance_to_xz(temp_point))
					if (start_point.distance_to_xz(tCheckPoint1) > start_point.distance_to_xz(tCheckPoint2)) {
						temp_point = tCheckPoint1;
						saved_index = node_id;
					}
					else {
						temp_point = tCheckPoint2;
						saved_index = node_id;
					}
				else
					if (start_point.distance_to_xz(tCheckPoint2) > start_point.distance_to_xz(temp_point)) {
						temp_point = tCheckPoint2;
						saved_index = node_id;
					}

			}
	}
}

float ILevelGraph::check_position_in_direction(u32 start_vertex_id, const Fvector &start_position, const Fvector &finish_position, const float max_distance) const
{
	SContour				_contour;
	const_iterator			I,E;
	int						saved_index, iPrevIndex = -1, iNextNode;
	Fvector					start_point = start_position, temp_point = start_position, finish_point = finish_position;
	float					fCurDistance = 0.f, fDistance = start_position.distance_to_xz(finish_position);
	u32						dwCurNode = start_vertex_id;

	while (!inside(vertex(dwCurNode),finish_position) && (fCurDistance < (fDistance + EPS_L))) {
		begin				(dwCurNode,I,E);
		saved_index			= -1;
		contour				(_contour,dwCurNode);
		for ( ; I != E; ++I) {
			iNextNode = value(dwCurNode,I);
			if (valid_vertex_id(iNextNode) && (iPrevIndex != iNextNode))
				choose_point(start_point,finish_point,_contour, iNextNode,temp_point,saved_index);
		}

		if (saved_index > -1) {
			fCurDistance	= start_point.distance_to_xz(temp_point);
			iPrevIndex		= dwCurNode;
			dwCurNode		= saved_index;
		}
		else
			return			(max_distance);
	}

	if (inside(vertex(dwCurNode),finish_position) && (std::abs(vertex_plane_y(*vertex(dwCurNode),finish_position.x,finish_position.z) - finish_position.y) < .5f))
		return				(start_point.distance_to_xz(finish_position));
	else
		return				(max_distance);
}

float ILevelGraph::mark_nodes_in_direction(u32 start_vertex_id, const Fvector &start_position, const Fvector &tDirection, float fDistance, xr_vector<u32> &tpaStack, xr_vector<bool> *tpaMarks) const
{
	Fvector					finish_point, direction = tDirection;
	direction.normalize		();
	finish_point.mul		(direction,fDistance);
	finish_point.add		(start_position);
	return					(mark_nodes_in_direction(start_vertex_id,start_position,finish_point,tpaStack,tpaMarks));
}

float ILevelGraph::mark_nodes_in_direction(u32 start_vertex_id, const Fvector &start_position, u32 finish_vertex_id, xr_vector<u32> &tpaStack, xr_vector<bool> *tpaMarks) const
{
	return					(mark_nodes_in_direction(start_vertex_id,start_position,vertex_position(finish_vertex_id),tpaStack,tpaMarks));
}

float ILevelGraph::mark_nodes_in_direction(u32 start_vertex_id, const Fvector &start_point, const Fvector &finish_point, xr_vector<u32> &tpaStack, xr_vector<bool> *tpaMarks) const
{
	SContour				_contour;
	const_iterator			I,E;
	int						saved_index, iPrevIndex = -1, iNextNode;
	Fvector					temp_point = start_point;
	float					fDistance = start_point.distance_to(finish_point), fCurDistance = 0.f;
	u32						dwCurNode = start_vertex_id;

	while (!inside(vertex(dwCurNode),finish_point) && (fCurDistance < (fDistance + EPS_L))) {
		begin				(dwCurNode,I,E);
		saved_index			= -1;
		contour				(_contour,dwCurNode);
		for ( ; I != E; ++I) {
			iNextNode = value(dwCurNode,I);
			if (valid_vertex_id(iNextNode) && (iPrevIndex != iNextNode))
				choose_point(start_point,finish_point,_contour, iNextNode,temp_point,saved_index);
		}

		if (saved_index > -1) {
			fCurDistance	= start_point.distance_to_xz(temp_point);
			iPrevIndex		= dwCurNode;
			dwCurNode		= saved_index;
		}
		else
			return(fCurDistance);

		if (tpaMarks)
			(*tpaMarks)[dwCurNode]	= true;
		tpaStack.push_back	(dwCurNode);
	}

	return					(fCurDistance);
}

float ILevelGraph::farthest_vertex_in_direction(u32 start_vertex_id, const Fvector &start_point, const Fvector &finish_point, u32 &finish_vertex_id, xr_vector<bool> *tpaMarks, bool check_accessability) const
{
	SContour				_contour;
	const_iterator			I,E;
	int						saved_index, iPrevIndex = -1, iNextNode;
	Fvector					temp_point = start_point;
	float					fDistance = start_point.distance_to(finish_point), fCurDistance = 0.f;
	u32						dwCurNode = start_vertex_id;

	while (!inside(vertex(dwCurNode),finish_point) && (fCurDistance < (fDistance + EPS_L))) {
		begin				(dwCurNode,I,E);
		saved_index			= -1;
		contour				(_contour,dwCurNode);
		for ( ; I != E; ++I) {
			iNextNode		= value(dwCurNode,I);
			if (valid_vertex_id(iNextNode) && (iPrevIndex != iNextNode))
				choose_point(start_point,finish_point,_contour, iNextNode,temp_point,saved_index);
		}

		if (saved_index > -1) {
			if (check_accessability && !is_accessible(saved_index))
				return		(fCurDistance);

			fCurDistance	= start_point.distance_to_xz(temp_point);
			iPrevIndex		= dwCurNode;
			dwCurNode		= saved_index;
		}
		else
			return			(fCurDistance);

		if (tpaMarks)
			(*tpaMarks)[dwCurNode]	= true;
		finish_vertex_id	= dwCurNode;
	}
	return					(fCurDistance);
}

bool ILevelGraph::create_straight_path(u32 start_vertex_id, const Fvector &start_point, const Fvector &finish_point, xr_vector<Fvector> &tpaOutputPoints, xr_vector<u32> &tpaOutputNodes, bool bAddFirstPoint, bool bClearPath) const
{
	return					(create_straight_path(start_vertex_id,v2d(start_point),v2d(finish_point),tpaOutputPoints,tpaOutputNodes,bAddFirstPoint,bClearPath));
}

void ILevelGraph::GetCellBounds(const CVertex& Cell, Fbox2& Bounds) const
{
	int X, Z;
	unpack_xz(Cell, X, Z);

	// Adjacent cells share the same signed half-cell index, even at index zero.
	// Rounding a world-space center before adding the half-size can leave gaps.
	const float Half = header().cell_size() * 0.5f;
	const auto& Origin = header().box().min;
	Bounds.min.set(float(2 * X - 1) * Half + Origin.x, float(2 * Z - 1) * Half + Origin.z);
	Bounds.max.set(float(2 * X + 1) * Half + Origin.x, float(2 * Z + 1) * Half + Origin.z);
}

// Keep visibility checks and path emission in the same compiled traversal even under /fp:fast.
ICN bool ILevelGraph::AdvanceStraightPath(SStraightPath& Path, const Fvector2& Start, const Fvector2& Finish,
	u32 DestXZ, Fvector2* Crossing) const
{
	// A straight path never needs to visit more cells than the graph contains.
	if (++Path.Steps >= header().vertex_count())
	{
		return false;
	}
	Fvector2 Direction;
	Direction.sub(Finish, Start);
	const bool AxisAligned = Direction.x == 0.f || Direction.y == 0.f;
	if (Path.Previous == u32(-1))
	{
		Fvector2 Center;
		unpack_xz(vertex(Path.Current), Center.x, Center.y);
		Path.DistanceSqr = _sqr(Center.x - Finish.x) + _sqr(Center.y - Finish.y);

		if (!AxisAligned)
		{
			// Recover exact grid centers and integral displacements only when they
			// reproduce the supplied float coordinates. Keep arbitrary offsets.
			const double Size = header().cell_size();
			const auto& Origin = header().box().min;
			int X, Z;
			unpack_xz(vertex(Path.Current), X, Z);
			const double StartX = Start.x == Center.x ? X * Size : double(Start.x) - Origin.x;
			const double StartZ = Start.y == Center.y ? Z * Size : double(Start.y) - Origin.z;
			const auto GridDelta = [Size](int From, int To, float Base, float Begin, float End, double LocalStart)
			{
				const double Delta = (To - From) * Size;
				if (Begin + float(Delta) == End)
				{
					return Delta;
				}
				const double Offset = To * Size;
				return (Base + float(Offset) == End ? Offset : double(End) - Base) - LocalStart;
			};
			const double DX = GridDelta(X, int(DestXZ / m_row_length), Origin.x, Start.x, Finish.x, StartX);
			const double DZ = GridDelta(Z, int(DestXZ % m_row_length), Origin.z, Start.y, Finish.y, StartZ);

			// Project each cell onto the line normal in grid coordinates. Growing
			// both neighbours by a world-space tolerance can select the wrong link.
			Path.NormalX = DZ * Size;
			Path.NormalZ = -DX * Size;
			Path.Offset = StartZ * DX - StartX * DZ;
			Path.Radius = (std::abs(DX) + std::abs(DZ)) * (0.5 * Size + EPS);
		}
	}

	// A line along a cell edge also touches the adjacent row at the same distance from the destination.
	// Prefer cells that get closer, otherwise the path can sidestep into a dead end next to a clear row.
	// The margin only has to exceed the rounding error of the squared distances.
	const float Margin = _sqr(header().cell_size()) * 0.05f;
	for (const float MaxDistanceSqr : {Path.DistanceSqr - Margin, Path.DistanceSqr})
	{
		const_iterator Link, End;
		begin(Path.Current, Link, End);
		for (; Link != End; ++Link)
		{
			const u32 Next = value(Path.Current, Link);
			if (Next == Path.Previous || Next == Path.Current || !valid_vertex_id(Next))
			{
				continue;
			}

			const CVertex& Cell = *vertex(Next);
			if (!AxisAligned)
			{
				int X, Z;
				unpack_xz(Cell, X, Z);
				if (std::abs(X * Path.NormalX + Z * Path.NormalZ + Path.Offset) > Path.Radius)
				{
					continue;
				}
			}

			Fbox2 Bounds;
			GetCellBounds(Cell, Bounds);
			if (AxisAligned && !Bounds.pick_exact(Start, Direction))
			{
				continue;
			}

			Fvector2 Center;
			Center.add(Bounds.min, Bounds.max);
			Center.mul(0.5f);
			const float DistanceSqr = _sqr(Center.x - Finish.x) + _sqr(Center.y - Finish.y);
			if (DistanceSqr > MaxDistanceSqr && Cell.position().xz() != DestXZ)
			{
				continue;
			}
			if (!is_accessible(Next))
			{
				return false;
			}

			if (Crossing)
			{
				// Intersect the entry edge relative to Start to avoid cancellation in world coordinates.
				if (Link == 0 || Link == 2)
				{
					Crossing->x = Link == 0 ? Bounds.max.x : Bounds.min.x;
					const float T = Direction.x != 0.f ? (Crossing->x - Start.x) / Direction.x : 0.f;
					Crossing->y = std::clamp(Start.y + T * Direction.y, Bounds.min.y, Bounds.max.y);
				}
				else
				{
					Crossing->y = Link == 1 ? Bounds.min.y : Bounds.max.y;
					const float T = Direction.y != 0.f ? (Crossing->y - Start.y) / Direction.y : 0.f;
					Crossing->x = std::clamp(Start.x + T * Direction.x, Bounds.min.x, Bounds.max.x);
				}
			}

			Path.Previous = Path.Current;
			Path.Current = Next;
			Path.DistanceSqr = DistanceSqr;
			return true;
		}
	}
	return false;
}

u32 ILevelGraph::check_position_in_direction_slow(u32 StartVertex, const Fvector2& Start, const Fvector2& Finish) const
{
	if (!valid_vertex_id(StartVertex) || !valid_vertex_position(v3d(Finish)))
	{
		return u32(-1);
	}

	const u32 DestXZ = vertex_position(v3d(Finish)).xz();
	SStraightPath Path{StartVertex};
	while (vertex(Path.Current)->position().xz() != DestXZ)
	{
		if (!AdvanceStraightPath(Path, Start, Finish, DestXZ, nullptr))
		{
			return u32(-1);
		}
	}
	return Path.Current;
}

bool ILevelGraph::check_vertex_in_direction_slow(u32 StartVertex, const Fvector2& Start, u32 FinishVertex) const
{
	if (!valid_vertex_id(FinishVertex))
	{
		return false;
	}

	// A different floor can share the same XZ coordinates.
	return check_position_in_direction_slow(StartVertex, Start, v2d(vertex_position(FinishVertex))) == FinishVertex;
}

IC  Fvector v3d(const Fvector2 &vector2d)
{
	return			(Fvector().set(vector2d.x,0.f,vector2d.y));
}

IC  Fvector2 v2d(const Fvector &vector3d)
{
	return			(Fvector2().set(vector3d.x,vector3d.z));
}

bool ILevelGraph::create_straight_path(u32 start_vertex_id, const Fvector2 &start_point, const Fvector2 &finish_point, xr_vector<Fvector> &tpaOutputPoints, xr_vector<u32> &tpaOutputNodes, bool bAddFirstPoint, bool bClearPath) const
{
	if (!valid_vertex_position(v3d(finish_point)))
		return				(false);

	u32						cur_vertex_id = start_vertex_id, prev_vertex_id = start_vertex_id;
	Fbox2					box;
	Fvector2				start, dest, dir;

	start					= start_point;
	dest					= finish_point;
	dir.sub					(dest,start);
	u32						dest_xz = vertex_position(v3d(dest)).xz();
	Fvector2				temp;
	Fvector					pos3d;
	unpack_xz				(vertex(start_vertex_id),temp.x,temp.y);

	if (bClearPath) {
		tpaOutputPoints.clear	();
		tpaOutputNodes.clear	();
	}
	if (bAddFirstPoint) {
		pos3d				= v3d(start_point);
		pos3d.y				= vertex_plane_y(start_vertex_id,start_point.x,start_point.y);
		tpaOutputPoints.push_back(pos3d);
		tpaOutputNodes.push_back(start_vertex_id);
	}

	float					cur_sqr = _sqr(temp.x - dest.x) + _sqr(temp.y - dest.y);
	for (;;) {
		const_iterator		I,E;
		begin				(cur_vertex_id,I,E);
		bool				found = false;
		for ( ; I != E; ++I) {
			u32				next_vertex_id = value(cur_vertex_id,I);
			if ((next_vertex_id == prev_vertex_id) || !valid_vertex_id(next_vertex_id))
				continue;
			CVertex			*v = vertex(next_vertex_id);
			GetCellBounds(*v, box);
			if (box.pick_exact(start,dir)) {
				Fvector2		temp;
				temp.add		(box.min,box.max);
				temp.mul		(.5f);
				float			dist = _sqr(temp.x - dest.x) + _sqr(temp.y - dest.y);
				if (dist > cur_sqr)
					continue;

				Fvector2		next1, next2;
#ifdef DEBUG
				next1			= next2 = Fvector2().set(0.f,0.f);
#endif
				Fvector			tIntersectPoint;

				switch (I) {
					case 0 : {
						next1		= box.max;
						next2.set	(box.max.x,box.min.y);
						break;
					}
					case 1 : {
						next1		= box.min;
						next2.set	(box.max.x,box.min.y);
						break;
					}
					case 2 : {
						next1		= box.min;
						next2.set	(box.min.x,box.max.y);
						break;
					}
					case 3 : {
						next1		= box.max;
						next2.set	(box.min.x,box.max.y);
						break;
					}
					default : NODEFAULT;
				}
				VERIFY			(_valid(next1));
				VERIFY			(_valid(next2));
				u32				dwIntersect = intersect(start_point.x,start_point.y,finish_point.x,finish_point.y,next1.x,next1.y,next2.x,next2.y,&tIntersectPoint.x,&tIntersectPoint.z);
				if (!dwIntersect)
					continue;
				tIntersectPoint.y = vertex_plane_y(vertex(cur_vertex_id),tIntersectPoint.x,tIntersectPoint.z);

				tpaOutputPoints.push_back(tIntersectPoint);
				tpaOutputNodes.push_back(cur_vertex_id);

				if (dest_xz == v->position().xz())
					return		(true);
				
				cur_sqr			= dist;
				found			= true;
				prev_vertex_id	= cur_vertex_id;
				cur_vertex_id	= next_vertex_id;
				break;
			}
		}
		if (!found)
			return				(false);
	}
}

float ILevelGraph::cover_in_direction(float fAngle, float b1, float b0, float b3, float b2) const
{
	float fResult;
	
	if (fAngle < PI_DIV_2)
		;
	else
		if (fAngle < PI) {
			fAngle	-= PI_DIV_2;
			b0		= b1;
			b1		= b2;
		}
		else
			if (fAngle < 3*PI_DIV_2) {
				fAngle -= PI;
				b0		= b2;
				b1		= b3;
			}
			else {
				fAngle -= 3*PI_DIV_2;
				b1		= b0;
				b0		= b3;
			}
	fResult = (b1 - b0)*fAngle/PI_DIV_2 + b0;
	return(fResult);
}

bool ILevelGraph::neighbour_in_direction	(const Fvector &direction, u32 start_vertex_id) const
{
	u32						cur_vertex_id = start_vertex_id, prev_vertex_id = u32(-1);
	Fbox2					box;
	Fvector2				identity, start, dest, dir;

	identity.x = identity.y	= header().cell_size()*.5f;
	start					= v2d(vertex_position(start_vertex_id));
	dir						= v2d(direction);
	dir.normalize_safe		();
	dest					= dir;
	dest.mul				(header().cell_size()*4.f);
	dest.add				(start);
	Fvector2				temp;
	unpack_xz				(vertex(start_vertex_id),temp.x,temp.y);

	float					cur_sqr = _sqr(temp.x - dest.x) + _sqr(temp.y - dest.y);
	const_iterator			I,E;
	begin					(cur_vertex_id,I,E);
	for ( ; I != E; ++I) {
		u32					next_vertex_id = value(cur_vertex_id,I);
		if ((next_vertex_id == prev_vertex_id) || !is_accessible(next_vertex_id))
			continue;
		unpack_xz			(vertex(next_vertex_id),temp.x,temp.y);
		box.min				= box.max = temp;
		box.grow			(identity);
		if (box.pick_exact(start,dir)) {
			Fvector2		temp;
			temp.add		(box.min,box.max);
			temp.mul		(.5f);
			float			dist = _sqr(temp.x - dest.x) + _sqr(temp.y - dest.y);
			if (dist > cur_sqr)
				continue;
			return			(true);
		}
	}
	return					(false);
}
