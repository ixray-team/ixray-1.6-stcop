#pragma once
#include "compiler.h"

using Cover = float[4];

namespace CoverBuilder
{
	static bool valid_vertex_id(const u32& vertex_id)
	{
		return vertex_id < g_nodes.size();
	}

	static bool cover(const vertex& v, u32 index0, u32 index1)
	{
		return					(
			valid_vertex_id(v.n[index0]) &&
			valid_vertex_id(g_nodes[v.n[index0]].n[index1])
			);
	}

	static bool critical_point(const vertex& v, u32 index, u32 index0, u32 index1)
	{
		return					(
			!valid_vertex_id(v.n[index]) &&
			(
				!valid_vertex_id(v.n[index0]) ||
				!valid_vertex_id(v.n[index1]) ||
				cover(v, index0, index) ||
				cover(v, index1, index)
				)
			);
	}

	static bool is_cover(const vertex& v)
	{
		return					(
			critical_point(v, 0, 1, 3) ||
			critical_point(v, 2, 1, 3) ||
			critical_point(v, 1, 0, 2) ||
			critical_point(v, 3, 0, 2)
			);
	}


	static bool vertex_in_direction(const u32& start_vertex_id, const u32& target_vertex_id)
	{
		const Fvector& finish_position = g_nodes[target_vertex_id].Pos;
		u32						cur_vertex_id = start_vertex_id, prev_vertex_id = u32(-1);
		Fbox2					box;
		Fvector2				identity, start, dest, dir;

		identity.x = identity.y = g_params.fPatchSize * .5f;
		const Fvector& start_position = g_nodes[start_vertex_id].Pos;
		start = Fvector2().set(start_position.x, start_position.z);
		dest.set(finish_position.x, finish_position.z);
		dir.sub(dest, start);
		Fvector2				temp;
		temp = start;

		float					cur_sqr = _sqr(temp.x - dest.x) + _sqr(temp.y - dest.y);
		for (;;) {
			bool				found = false;
			for (int I = 0, E = 4; I != E; ++I) {
				u32				next_vertex_id = g_nodes[cur_vertex_id].n[I];
				if ((next_vertex_id == prev_vertex_id) || !valid_vertex_id(next_vertex_id))
					continue;

				const Fvector& position = g_nodes[next_vertex_id].Pos;
				temp = Fvector2().set(position.x, position.z);
				box.min = box.max = temp;
				box.grow(identity);
				if (box.pick_exact(start, dir)) {
					if (next_vertex_id == target_vertex_id)
						return		(true);

					Fvector2		temp_;
					temp_.add(box.min, box.max);
					temp_.mul(.5f);
					float			dist = _sqr(temp_.x - dest.x) + _sqr(temp_.y - dest.y);
					if (dist > cur_sqr)
						continue;

					cur_sqr = dist;
					found = true;
					prev_vertex_id = cur_vertex_id;
					cur_vertex_id = next_vertex_id;
					break;
				}
			}

			if (!found)
				return			(false);
		}
	}

	// Each worker owns its scratch buffers. Only block scheduling and progress are shared.
	class NodeScheduler
	{
		static constexpr u32 BlockSize = 64;
		const char* Stage;
		const u32 Count = static_cast<u32>(g_nodes.size());
		xr_atomic_u32 Next{0};
		xr_atomic_u32 Completed{0};

	public:
		explicit NodeScheduler(const char* Name)
			: Stage(Name) {}

		template <typename Function>
		void Process(Function ProcessNode)
		{
			for (;;)
			{
				const u32 First = Next.fetch_add(BlockSize, std::memory_order_relaxed);
				if (First >= Count)
				{
					return;
				}

				const u32 End = std::min(First + BlockSize, Count);
				for (u32 ID = First; ID < End; ++ID)
				{
					ProcessNode(ID);
				}

				const u32 Processed = End - First;
				const u32 Previous = Completed.fetch_add(Processed, std::memory_order_relaxed);
				const u32 Done = Previous + Processed;
				if (Done == Count || Done / 1024 != Previous / 1024)
				{
					AditionalData("%s: %u/%u", Stage, Done, Count);
				}
			}
		}
	};

	void Interpolate(const xr_vector<u8>& CoverNodes, size_t Workers);
}
