#include "StdAfx.h"
#include "../Build/Build.h"
#include "OGF_Face.h"
#include "NvTriStrip.h"
#include "VertexCache.h"
#include <meshoptimizer.h>
#include "../../UI/CompilersUI.h"

int xrSimulate (xr_vector<u16> &indices, int iCacheSize )
{
	VertexCache C(iCacheSize);

	int count=0;
	for (u32 i=0; i<indices.size(); i++)
	{
		int id = indices[i];
		if (C.InCache(id)) continue;
		count++;
		C.AddEntry(id);
	}
	return count;
}

void xrStripify		(xr_vector<u16> &indices, xr_vector<u16> &perturb, int iCacheSize, int iMinStripLength)
{
	SetCacheSize	(iCacheSize);
	SetMinStripSize	(iMinStripLength);
	SetListsOnly	(true);

	// Generate strips
	xr_vector<PrimitiveGroup>	PGROUP;
	GenerateStrips	(&*indices.begin(),(u32)indices.size(),PGROUP);
	R_ASSERT		(PGROUP.size()==1);
	R_ASSERT		(PGROUP[0].type==PT_LIST);
	if (indices.size()!=PGROUP[0].numIndices)	throw "Stripify failed.";

	// Remap indices
	xr_vector<PrimitiveGroup>	xPGROUP;
	RemapIndices	(PGROUP,u16(perturb.size()),xPGROUP);
	R_ASSERT		(xPGROUP.size()==1);
	R_ASSERT		(xPGROUP[0].type==PT_LIST);

	// Build perturberation table
	for(u32 index = 0; index < PGROUP[0].numIndices; index++)
	{
		u16 oldIndex = PGROUP[0].indices	[index];
		int newIndex = xPGROUP[0].indices	[index];
		R_ASSERT(oldIndex<(int)perturb.size());
		R_ASSERT(newIndex<(int)perturb.size());
		perturb[newIndex] = oldIndex;
	}

	// Copy indices
	Memory.mem_copy	(&*indices.begin(),xPGROUP[0].indices,(u32)indices.size()*sizeof(u16));

	// Release memory
	xPGROUP.clear	();
	PGROUP.clear	();
}

namespace
{
void OptimizeFastPath(vec_XV& Vertices, vecOGF_F& Faces)
{
	if (Faces.empty())
	{
		return;
	}

	// Expand packed u16 faces once for both meshoptimizer passes.
	xr_vector<u32> Indices;
	Indices.reserve(Faces.size() * 3);
	for (const auto& Face : Faces)
	{
		for (u16 Index : Face.v)
		{
			CHECK_OR_EXIT(Index < Vertices.size(), "Invalid fast path vertex index");
			Indices.push_back(Index);
		}
	}

	meshopt_optimizeVertexCache(Indices.data(), Indices.data(), Indices.size(), Vertices.size());
	const size_t VertexCount = meshopt_optimizeVertexFetch(Vertices.data(), Indices.data(), Indices.size(), Vertices.data(), Vertices.size(), sizeof(x_vertex));
	Vertices.resize(VertexCount);

	auto Next = Indices.begin();
	for (auto& Face : Faces)
	{
		for (auto& Index : Face.v)
		{
			Index = static_cast<u16>(*Next++);
		}
	}
}
} // namespace

void OGF::Stripify()
{
	// Progressive index ranges and vertex prefixes are fixed by the slide windows.
	if (progressive_test())
	{
		return;
	}

	OptimizeFastPath(fast_path_data.vertices, fast_path_data.faces);

	if (!gCompilerMode.LC_OGF_STRIPTIFY)			return;

 	// normal verts
	try
	{
		if (data.faces.empty()) return;
 
		xr_vector<u16>	indices, permute;

		// Stripify
		u16* F = (u16*)&*data.faces.begin();
		indices.assign(F, F + (data.faces.size() * 3));
		permute.resize(data.vertices.size());
		xrStripify(indices, permute, c_vCacheSize, 0);

		// Copy faces
		CopyMemory(&*data.faces.begin(), &*indices.begin(), (u32)indices.size() * sizeof(u16));

		// Permute vertices
		vecOGF_V temp_list = data.vertices;
		for (u32 i = 0; i < temp_list.size(); i++)
			data.vertices[i] = temp_list[permute[i]];
	}
	catch (...) 
	{
		clMsg("ERROR: [slow-vert] Stripifying failed. Dump below.");
		DumpFaces();
	}
}

void OGF::DumpFaces()
{
	clMsg	("normal:");
	for (u32 i=0; i<data.faces.size(); i++)
		clMsg("face #%4d: %4d %4d %4d",i,int(data.faces[i].v[0]),int(data.faces[i].v[1]),int(data.faces[i].v[2]));
	clMsg	("fast:");
	for (u32 i=0; i<fast_path_data.faces.size(); i++)
		clMsg("face #%4d: %4d %4d %4d",i,int(fast_path_data.faces[i].v[0]),int(fast_path_data.faces[i].v[1]),int(fast_path_data.faces[i].v[2]));
}
