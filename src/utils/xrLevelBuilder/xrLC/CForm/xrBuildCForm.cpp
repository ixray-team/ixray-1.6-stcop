#include "StdAfx.h"
#include "../Build/Build.h"
#include "../MUModels/xrMU_Model.h"
#include "../MUModels/xrMU_Model_Reference.h"

#include "../Build/xrLC_GlobalData.h"
#include "../Mesh/xrFace.h"
#include "../Mesh/face_smoth_flags.h"

#include "../../../../xrCore/Collision/xrCDB.h"
#include "../../../../xrCore/FormatParsers/LevelCForm/CFormIO.h"
#include "../Light/Embree/EmbreeGeometryBuilder.h"

int GetVertexIndex(Vertex* Vert)
{
	vecVertexIt it = std::lower_bound(lc_global_data()->g_vertices().begin(), lc_global_data()->g_vertices().end(), Vert);
	R_ASSERT(it != lc_global_data()->g_vertices().end());
	return int(it - lc_global_data()->g_vertices().begin());
}

int getCFormVID(vecVertex& V, Vertex* Vertx)
{
	vecVertexIt it = std::lower_bound(V.begin(), V.end(), Vertx);
	return int(it - V.begin());
}
namespace
{
	// Only ignore an exported reverse side if its matching front still exists.
	// Legacy projects without edge flags use the all-ones sentinel.
	bool IsGeneratedBack(Face* Triangle)
	{
		if (Triangle->sm_group == u32(-1) || !is_backface(Triangle->sm_group))
		{
			return false;
		}
		for (Face* Other : Triangle->v[0]->m_adjacents)
		{
			if (Other->v[0] == Triangle->v[2] && Other->v[1] == Triangle->v[1] && Other->v[2] == Triangle->v[0] &&
				!is_backface(Other->sm_group) && Other->Shader().flags.bCollision)
			{
				return true;
			}
		}
		return false;
	}

	bool IsMultipleEdge(Vertex* A, Vertex* B, Face* Owner)
	{
		u32 Count = 1;
		for (Face* Other : A->m_adjacents)
		{
			if (Other == Owner || !Other->VContains(B) || !Other->Shader().flags.bCollision || IsGeneratedBack(Other))
			{
				continue;
			}
			// Report each undirected edge only from its first collision face.
			if (std::less<Face*>{}(Other, Owner))
			{
				return false;
			}
			++Count;
		}
		return Count > 2;
	}
}

extern void SimplifyCFORM		(CDB::CollectorPacked& CL);
void CBuild::BuildCForm	()
{
	// Collecting data
	Status("CFORM: creating...");
	vecFace* cfFaces = new vecFace();
	vecVertex* cfVertices = new vecVertex();
	{
		xr_vector<bool>			cfVertexMarks;
		cfVertexMarks.assign(lc_global_data()->g_vertices().size(), false);

		Status("Sorting...");
		std::sort(lc_global_data()->g_vertices().begin(), lc_global_data()->g_vertices().end());

		Status("Collecting faces...");
		cfFaces->reserve(lc_global_data()->g_faces().size());
		for (vecFaceIt I = lc_global_data()->g_faces().begin(); I != lc_global_data()->g_faces().end(); ++I)
		{
			Face* F = *I;
			if (F->Shader().flags.bCollision)
			{
				cfFaces->push_back(F);
				int index = GetVertexIndex(F->v[0]);
				cfVertexMarks[index] = true;

				index = GetVertexIndex(F->v[1]);
				cfVertexMarks[index] = true;

				index = GetVertexIndex(F->v[2]);
				cfVertexMarks[index] = true;
			}
		}

		Status("Collecting vertices...");
		cfVertices->reserve(lc_global_data()->g_vertices().size());
		std::sort(cfFaces->begin(), cfFaces->end());

		for (u32 V = 0; V < lc_global_data()->g_vertices().size(); V++)
			if (cfVertexMarks[V])
				cfVertices->push_back(lc_global_data()->g_vertices()[V]);
	}

	float	p_total = 0;
	float	p_cost = 1.f / (cfVertices->size());

	Fbox BB; BB.invalidate();
	for (vecVertexIt it = cfVertices->begin(); it != cfVertices->end(); it++)
		BB.modify((*it)->P);

	// CForm
	Status("Items to process: %d", cfFaces->size());

	p_total = 0;
	p_cost = 1.f / (cfFaces->size());

	u32 MultipleEdges = 0;
	// Collect faces
	CDB::CollectorPacked CL(BB, (int)cfVertices->size(), (int)cfFaces->size());
	for (vecFaceIt F = cfFaces->begin(); F != cfFaces->end(); F++)
	{
		Face* T = *F;

		if (!IsGeneratedBack(T))
		{
			for (u32 Edge = 0; Edge < 3; ++Edge)
			{
				Vertex* A = T->v[Edge];
				Vertex* B = T->v[(Edge + 1) % 3];
				if (IsMultipleEdge(A, B, T))
				{
					++MultipleEdges;
					err_multiedge().w_fvector3(A->P);
					err_multiedge().w_fvector3(B->P);
				}
			}
		}

		CL.add_face(
			T->v[0]->P, T->v[1]->P, T->v[2]->P,
			T->dwMaterialGame, 
			materials()[T->dwMaterial].sector,
			T->sm_group
		);
		Progress(p_total += p_cost);		// progress
	}

	if (MultipleEdges)
	{
		err_save();
		clMsg("MultipleEdges: %u collision edges", MultipleEdges);
	}
	xr_delete(cfFaces);
	xr_delete(cfVertices);

	// Models
	Status("Models...");
	for (u32 ref = 0; ref < mu_refs().size(); ref++)
	{
		Progress(float(ref) / float(mu_refs().size()));
		mu_refs()[ref]->export_cform_game(CL);
	}

	// Simplification
	if (g_params().m_quality != ebqDraft)
		SimplifyCFORM(CL);

	// Packing also welds transformed MU vertices. Filter the final index stream
	// after the last use of the collector's parallel smoothing flags.
	auto Triangles = CL.getTSpan();
	const auto End = std::remove_if(Triangles.begin(), Triangles.end(), [](const CDB::TRI& Triangle)
	{
		const auto& V = Triangle.verts;
		return V[0] == V[1] || V[1] == V[2] || V[2] == V[0];
	});
	if (End != Triangles.end())
	{
		clMsg("CFORM: skipped %u triangles collapsed during packing", u32(Triangles.end() - End));
		Triangles = Triangles.first(size_t(End - Triangles.begin()));
	}

	// bb?
	BB.invalidate();
	for (size_t it = 0; it < CL.getVS(); it++)
		BB.modify(CL.getV()[it]);

	// Saving
	Status("Saving...");

	xr_unique_ptr<XRay::CForm::IFormat> FormatPtr = nullptr;

	switch (gCompilerMode.LC_CformType)
	{
	case CFormVersions::Vanilla:
		{
			FormatPtr.reset(new XRay::CForm::CFormatVanilla());
			break;
		}
	case CFormVersions::VanillaChunked:
		{
			size_t mem_bytes = Triangles.size_bytes() + CL.getVS()*sizeof(*CL.getV());
			u32 Number = (mem_bytes / (1024ull*1024ull)) / gCompilerMode.LC_CFormChunkSize;
			if (!Number)
			{
				FormatPtr.reset(new XRay::CForm::CFormatVanilla());
			} else
			{
				FormatPtr.reset(new XRay::CForm::CFormatVanillaChunked(Number+1));
			}
			break;
		}
	default:
		{
			FATAL("Invalid CForm type!");
		}
	}

	IVERIFY(FormatPtr.get());
	FormatPtr->AddStaticGeom(CL.getVSpan(), Triangles);
	xr_stack_string_path level_path = pBuild->path;
	level_path.append("level");
	XRay::CForm::Write(level_path.c_str(), *FormatPtr);
	
	/*
	string_path		fn;
	IWriter* MFS = FS.w_open(xr_strconcat(fn, pBuild->path, "level.cform"));

	// Header
	hdrCFORM hdr;
	hdr.version = CFORM_CURRENT_VERSION;
	hdr.vertcount = (u32)CL.getVS();
	hdr.facecount = (u32)CL.getTS();
	hdr.aabb = BB;
	MFS->w(&hdr, sizeof(hdr));
 	// Data
	MFS->w(CL.getV(), (u32)CL.getVS() * sizeof(Fvector));
 	MFS->w(CL.getT(), (u32)CL.getTS() * sizeof(CDB::TRI));
	*/
 
	// Clear pDeflector (it is stored in the same memory space with dwMaterialGame)
	for (vecFaceIt I = lc_global_data()->g_faces().begin(); I != lc_global_data()->g_faces().end(); I++)
	{
		Face* F = *I;
		F->pDeflector = NULL;
	}
	//FS.w_close(MFS);
}

void CBuild::BuildPortals(IWriter& fs)
{
	fs.w_chunk(fsL_PORTALS, &*portals.begin(), (u32)portals.size() * sizeof(b_portal));
}
