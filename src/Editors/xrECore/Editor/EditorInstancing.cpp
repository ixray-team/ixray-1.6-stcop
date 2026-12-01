#include "stdafx.h"
#include "EditorInstancing.h"

CEditorInstanceBatcher GEditorInstancing;

bool CEditorInstanceBatcher::IsShaderSupported(Shader* S)
{
	if (!S || !S->E[0] || S->E[0]->passes.empty())
	{
		return false;
	}

	// Every element the scene graph picks for a surface: normal HQ / LQ and shadow generation
	for (u32 Element = 0; Element <= ShaderVariant::Shadow; ++Element)
	{
		if (!S->E[Element])
		{
			continue;
		}

		for (ref_pass& Pass : S->E[Element]->passes)
		{
			if (!Pass->vs || Pass->vs->editor_instance_slot == u32(-1))
			{
				return false;
			}
		}
	}

	return true;
}

void CEditorInstanceBatcher::OnDeviceDestroy()
{
	Items.clear();
	Instances.clear();
	Active = false;
}

void CEditorInstanceBatcher::Begin()
{
	Items.clear();
	Instances.clear();
	Active = Enabled;
}

void CEditorInstanceBatcher::End()
{
	if (Active && !Items.empty())
	{
		Flush(RImplementation.Imm());
	}

	Active = false;
	Items.clear();
	Instances.clear();
}

void CEditorInstanceBatcher::Add(ref_shader& S, ref_geom& Geom, u32 VertexBase, u32 VertexCount, const Fmatrix& World)
{
	VERIFY(Active);

	SInstance& Inst = Instances.emplace_back();
	Inst.Rows[0].set(World._11, World._21, World._31, World._41);
	Inst.Rows[1].set(World._12, World._22, World._32, World._42);
	Inst.Rows[2].set(World._13, World._23, World._33, World._43);

	Items.push_back({ &*S, &*Geom, VertexBase, VertexCount, u32(Instances.size() - 1) });
}

void CEditorInstanceBatcher::Flush(GfxCmdList& Cmd)
{
	std::sort(Items.begin(), Items.end(), [](const SItem& A, const SItem& B)
	{
		return std::tie(A.ShaderPtr, A.GeomPtr, A.VertexBase) < std::tie(B.ShaderPtr, B.GeomPtr, B.VertexBase);
	});

	Cmd.Constants.Write<CBEditor>().editor_selection.set(0, 0, 0, 0);

	const u32 ItemCount = (u32)Items.size();
	for (u32 ChunkStart = 0; ChunkStart < ItemCount; ChunkStart += BufferCapacity)
	{
		const u32 ChunkEnd = std::min(ChunkStart + BufferCapacity, ItemCount);

		Sorted.resize(ChunkEnd - ChunkStart);

		for (u32 It = ChunkStart; It < ChunkEnd; ++It)
		{
			Sorted[It - ChunkStart] = Instances[Items[It].InstanceID];
		}

		View = RImplementation.NriPasses.StreamRecords(Sorted.data(), u32(Sorted.size() * sizeof(SInstance)), sizeof(SInstance));
		u32 RunStart = ChunkStart;
		while (RunStart < ChunkEnd)
		{
			const SItem& First = Items[RunStart];

			u32 RunEnd = RunStart + 1;
			while (RunEnd < ChunkEnd
				&& Items[RunEnd].ShaderPtr == First.ShaderPtr
				&& Items[RunEnd].GeomPtr == First.GeomPtr
				&& Items[RunEnd].VertexBase == First.VertexBase)
			{
				++RunEnd;
			}

			DrawRun(Cmd, First, RunStart - ChunkStart, RunEnd - RunStart);
			RunStart = RunEnd;
		}
	}
}

void CEditorInstanceBatcher::DrawRun(GfxCmdList& Cmd, const SItem& First, u32 Offset, u32 Count)
{
	Shader* S = First.ShaderPtr;
	const u32 PassCount = (u32)S->E[0]->passes.size();

	for (u32 PassID = 0; PassID < PassCount; ++PassID)
	{
		Cmd.SetPass(S, PassID);
		Cmd.Constants.Write<CBEditor>().editor_instance_params.set(float(Offset), 0.0f, 0.0f, 0.0f);

		Cmd.SetResource(ERHI_SHADER_TYPE::VS, S->E[0]->passes[PassID]->vs->editor_instance_slot, View);
		EDevice->SetRS(D3DRS_FILLMODE, GEditorDraw.FillMode);

		Cmd.SetGeometry(First.GeomPtr);
		Cmd.DrawInstanced(ERHI_PRIMITIVE_TOPOLOGY::TRIANGLE_LIST, First.VertexCount, Count, First.VertexBase);
	}
}
