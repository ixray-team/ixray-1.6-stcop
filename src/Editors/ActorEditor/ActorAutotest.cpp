#include "stdafx.h"
#include "../xrECore/Editor/EditorAutotest.h"

namespace EditorAutotest
{
	static bool LoadModel()
	{
		string_path Path;
		FS.update_path(Path, _objects_, "corps\\corp_dog.object");
		if (!FS.exist(Path) || !ExecCommand(COMMAND_LOAD, xr_string(Path)))
		{
			Msg("Cannot load %s", Path);
			return false;
		}

		auto* Model = ATools->CurrentObject();
		return Model && Model->MeshCount() > 0 && Model->GetVertexCount() > 0 && Model->GetFaceCount() > 0;
	}

	static bool ReloadModel()
	{
		auto* Model = ATools->CurrentObject();
		const int Vertices = Model->GetVertexCount();
		const int Faces = Model->GetFaceCount();
		if (!ExecCommand(COMMAND_CLEAR) || ATools->CurrentObject() || !LoadModel())
		{
			return false;
		}

		Model = ATools->CurrentObject();
		return Model->GetVertexCount() == Vertices && Model->GetFaceCount() == Faces;
	}

	bool Run(Mode Tests)
	{
		return Check("Actor.Load", LoadModel) && (Tests == Mode::Smoke || Check("Actor.ClearAndReload", ReloadModel));
	}
}
