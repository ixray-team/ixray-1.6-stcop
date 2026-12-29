#pragma once

class CEditableObject;

namespace XRay::Editor::HeightmapUtils
{
	struct SHeightMapChunk
	{
		struct Face
		{
			u32 Index;
			u32 Color;
		};

		xr_vector<Face> Faces;
		Fbox BBox;
	};

	struct SHeightMapRenderData
	{
		static constexpr u32 ChunkSize = 32;
		xr_vector<SHeightMapChunk> Chunks;
	};

	struct SHeightMap
	{
		u32 Width;
		u32 Height;			// Размеры карты (в точках)
		float* Data;        // Массив высот [width * height]
		float MinH, MaxH;   // Минимальная и максимальная высота

		SHeightMapRenderData RenderData;

		SHeightMap() : Width(0), Height(0), Data(nullptr), MinH(0), MaxH(0) {}
		~SHeightMap() { if (Data) xr_free(Data); }

		IC float GetHeight(u32 x, u32 z) const
		{
			if (!Data || x >= Width || z >= Height) return 0.f;
			return Data[z * Width + x];
		}

		bool LoadRAW(const char* filename);
		bool SaveSteam(IWriter* Writer);
		bool LoadSteam(IReader* Reader);
		void PrecacheRenderData(CEditableObject& Object);
		void Draw(CEditableObject& Object, const Fmatrix& Transform) const;
	};
}
