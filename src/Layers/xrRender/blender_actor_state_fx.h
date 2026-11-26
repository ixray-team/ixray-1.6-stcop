#pragma once

class CBlender_ActorStateFx : public IBlender
{
public:
	CBlender_ActorStateFx(const char* PixelShaderName, const char* TextureList)
		: PixelShader(PixelShaderName ? PixelShaderName : "")
		, Textures(TextureList ? TextureList : "")
	{
		description.CLS = 0;
	}

	virtual const char* getComment() { return "INTERNAL: actor state fx"; }
	virtual bool canBeDetailed() { return false; }
	virtual bool canBeLMAPped() { return false; }

	virtual void Compile(CBlender_Compile& C);

private:
	template <typename Callback>
	void ForEachTexture(Callback&& Bind) const
	{
		const int TextureCount = _GetItemCount(Textures.c_str());
		for (int TextureIndex = 0; TextureIndex < TextureCount; ++TextureIndex)
		{
			string512 Item;
			_GetItem(Textures.c_str(), TextureIndex, Item);

			char* Separator = strchr(Item, ':');
			if (!Separator)
			{
				Msg("! [ActorStateEffects] Texture entry [%s] of [%s] must be 'name:texture'", Item, PixelShader.c_str());
				continue;
			}

			*Separator = 0;
			const char* TexturePath = Separator + 1;
			if (!Item[0] || !TexturePath[0])
			{
				continue;
			}

			Bind(Item, TexturePath);
		}
	}

	xr_string PixelShader;
	xr_string Textures;
};
