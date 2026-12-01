#pragma once


#	include "ResourceManager.h"
#include "ShaderSources.h"

	template<typename T>
	struct ShaderTypeTraits;

	template<>
	struct ShaderTypeTraits<SHS>
	{
		typedef CResourceManager::map_HS	MapType;

		static inline const char* GetShaderExt() {return ".hs.hlsl";}
	};

	template<>
	struct ShaderTypeTraits<SDS>
	{
		typedef CResourceManager::map_DS	MapType;

		static inline const char* GetShaderExt() {return ".ds.hlsl";}
	};

	template<>
	struct ShaderTypeTraits<SCS>
	{
		typedef CResourceManager::map_CS	MapType;

		static inline const char* GetShaderExt() {return ".cs.hlsl";}
	};

	template<>
	inline CResourceManager::map_DS& CResourceManager::GetShaderMap(){return m_ds;}

	template<>
	inline CResourceManager::map_HS& CResourceManager::GetShaderMap(){return m_hs;}

	template<>
	inline CResourceManager::map_CS& CResourceManager::GetShaderMap(){return m_cs;}

	template<typename T>
	inline resptr_core<T, resptr_base<T>> CResourceManager::CreateShader(const char* _name, const ShaderExternalMap& Defines)
	{
		xr_string res_name = RImplementation.GetShaderLabel(_name, ShaderTypeTraits<T>::GetShaderExt(), Defines);
		const char* name = res_name.c_str();

		using RefType = resptr_core<T, resptr_base<T>>;
		T* sh = nullptr;
		RefType Result;
		bool IsNew = false;
		{
			xrCriticalSectionGuard guard(creationGuard);
			typename ShaderTypeTraits<T>::MapType& sh_map = GetShaderMap<typename ShaderTypeTraits<T>::MapType>();
			typename ShaderTypeTraits<T>::MapType::iterator I = sh_map.find((char*)(name));
			if (I != sh_map.end())
			{
				if (ResourceLifetime::TryAcquire(I->second, Result))
				{
					sh = I->second;
				}
				else
				{
					sh_map.erase(I);
				}
			}
			if (!sh)
			{
				sh = new T();
				sh->dwFlags |= xr_resource_flagged::RF_REGISTERED;
				sh_map.insert(std::make_pair(sh->set_name(name), sh));
				RememberStage(sh, _name, ShaderTypeTraits<T>::GetShaderExt(), Defines);
				Manifest.Remember(ShaderTypeTraits<T>::GetShaderExt()[1], _name, ShaderSources::Relevant(_name, ShaderTypeTraits<T>::GetShaderExt(), Defines));
				RefType(sh).swap(Result);
				IsNew = true;
			}
		}

		if (!IsNew)
		{
			sh->CompileState.WaitCompiled();
			return Result;
		}

		{
			if (0==_stricmp(_name,"null"))
			{
				sh->sh = nullptr;
				sh->CompileState.MarkCompiled();
				return Result;
			}

			const bool IsMade = RImplementation.MakeStage(*sh, _name, ShaderTypeTraits<T>::GetShaderExt(), Defines);
			R_ASSERT3(IsMade, "Can't compile shader", name);
			sh->CompileState.MarkCompiled();
			return			Result;
		}
	}

	template<typename T>
	inline void CResourceManager::DestroyShader(const T* sh)
	{
		xrCriticalSectionGuard guard(creationGuard);
		typename ShaderTypeTraits<T>::MapType& sh_map = GetShaderMap<typename ShaderTypeTraits<T>::MapType>();

		if (0==(sh->dwFlags&xr_resource_flagged::RF_REGISTERED))
			return;

		ForgetStage(sh);
		char* N = (char*)(*sh->cName);
		typename ShaderTypeTraits<T>::MapType::iterator I = sh_map.find(N);
		
		if (I!=sh_map.end())
		{
			if (I->second == sh)
			{
				sh_map.erase(I);
			}
			return;
		}
		Msg	("! ERROR: Failed to find compiled geometry shader '%s'", *sh->cName);
	}
