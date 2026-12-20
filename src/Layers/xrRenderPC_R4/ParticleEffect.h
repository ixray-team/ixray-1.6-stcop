//---------------------------------------------------------------------------
#ifndef ParticleEffectH
#define ParticleEffectH
#include "RenderAPI.h"
//---------------------------------------------------------------------------

#include "ParticleEffectDef.h"
#include "particle_core/particle_holder.h"
#include "../../Include/xrRender/ParticleCustom.h"
#include "FBasicVisual.h"

namespace PS
{
	class RENDER_API CParticleEffect final: public dxRender_Visual, public IParticleCustom
	{
		friend class CPEDef;
	public:
		float				m_fElapsedLimit = 0.f;

		s32					m_MemDT = 0;

		Fvector				m_InitialPosition = {0.f, 0.f, 0.f};
		xrCriticalSection	onframe_lock, cache_lock;
		xr_atomic_u32 chache_frame = 0;
		CPEDef*				m_Def = nullptr;
		ref_geom			geom;
        Fmatrix				m_XFORM = Fidentity;
		float				ParentMotionOverride = -1.0f;

		PAPI::ParticleHolder Pholder;

    	DestroyCallback		m_DestroyCallback = nullptr;
        CollisionCallback	m_CollisionCallback = nullptr;
		SParticleLevelContext LevelContext = {};

		enum{
			flRT_Playing		= (1<<0),
			flRT_DefferedStop	= (1<<1),
			flRT_XFORM			= (1<<2),
			flRT_HUDmode		= (1<<3),
			flRT_LiveUpdate		= (1<<4),
			flRT_RelatedChild	= (1<<5),
			flRT_FreeChild		= (1<<6),
		};
		Flags8				m_RT_Flags = {0u};

		virtual ~CParticleEffect	() override;

		virtual void	 			OnFrame				(u32 dt) override;
		virtual void	 	UpdateCache			() override;

		virtual void		Render				(float LOD) override;
		void				RenderEditor		();
		virtual void		Copy				(dxRender_Visual* pFrom) override;

		virtual void 		GeomCreate();
		virtual void 		GeomDestroy();

		virtual void		UpdateParent		(const Fmatrix& m, const Fvector& velocity, bool bXFORM) override;

		void				Compile				(CPEDef* def);

		ICF CPEDef*			GetDefinition		(){return m_Def;}

		virtual void		Play				() override;
		virtual void		Stop				(bool bDefferedStop=true) override;
		virtual bool		IsPlaying			() override {return m_RT_Flags.is(flRT_Playing);}

		virtual void		SetHudMode			(bool b) override {m_RT_Flags.set(flRT_HUDmode,b);}
		virtual bool		GetHudMode			() override {return m_RT_Flags.is(flRT_HUDmode);}

		virtual void		SetLiveUpdate		(bool b) override {m_RT_Flags.set(flRT_LiveUpdate,b);}
		virtual bool		GetLiveUpdate		() override {return m_RT_Flags.is(flRT_LiveUpdate);}

		bool IsFrameStepped() const {return m_RT_Flags.is_any(flRT_LiveUpdate | flRT_HUDmode);}

		virtual float		GetTimeLimit		() override
		{VERIFY(m_Def); return m_Def->m_Flags.is(CPEDef::dfTimeLimit)?m_Def->m_fTimeLimit:-1.f;}

		virtual const shared_str	Name			() override
		{VERIFY(m_Def); return m_Def->m_Name;}

        void				SetDestroyCB		(DestroyCallback 	destroy_cb)		{m_DestroyCallback 	= destroy_cb;}
        void				SetCollisionCB		(CollisionCallback	collision_cb)	{m_CollisionCallback= collision_cb;}
        void				SetBirthDeadCB		(PAPI::OnBirthParticleCB bc, PAPI::OnDeadParticleCB dc, void* owner, u32 p);

		virtual u32			SpriteCount		() override;
		virtual void SetScale(float Scale) override;
		virtual void SetOpacity(float Value) override { Opacity = clampr(Value, 0.0f, 1.0f); }
		virtual void SetParentMotionOverride(float Value) override;
		float Opacity = 1.0f;
		virtual float GetScale() override;
		virtual PAPI::ParticleAction* FindPA(shared_str PEName, PAPI::PActionEnum Action) override;

		void SetLevelContext(const SParticleLevelContext& context) override { LevelContext = context; }
		const SParticleLevelContext* GetLevelContext() const override { return &LevelContext; }

		virtual IParticleCustom* dcast_ParticleCustom() override { return this; }
	};
    void OnEffectParticleBirth	(void* owner, u32 param, PAPI::Particles& P, size_t pID, u32 idx);
    void OnEffectParticleDead	(void* owner, u32 param, PAPI::Particles& P, size_t pID, u32 idx);

    extern const u32		uDT_STEP;
	extern const float		fDT_STEP;
}
//---------------------------------------------------------------------------
#endif
