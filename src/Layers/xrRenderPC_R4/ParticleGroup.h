//---------------------------------------------------------------------------
#ifndef ParticleGroupH
#define ParticleGroupH
#include "RenderAPI.h"
#include "../../Include/xrRender/ParticleCustom.h"
#include "FBasicVisual.h"

class ButtonValue;

namespace PS
{
	class CParticleEffect;

	// Exported per member: the Particle Editor defines the editor-only members (declared under _EDITOR) in its own module.
	class CPGDef final
	{
	public:
		shared_str			m_Name;
		Flags32				m_Flags;
		float				m_fTimeLimit;
		struct SEffect{
			enum{
				flDefferedStop		= (1<<0),
				flOnPlayChild		= (1<<1),
				flEnabled			= (1<<2),
                flOnPlayChildRewind	= (1<<4),
                flOnBirthChild		= (1<<5),
				flOnDeadChild		= (1<<6),
			};
			Flags32			m_Flags;
			shared_str		m_EffectName;  
			shared_str		m_OnPlayChildName;
			shared_str		m_OnBirthChildName;
			shared_str		m_OnDeadChildName;
			float			m_Time0;
			float			m_Time1;
							SEffect				(){m_Flags.zero();/*set(flEnabled)*/m_Time0=0;m_Time1=0;}
			CPGDef* parent = nullptr;
#ifdef _EDITOR
            bool			Equal				(const SEffect&);
			void FillProp(const char* pref, PropItemVec& items, u32 clr);
			void FillPropInit(PropItemVec& items, const char* pref);
#endif
		};

		using EffectVec = xr_vector<SEffect*>;
		using EffectIt = EffectVec::iterator;

		EffectVec			m_Effects;
#ifdef _EDITOR
// change Equal if variables changed 
		void   	OnEffectsEditClick	(ButtonValue* sender, bool& bDataModified, bool& bSafe);
		void   	OnEffectTypeChange	(PropValue* sender);
		void   	OnEffectEditClick	(ButtonValue* sender, bool& bDataModified, bool& bSafe);
		bool RemoveEffect(int idx, bool& safe);
		bool RemoveEffect(SEffect* effect);
		void   	OnControlClick	(ButtonValue* sender, bool& bDataModified, bool& bSafe);
		void   	OnParamsChange	(PropValue* sender);
		void	OnParamsChangeInternal();
		void				FillProp	   	(const char* pref, PropItemVec& items, void* owner);
		bool				Equal			(const CPGDef* pe);
		bool				Validate 			(bool bMsg);
		int FindEffect(SEffect* effect);
		// Reloads the group in place from a Save stream (undo)
		bool				Restore			(IReader& F);
#endif
	public:
		RENDER_API			CPGDef		  	();
		RENDER_API			~CPGDef		  	();
		RENDER_API void		SetName		  	(const char* name);

		RENDER_API void 	Save		  	(IWriter& F);
		RENDER_API bool 	LoadOriginal	(IReader& F);

		RENDER_API void 	Save2		  	(CInifile& ini);
		RENDER_API bool 	Load2		 	(CInifile& ini);
		RENDER_API bool		Load2Original	(CInifile& ini);
		RENDER_API bool 	Load2Extended	(CInifile& ini);

        RENDER_API void		Clone			(CPGDef* source);
	};

	class RENDER_API CParticleGroup final : public dxRender_Visual, public IParticleCustom
	{
	public:
		const CPGDef* m_Def = nullptr;
		float m_CurrentTime;
		float Scale = 1.0f;
		float Opacity = 1.0f;
		float ParentMotionOverride = -1.0f;
		Fvector m_InitialPosition;
		xrCriticalSection onframe_lock;

		struct SItem final
		{
			xrCriticalSection childs_cs;
			xr_vector<CParticleEffect*> children_related;
			xr_vector<CParticleEffect*> children_free;
			CParticleEffect* root_effect = nullptr;
			SParticleLevelContext LevelContext = {};
			void SetLevelContext(const SParticleLevelContext& context);

			//�������� ��� CS
			SItem(){};
			SItem(SItem&& other){}
			SItem(const SItem& item){};
			SItem& operator=(const SItem&) {return *this;};

			void Clear();

			void StartRelatedChild(CParticleEffect* emitter, const char* eff_name, PAPI::Particles& P, size_t pID);
			void StopRelatedChild(u32 idx);
			void StartFreeChild(CParticleEffect* emitter, const char* eff_name, PAPI::Particles& P, size_t pID);

			void UpdateParent(const Fmatrix& m, const Fvector& velocity, bool bXFORM);
			void OnFrame(u32 u_dt, const CPGDef::SEffect& def, Fbox& box, bool& bPlaying);

			u32 SpriteCount();
			bool IsPlaying() const;
			void Play();
			void Stop(bool def_stop);
		};
		xr_vector<SItem> items;

		enum{
			flRT_Playing		= (1<<0),
			flRT_DefferedStop	= (1<<1),
		};
		Flags8				m_RT_Flags;

		SParticleLevelContext LevelContext = {};
		void SetLevelContext(const SParticleLevelContext& context) override;
		const SParticleLevelContext* GetLevelContext() const override { return &LevelContext; }

		CParticleGroup();
		virtual ~CParticleGroup() override;
		virtual void OnFrame(u32 dt) override;

		virtual void UpdateCache() override;

		virtual void Copy(dxRender_Visual* pFrom) override {FATAL("Can't duplicate particle system - NOT IMPLEMENTED");}

		virtual void UpdateParent(const Fmatrix& m, const Fvector& velocity, bool bXFORM) override;

		void Compile(CPGDef* def);

		const CPGDef* GetDefinition(){return m_Def;}

		virtual void Play() override;
		virtual void Stop(bool bDefferedStop=true) override;
		virtual bool IsPlaying() override {return m_RT_Flags.is(flRT_Playing);}

		virtual void SetHudMode(bool b) override;
		virtual bool GetHudMode() override;

		virtual void SetLiveUpdate(bool b) override;
		virtual bool GetLiveUpdate() override;

		virtual float GetTimeLimit() override
		{VERIFY(m_Def); return m_Def->m_fTimeLimit;}

		virtual const shared_str Name() override
		{VERIFY(m_Def); return m_Def->m_Name;}

		virtual u32 SpriteCount() override;
		virtual void SetScale(float Scale) override;
		virtual void SetOpacity(float Value) override;
		virtual void SetParentMotionOverride(float Value) override;
		virtual float GetScale() override;
		virtual PAPI::ParticleAction* FindPA(shared_str PEName, PAPI::PActionEnum Action) override;

		virtual IParticleCustom* dcast_ParticleCustom() override { return this; }
	};

	namespace PG
	{
		enum class Version: u16
		{
			Original = 0x0003,
			Extended,
			MAX,
			Latest = MAX - 1,
		};

		enum class Chunks: u32
		{
			VERSION = 0x0001,
			NAME = 0x0002,
			FLAGS = 0x0003,
			EFFECTS = 0x0004, // obsolete
			TIME_LIMIT = 0x0005,
			EFFECTS2 = 0x0007,
		};
		
	}

}
//----------------------------------------------------

//---------------------------------------------------------------------------
#endif
