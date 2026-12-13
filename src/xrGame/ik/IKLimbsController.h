#pragma once
#include "IKLimb.h"
#include "pose_extrapolation.h"
#include "ik_object_shift.h"

class CGameObject;
class CBlend;

XREFLECT(Component)
class TIKLimbsController
{
private:
	static constexpr u16 max_size = 4;

public:
	void BeginComponent(IComponentOwner* O);
	void EndComponent();

public:
			void	PlayLegs					( CBlend *b );
			void	SetSuspended(bool Suspend);
			void	Update						( );
			float	Shift						( ){ return _object_shift.shift(); }
private:
			void	Calculate					( );
			void	LimbCalculate				(  SCalculateData &cd );
			void	ShiftObject					( const SCalculateData cd[max_size] );
			float	StaticObjectShift			( const SCalculateData cd[max_size] );
			float	LegLengthShiftLimit			( float current_shift, const SCalculateData cd[max_size] );
			bool	PredictObjectShift			( const SCalculateData cd[max_size] );
			void	ObjectShift					( float static_shift, const SCalculateData cd[max_size] );
			void	LimbUpdate					( CIKLimb &L );
			void	LimbSetup					( );
			void	BindCurrentLegs();

private:
	static void IKVisualCallback(IKinematics* K);

private:
	CBlend *m_legs_blend = nullptr;
	bool Suspended = false;
	CGameObject *m_object = nullptr;
	xr_vector<CIKLimb> _bone_chains;
	object_shift _object_shift;
	extrapolation::points _pose_extrapolation;

#ifdef DEBUG
	XPROPERTY(Debug, Name="Anim name")
	const char* anim_name;
	XPROPERTY(Debug, Name="Anim set name")
	const char* anim_set_name;
#endif

private:
	XCOMPONENT_BODY(TIKLimbsController)
};
