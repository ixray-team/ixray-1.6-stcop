#include "StdAfx.h"

#include	"ik_anim_state.h"

//#include	"../Include/xrRender/KinematicsAnimated.h"
#include	"../Include/xrRender/KinematicsAnimated.h"
#include	"../xrEngine/motion.h"

IC bool is_in( const motion_marks::interval &i, float v )
{
	if( i.first < i.second )
		return i.first < v && i.second > v;
	else
		return i.first < v || i.second > v;
}

bool blend_in( const CBlend &b, const motion_marks& marks )
{
	return nullptr!=marks.pick_mark( b.GetPlaybackTime() );
}

IC bool b_is_blending( const CBlend* current_blend, const CBlend* b )
{
	
	return	current_blend								&&
			current_blend->blend_state() != CBlend::eFREE_SLOT	&&
			current_blend != b							&&
			b->blendAmount <  b->blendPower - EPS_L;

}

void	ik_anim_state::update		( IKinematicsAnimated *K, const	CBlend *b, u16 i )
{
 //Andy	is_step = m && b && blend_in( *b, m->get_interval( i ) );
	VERIFY( K );
	is_step		= false;
	is_idle		= false;
	do_glue		= false;
	is_blending	= false;
	if( !b )
	{
		current_blend = 0;
		return;
	}
	CMotionDef	&m_def_new = *K->LL_GetMotionDef( b->motionID );
	
	if( m_def_new.marks.size() <= i )
		return;

	if( b_is_blending ( current_blend, b ) )
	{
		is_blending	= true;
		CMotionDef	&m_def_cur = *K->LL_GetMotionDef( current_blend->motionID );
		bool is_cur_step = ( m_def_cur.marks.size() > i ) && blend_in( *current_blend, m_def_cur.marks[i] );
		is_idle = !!( m_def_new.flags & esmIdle ) && !!( m_def_cur.flags & esmIdle );
		bool any_idle = ( m_def_cur.flags & esmIdle ) || 
						( m_def_new.flags & esmIdle ) ;
		bool is_new_step = blend_in( *b, m_def_new.marks[i] );
		bool any_step = is_cur_step || is_new_step;
		bool step_all = is_cur_step && is_new_step;

		//is_step = step_all || any_idle && is_cur_step || is_new_step;

		do_glue =	step_all || any_idle &&  is_new_step ;
		is_step =	(!any_idle && any_step) || any_idle && do_glue ;
		//do_glue =true;
	}
	else
	{
		is_step =  blend_in( *b, m_def_new.marks[i] );
		current_blend = b;
		is_idle = !!( m_def_new.flags & esmIdle );
		do_glue = true;
	}

}

bool ik_anim_state::time_step_begin(IKinematicsAnimated* K, const CBlend& B, u16 limb_id, float& time)
{
	time = 0.f;
	const float End = B.GetEndTime();
	if (!B.playing || End <= 0.f || B.speed <= EPS_S)
	{
		return false;
	}

	const CMotionDef& Motion = *K->LL_GetMotionDef(B.motionID);
	if (Motion.marks.size() <= limb_id || (Motion.flags & esmIdle))
	{
		return false;
	}

	const motion_marks& Marks = Motion.marks[limb_id];
	if (Marks.is_empty())
	{
		return false;
	}

	const float Current = B.GetPlaybackTime();
	const float Remaining = End - Current;
	float Delta = Marks.time_to_next_mark(Current);
	if (Delta > Remaining)
	{
		if (B.stop_at_end)
		{
			return false;
		}

		// A contact split across the loop boundary continues through time zero.
		const bool StartsAtZero = Marks.pick_mark(0.f) && !Marks.pick_mark(End);
		const float Next = StartsAtZero ? 0.f : Marks.time_to_next_mark(0.f);
		if (Next > End)
		{
			return false;
		}
		Delta = Remaining + Next;
	}

	// The pose predictor advances blends by real time and applies speed itself.
	time = Delta / B.speed;
	return true;
}
