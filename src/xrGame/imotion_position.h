#pragma once

#include "interactive_motion.h"
#include "../Include/xrRender/Kinematics.h"
#include "../xrPhysics/PhysicsShell.h"

class imotion_position;

class imotion_position:
	public interactive_motion
{
private:
struct tracks_update: public IUpdateTracksCallback
	{
		tracks_update( ): motion( 0 ), update( false ) {}
		virtual bool	operator () ( float dt, IKinematicsAnimated& k ) override;
		imotion_position *motion;
		bool update;
	} update_callback;
	float					time_to_end;
	UpdateCallback			saved_visual_callback;
	CBlend					*blend;
	bool					shell_motion_has_history;
	xr_optional<Fvector> ReleaseVelocity;
public:
	imotion_position();
	void SetReleaseVelocity(const Fvector& Velocity) { ReleaseVelocity = Velocity; }
private:
	typedef			interactive_motion inherited;
virtual void	move_update	(  ) override;
			float	motion_collide		( float dt, IKinematicsAnimated& k );
			void	collide_not_move	( IKinematicsAnimated& KA );
			void	force_calculate_bones( IKinematicsAnimated& KA );
			float	advance_animation	( float dt, IKinematicsAnimated& k );
			float	collide_animation	( float dt, IKinematicsAnimated& k );
			float	move				( float dt, IKinematicsAnimated& k );
			void	disable_update		(bool v);
virtual void	collide		(  ) override {};
virtual void	state_end	(  ) override;
virtual void	state_start (  ) override;

static	void	_BCL	rootbone_callback	( CBoneInstance *BI );

		void	init_bones			();
		void	deinit_bones		();
		void	set_root_callback	();
		void	remove_root_callback();

			void	interactive_motion_diagnostic( const char* message );
};