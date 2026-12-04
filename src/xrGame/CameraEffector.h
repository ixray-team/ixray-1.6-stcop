#pragma once

#include "../xrEngine/CameraManager.h"
#include "../xrEngine/Effector.h"
#include "../xrEngine/EffectorPP.h"

#define eStartEffectorID		50

#define effHit					(eStartEffectorID+1)
#define effAlcohol				(eStartEffectorID+2)
#define effFireHit				(eStartEffectorID+3)
#define effExplodeHit			(eStartEffectorID+4)
#define effNightvision			(eStartEffectorID+5)
#define effPsyHealth			(eStartEffectorID+6)
#define effControllerAura		(eStartEffectorID+7)
#define effControllerAura2		(eStartEffectorID+8)
#define effBigMonsterHit		(eStartEffectorID+9)
#define effActorDeath			(eStartEffectorID+10)
#define effWeaponNightVision	(eStartEffectorID+11)
#define effIntoxication			(eStartEffectorID+12)
#define effIntoxicationPP		(eStartEffectorID+13)

#define effPoltergeistTeleDetectStartEffect 2048
// warning: ~50 constants after effPoltergeistTeleDetectStartEffect are reserved for poltergeists

#define effCustomEffectorStartID	10000
// warning: constants after effCustomEffectorStartID are reserved

#define	eCEFall					((ECamEffectorType)(cefNext+1))
#define	eCENoise				((ECamEffectorType)(cefNext+2))
#define	eCEShot					((ECamEffectorType)(cefNext+3))
#define	eCEZoom					((ECamEffectorType)(cefNext+4))
#define	eCERecoil				((ECamEffectorType)(cefNext+5))
#define	eCEBobbing				((ECamEffectorType)(cefNext+6))
#define	eCEHit					((ECamEffectorType)(cefNext+7))
#define	eCEUser					((ECamEffectorType)(cefNext+11))
#define	eCEControllerPsyHit		((ECamEffectorType)(cefNext+12))
#define	eCEVampire				((ECamEffectorType)(cefNext+13))
#define	eCEPseudoGigantStep		((ECamEffectorType)(cefNext+14))
#define	eCEMonsterHit			((ECamEffectorType)(cefNext+15))
#define	eCEDOF					((ECamEffectorType)(cefNext+16))
#define	eCEWeaponAction			((ECamEffectorType)(cefNext+17))
#define	eCEActorMoving			((ECamEffectorType)(cefNext+18))
#define	eCEActorMovingFwd		((ECamEffectorType)(cefNext+19))
#define	eCEActorMovingBack		((ECamEffectorType)(cefNext+20))
#define	eCEActorMovingLeft		((ECamEffectorType)(cefNext+21))
#define	eCEActorMovingRight		((ECamEffectorType)(cefNext+22))
#define	eCEActorMovingSprint	((ECamEffectorType)(cefNext+23))
#define	eCEActorMovingCrouchDown ((ECamEffectorType)(cefNext+24))
#define	eCEActorMovingCrouchUp	((ECamEffectorType)(cefNext+25))
#define	eCEActorMovingJump		((ECamEffectorType)(cefNext+26))
#define	eCEActorMovingFall		((ECamEffectorType)(cefNext+27))
#define	eCEActorMovingLanding	((ECamEffectorType)(cefNext+28))
#define	eCEActorRLookoutStart	((ECamEffectorType)(cefNext+29))
#define	eCEActorLLookoutStart	((ECamEffectorType)(cefNext+30))
#define	eCEActorRLookoutEnd		((ECamEffectorType)(cefNext+31))
#define	eCEActorLLookoutEnd		((ECamEffectorType)(cefNext+32))
#define	eCEActorWound			((ECamEffectorType)(cefNext+33))