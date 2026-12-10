#pragma once

#include "RagdollImpact.h"

class IDamageSource
{
public:
	virtual SRagdollImpact CaptureRagdollImpact() const { return {}; }
	virtual							~IDamageSource			()												{}				;
	virtual			void			SetInitiator			(ALife::_OBJECT_ID id)										=0				;
	virtual			ALife::_OBJECT_ID				Initiator				()												=0				;
	virtual			IDamageSource	*cast_IDamageSource		()												=0				;//{return this	;}
};