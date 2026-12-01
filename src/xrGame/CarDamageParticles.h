#pragma once
class CCar;
using BIDS = xr_vector<u16>;
using BIDS_I = BIDS::iterator;
struct CCarDamageParticles
{
	BIDS bones1;
	BIDS bones2;
	BIDS bones3;
	shared_str							m_wheels_damage_particles1;
	shared_str							m_wheels_damage_particles2;
	shared_str							m_car_damage_particles1;
	shared_str							m_car_damage_particles2;
	shared_str							m_car_damage_particles3;
	bool								m_playing1 = false;
	bool								m_playing2 = false;
	bool								m_playing3 = false;

public:

void			Init			(CCar* car);
void			Clear			();
void			Play1			(CCar* car);
void			Play2			(CCar* car);
void			Play3			(CCar* car);
void			Stop1			(CCar* car);
void			Stop2			(CCar* car);
void			Stop3			(CCar* car);
void			PlayWheel1		(CCar*car,u16 bone_id,const Fvector& dir);
void			PlayWheel2		(CCar*car,u16 bone_id,const Fvector& dir);
void			StopWheel1		(CCar*car,u16 bone_id);
void			StopWheel2		(CCar*car,u16 bone_id);
bool			IsPlaying1		() const { return m_playing1; }
bool			IsPlaying2		() const { return m_playing2; }
bool			IsPlaying3		() const { return m_playing3; }
};
