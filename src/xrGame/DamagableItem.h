#pragma once

class CDamagableItem
{

protected:
	u16								m_levels_num										;
	float							m_max_health										;
	u16								m_level_applied										;
public:
									CDamagableItem		()									;
	virtual		void				Init				(float max_health,u16 level_num)	;
				void				HitEffect			()									;
				void				RestoreEffect		()									;
	virtual		void				Repair				()									;
				float				DamageLevelToHealth	(u16 dl)							const				;
protected:
				u16 				DamageLevel			()									;
	virtual		float				Health				()									=0;
	virtual		void				ApplyDamage			(u16 level)							;
};

class CDamagableHealthItem : 
	public CDamagableItem
{
	typedef		CDamagableItem		inherited											;
	float							m_health											;
public:
	virtual void					Init			(float max_health,u16 level_num) override;
	virtual void					Repair			() override;
	virtual void					Hit				(float P)							;
			void					SetHealth		(float health)						{m_health=health;}
			// Restores health from a saved state that may have been written
			// with a different maximum health. fromSave selects the migration
			// used when the saved maximum is unknown.
			void					RestoreHealth	(float savedHealth, float savedMaxHealth, bool fromSave);
			float					GetHealth		() const							{return m_health;}
			float					GetMaxHealth	() const							{return m_max_health;}
protected:
	virtual float				Health			() override {return m_health;}

};
