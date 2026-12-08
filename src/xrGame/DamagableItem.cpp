#include "StdAfx.h"
#include "DamagableItem.h"

CDamagableItem::CDamagableItem()
{
	m_max_health = 0.0f;
	m_levels_num = u16(-1);
	m_level_applied = u16(-1);
}

u16 CDamagableItem::DamageLevel()
{
	// A zero max health means the part is configured as indestructible.
	// Without this guard Health() / m_max_health is 0/0 and the resulting
	// damage level is undefined (it differed between Debug and the user's
	// build and could break a door on the first hit).
	if (m_max_health <= 0.f)
	{
		return 0;
	}

	float health = Health();
	if (health < 0.f)
	{
		health = 0.f;
	}
	// Truncation keeps a damage level active until its threshold is crossed.
	// Health exactly at a threshold can still evaluate to 1.9999999 in float,
	// which would fall back one level. The car explosion fuse sets health
	// exactly to DamageLevelToHealth(2), so nudge the level past that boundary.
	const float Level = (1.f - health / m_max_health) * m_levels_num;
	u16 dl = u16(Level + 1e-4f);

	if (dl < m_levels_num)
	{
		return dl;
	}
	else
	{
		return m_levels_num;
	}
}

float CDamagableItem::DamageLevelToHealth(u16 dl) const
{
	return m_max_health * (float(m_levels_num - dl) / m_levels_num);
}
void CDamagableItem::Init(float max_health, u16 level_num)
{
	m_max_health = max_health;
	m_level_applied = 0;
	m_levels_num = level_num;
}

void CDamagableItem::HitEffect()
{
	u16 new_lewel = DamageLevel();
	for (u16 i = m_level_applied + 1; i <= new_lewel; i++)
	{
		ApplyDamage(i);
	}
}
void CDamagableItem::ApplyDamage(u16 level)
{
	m_level_applied = level;
}

void CDamagableItem::Repair()
{
	m_level_applied = 0;
}

void CDamagableHealthItem::Init(float max_health, u16 level_num)
{
	inherited::Init(max_health, level_num);
	m_health = max_health;
}

void CDamagableHealthItem::Repair()
{
	m_health = m_max_health;
	inherited::Repair();
}

void CDamagableHealthItem::RestoreHealth(float savedHealth, float savedMaxHealth, bool fromSave)
{
	// A save may have been written with a different max health. Recompute the
	// current health from the saved fraction so a config change cannot make the
	// part immortal (health above the new maximum) or broken (an indestructible
	// part was saved with zero health).
	if (savedMaxHealth > 0.f)
	{
		const float Fraction = clampr(savedHealth / savedMaxHealth, 0.f, 1.f);
		m_health = (m_max_health > 0.f) ? Fraction * m_max_health : 0.f;
		return;
	}

	if (savedMaxHealth == 0.f)
	{
		// The part was indestructible at save time and its health was unused.
		// If it is damageable now, start at full health instead of zero.
		m_health = (m_max_health > 0.f) ? m_max_health : 0.f;
		return;
	}

	// No saved maximum: an old save or a network state. A save written before
	// the maximum was stored cannot describe the damage fraction, so restore
	// such a part fully instead of keeping an old absolute value. This also
	// fixes an old indestructible part (saved with health 0) that became
	// damageable after a config change. A network state carries no maximum by
	// design and must keep its absolute health.
	if (fromSave)
	{
		m_health = (m_max_health > 0.f) ? m_max_health : 0.f;
		return;
	}

	m_health = (m_max_health > 0.f) ? clampr(savedHealth, 0.f, m_max_health) : 0.f;
}

void CDamagableHealthItem::Hit(float P)
{
	// Zero max health is the config convention for an indestructible part
	// (used for most car doors and wheels in the addon).
	if (m_max_health <= 0.f)
	{
		return;
	}

	if (m_level_applied == m_levels_num)
	{
		return;
	}

	m_health -= P;

	if (m_health < 0.f)
	{
		m_health = 0.f;
	}

	HitEffect();
}

void CDamagableItem::RestoreEffect()
{
	const u16 dl = DamageLevel();
	if (m_level_applied == u16(-1))
		m_level_applied = 0;

	// Only add the stages that are not applied yet. Re-applying already active
	// stages used to call Stop2() and Play2() in the same frame on load, which
	// could leave the big damage particles stopped while stage 1 stayed active.
	for (u16 i = m_level_applied + 1; i <= dl; i++)
	{
		ApplyDamage(i);
	}
}