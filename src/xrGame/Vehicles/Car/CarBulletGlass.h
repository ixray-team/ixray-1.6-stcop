#pragma once

class IKinematics;
class NET_Packet;
class IReader;
class ISaveObject;

class CarBulletGlass
{
public:
	void Reset();
	void Bind(IKinematics& Model, float Strength, bool TrackCrushing = false);
	bool Hit(IKinematics& Model, u32 Pane, float Power);
	void Repair(IKinematics& Model);
	bool Damaged() const { return PaneCount && (!Damage.empty() || !Crushed.empty()); }
	xr_vector<u8>& CrushedPanes() { return Crushed; }

	void Save(NET_Packet& Packet) const;
	void Load(IReader& Packet);
	void Serialize(ISaveObject& Object);

private:
	// Damage is normalized so tuning the durability preserves broken panes.
	// Keep an intact car allocation-free. Bind validates the saved layout.
	float Durability = 0.f;
	u32 LayoutId = 0;
	u32 PaneCount = 0;
	xr_vector<float> Damage;
	xr_vector<u8> Crushed;
};
