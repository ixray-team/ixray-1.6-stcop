SELFTEST(car_part_max_health_save, false)
{
	// The section only provides the base class string; the door and wheel
	// vectors are filled directly, so any valid spawn section works here.
	// flSavedData makes STATE_Write call data_save, the path used by the
	// compressed single-player saves.
	CSE_ALifeCar source("wpn_ak74");
	source.ID = 7;
	source._flags.set(CSE_PHSkeleton::flSavedData, true);
	source.door_states.resize(1);
	source.door_states[0].open_state = 1;
	source.door_states[0].health = 1.5f;
	source.door_states[0].MaxHealth = 3.f;
	source.wheel_states.resize(2);
	source.wheel_states[0].health = 0.75f;
	source.wheel_states[0].MaxHealth = 2.f;
	source.wheel_states[1].health = 0.f;
	source.wheel_states[1].MaxHealth = 0.f;

	NET_Packet current;
	{
		SpawnWrite::ScopedVersion version(SPAWN_VERSION);
		source.Spawn_Write(current, true);
	}
	CSE_ALifeCar currentLoaded("wpn_ak74");
	SELFTEST_CHECK(currentLoaded.Spawn_ReadWithOptions(current, false), "current car spawn must load");
	SELFTEST_CHECK(current.r_eof(), "current car saved data must be consumed exactly");
	SELFTEST_CHECK(currentLoaded.door_states.size() == 1 && currentLoaded.door_states[0].open_state == 1, "door state mismatch");
	SELFTEST_CHECK(currentLoaded.door_states[0].health == 1.5f && currentLoaded.door_states[0].MaxHealth == 3.f, "door health and maximum must round trip");
	SELFTEST_CHECK(currentLoaded.wheel_states.size() == 2, "wheel count mismatch");
	SELFTEST_CHECK(currentLoaded.wheel_states[0].health == 0.75f && currentLoaded.wheel_states[0].MaxHealth == 2.f, "wheel health and maximum must round trip");
	SELFTEST_CHECK(currentLoaded.wheel_states[1].health == 0.f && currentLoaded.wheel_states[1].MaxHealth == 0.f, "an indestructible wheel must keep a zero maximum");

	// Pre-138 saves only contain health. The reader must skip the missing
	// maximum and leave it unknown (-1) instead of consuming the next field.
	NET_Packet legacy;
	{
		SpawnWrite::ScopedVersion version(SPAWN_VERSION_CAR_PART_MAX_HEALTH - 1);
		source.Spawn_Write(legacy, true);
	}
	CSE_ALifeCar legacyLoaded("wpn_ak74");
	SELFTEST_CHECK(legacyLoaded.Spawn_ReadWithOptions(legacy, false), "legacy car spawn must load");
	SELFTEST_CHECK(legacy.r_eof(), "legacy car saved data must be consumed exactly");
	SELFTEST_CHECK(legacyLoaded.door_states.size() == 1 && legacyLoaded.door_states[0].health == 1.5f, "legacy door health must stay absolute");
	SELFTEST_CHECK(legacyLoaded.door_states[0].MaxHealth < 0.f, "a legacy save must leave the door maximum unknown");
	SELFTEST_CHECK(legacyLoaded.wheel_states.size() == 2 && legacyLoaded.wheel_states[0].health == 0.75f, "legacy wheel health must stay absolute");
	SELFTEST_CHECK(legacyLoaded.wheel_states[0].MaxHealth < 0.f, "a legacy save must leave the wheel maximum unknown");

	// A save without MaxHealth restores the part fully, while a network state
	// keeps its absolute health.
	CDamagableHealthItem RestoredPart;
	RestoredPart.Init(4.f, 3);
	RestoredPart.RestoreHealth(legacyLoaded.wheel_states[0].health, legacyLoaded.wheel_states[0].MaxHealth, true);
	SELFTEST_CHECK(RestoredPart.GetHealth() == 4.f, "a legacy save must restore a wheel to full health");
	RestoredPart.Init(4.f, 3);
	RestoredPart.RestoreHealth(legacyLoaded.wheel_states[0].health, legacyLoaded.wheel_states[0].MaxHealth, false);
	SELFTEST_CHECK(RestoredPart.GetHealth() == 0.75f, "a network state must keep absolute health");

	// A save with a stored maximum restores the damage fraction.
	RestoredPart.Init(4.f, 3);
	RestoredPart.RestoreHealth(currentLoaded.wheel_states[0].health, currentLoaded.wheel_states[0].MaxHealth, true);
	SELFTEST_CHECK(RestoredPart.GetHealth() == 1.5f, "a current save must restore the wheel damage fraction");
	return true;
}
