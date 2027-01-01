SELFTEST(vehicle_bullet_damage, true)
{
	SBullet Shot{};
	SELFTEST_CHECK(Shot.RegisterCarDamage(1) && !Shot.RegisterCarDamage(1), "multiple layers of one car must send one hit");
	SELFTEST_CHECK(Shot.RegisterCarDamage(2) && Shot.RegisterCarDamage(3), "each new vehicle can take damage");
	SELFTEST_CHECK(!Shot.RegisterCarDamage(1) && !Shot.RegisterCarDamage(2), "returning to either car must not deal another hit");
	SBullet Next{};
	SELFTEST_CHECK(Next.RegisterCarDamage(1), "each bullet has independent damage history");
	return true;
}

namespace SelfTestDetail
{
	struct VehicleModelGuard
	{
		IRenderVisual* Visual;
		~VehicleModelGuard()
		{
			if (Visual)
			{
				::Render->model_Delete(Visual);
			}
		}
	};
}

SELFTEST(vehicle_body_wall_effects, true)
{
	constexpr const char* Fixture = "dynamics\\vehicles\\volga\\veh_gaz24_u_01";
	string_path Path;
	if (!FS.exist(Path, _game_meshes_, Fixture, ".ogf"))
	{
		Msg("* [selftest] vehicle_body_wall_effects skipped (Car Pack GAZ-24 unavailable)");
		return true;
	}
	SELFTEST_CHECK(::Render, "wall deformation requires a renderer");
	SelfTestDetail::VehicleModelGuard Guard{ ::Render->model_Create(Fixture) };
	IKinematics* Model = Guard.Visual ? Guard.Visual->dcast_PKinematics() : nullptr;
	SELFTEST_CHECK(Model, "the GAZ-24 must have a skeleton");

	// Probe the R4 field on a 7 cm straight impact, away from the lamps
	// and glass. The central strip is fully supported, including its lip.
	using Grid = IKinematics::BodyDentPatch;
	auto Patch = xr_make_shared<Grid>();
	Patch->Right.set(1.f, 0.f, 0.f);
	Patch->StepX = Patch->StepY = 0.1f;
	for (int I = 0; I < Grid::Count; ++I)
	{
		Patch->Stop[I] = 70;
		Patch->Depth[I] = std::abs(I / Grid::Columns - Grid::Rows / 2) <= 2 ? 255 : 0;
	}
	IKinematics::BodyDent Dent;
	Dent.Patch = Patch;
	Dent.Center.set(0.f, 0.f, 20.f);
	Dent.Radius = 1.f;
	Dent.Offset.set(0.f, 0.f, 0.07f);
	const auto Sample = [&](float Randomness, float Spread, float Bulge, float MaxOffset = 0.2f)
	{
		IKinematics::BodyDentSettings Settings;
		Settings.Randomness = Randomness;
		Settings.Spread = Spread;
		Settings.Bulge = Bulge;
		Settings.MaxOffset = MaxOffset;
		Model->BindBodyDents(Settings, {}, {});
		xr_vector<IKinematics::BodyDentHinge> Hinges;
		xr_vector<IKinematics::BodyDentLight> Points;
		for (int X = -8; X <= 8; ++X)
		{
			Points.push_back({ 0, Fvector(float(X) * 0.1f, 0.f, 20.f), 0.f });
		}
		Points.push_back({ 0, Fvector(0.f, 0.2f, 20.f), 0.f });
		Points.push_back({ 0, Fvector(0.f, -0.2f, 20.f), 0.f });
		Points.push_back({ 0, Fvector(0.6f, 0.f, 20.32f), 0.f });
		for (int I = 0; I <= 10; ++I)
		{
			Points.push_back({ 0, Fvector(0.8f + 0.01f * float(I), 0.f, 20.f), 0.f });
		}
		Model->SetBodyDents({ Dent }, Points, Hinges);
		return Points;
	};
	const auto Smooth = Sample(0.f, 0.f, 0.f);
	const auto Light = Sample(1.f, 0.f, 0.f);
	const auto Strong = Sample(4.f, 0.f, 0.f);
	float Small = 0.f, Large = 0.f;
	for (int I = 0; I < 17; ++I)
	{
		SELFTEST_CHECK(Smooth[I].Shift.similar(Dent.Offset, EPS_L), "zero controls must keep the original smooth wall");
		SELFTEST_CHECK(Strong[I].Shift.z >= 0.0639f, "folds must not let the nose protrude through the wall");
		Small = std::max(Small, Light[I].Shift.z - Smooth[I].Shift.z);
		Large = std::max(Large, Strong[I].Shift.z - Smooth[I].Shift.z);
	}
	SELFTEST_CHECK(Small > 0.001f && Large > 2.f * Small, "randomness must deepen folds even at full pressure");
	const auto Spread = Sample(0.f, 2.f, 0.f);
	SELFTEST_CHECK(Spread[0].Shift.x < -0.01f && Spread[16].Shift.x > 0.01f, "a flat panel must spread along the wall");
	const auto Lip = Sample(0.f, 0.f, 2.f);
	SELFTEST_CHECK(Lip[17].Shift.y > 0.01f && Lip[18].Shift.y < -0.01f && Lip[19].Shift.x > 0.01f,
		"bulge must lift both edges and displace the shoulder behind the face");
	Dent.Seed = 307;
	using Controls = IKinematics::BodyDentSettings;
	const auto NormalFolds = Sample(4.f, 0.f, 0.f);
	const auto TestFolds = Sample(Controls::MaxRandomness, 0.f, 0.f);
	float Extra = 0.f;
	for (size_t I = 0; I < 17; ++I)
	{
		Extra = std::max(Extra, TestFolds[I].Shift.z - NormalFolds[I].Shift.z);
	}
	SELFTEST_CHECK(Extra > 0.001f, "the extended range must exaggerate inward creases");
	const auto Limited = Sample(Controls::MaxRandomness, Controls::MaxSpread, Controls::MaxBulge, 0.05f);
	const auto Repeated = Sample(Controls::MaxRandomness, Controls::MaxSpread, Controls::MaxBulge, 0.05f);
	for (size_t I = 0; I < Limited.size(); ++I)
	{
		SELFTEST_CHECK(_valid(Limited[I].Shift) && Limited[I].Shift.magnitude() <= 0.0501f &&
			Limited[I].Shift.similar(Repeated[I].Shift, EPS_S), "the same seed must reproduce a capped deformation");
	}
	// A fully compressed node on a narrow post has no lateral wall effect.
	auto Post = xr_make_shared<Grid>(*Patch);
	std::fill_n(Post->Stop, Grid::Count, u16(0));
	std::fill_n(Post->Depth, Grid::Count, u8(0));
	Post->Depth[Grid::Count / 2] = 255;
	Dent.Patch = Post;
	const auto Narrow = Sample(4.f, 2.f, 2.f);
	SELFTEST_CHECK(Narrow[8].Shift.similar(Dent.Offset, EPS_L) && fis_zero(Narrow[5].Shift.square_magnitude()) &&
		fis_zero(Narrow[11].Shift.square_magnitude()), "a post strike must stay local with maximum effects");

	// Separated contacts used to push a vertex at x=0.87 past x=0.90.
	// Keep the anchor fixed and let the rim fold even when axial depth is zero.
	auto Pair = xr_make_shared<Grid>();
	Pair->Right = Post->Right;
	Pair->StepX = Pair->StepY = 0.1f;
	Pair->Depth[Grid::Count / 2 - 8] = Pair->Depth[Grid::Count / 2 + 8] = 255;
	Dent.Patch = Pair;
	Dent.Offset.z = 0.2f;
	const auto Flat = Sample(0.f, 0.f, 0.f);
	const auto Ripple = Sample(Controls::MaxRandomness, 0.f, 0.f);
	const auto Distorted = Sample(Controls::MaxRandomness, Controls::MaxSpread, Controls::MaxBulge);
	float Last = -flt_max;
	float Relief = 0.f;
	for (size_t I = 20; I < Distorted.size(); ++I)
	{
		const auto& Point = Distorted[I];
		const float X = Point.Center.x + Point.Shift.x;
		SELFTEST_CHECK(_valid(Point.Shift) && Point.Shift.magnitude() <= 0.2001f && X > Last,
			"the outer edge must stay ordered under extreme lateral flow");
		Last = X;
		Relief = std::max(Relief, std::abs(Ripple[I].Shift.z - Flat[I].Shift.z));
	}
	SELFTEST_CHECK(Relief > 0.001f && Ripple[20].Shift.similar(Dent.Offset, EPS_L) &&
		Distorted.back().Shift.square_magnitude() < EPS_S, "a local strike must crease between the anchor and the untouched edge");
	return true;
}

SELFTEST(vehicle_window_aim, true)
{
	constexpr const char* Fixture = "dynamics\\vehicles\\uaz\\veh_uaz_van_u_01";
	string_path Path;
	if (!FS.exist(Path, _game_meshes_, Fixture, ".ogf"))
	{
		Msg("* [selftest] vehicle_window_aim skipped (Car Pack UAZ van unavailable)");
		return true;
	}
	SELFTEST_CHECK(::Render, "vehicle aiming requires a renderer");
	SelfTestDetail::VehicleModelGuard Guard{ ::Render->model_Create(Fixture) };
	IKinematics* Model = Guard.Visual ? Guard.Visual->dcast_PKinematics() : nullptr;
	SELFTEST_CHECK(Model && Model->BindBulletMesh(), "the UAZ must supply bullet geometry");
	Model->CalculateBones_Invalidate();
	CarBulletGlass Glass;
	Glass.Bind(*Model, 0.5f);

	const Fvector Camera(-2.35f, 1.65f, -0.02f);
	const Fvector Forward(1.f, 0.f, 0.f);
	const Fvector Close(-1.25f, 1.65f, -0.02f);
	constexpr float TargetRange = 25.f;
	const auto Aim = [&](const Fvector& Start, float Range)
	{
		return CWeaponAimQuery::LimitByMesh(*Model, Fidentity, Start, Forward, Range);
	};
	SkeletonBulletHit Hit;
	const auto BreakPane = [&]()
	{
		return Model->TraceBullet(Fidentity, Camera, Forward, TargetRange, u32(-1), false, Hit) &&
			Hit.Glass && Glass.Hit(*Model, Hit.Pane, 0.5f);
	};
	SELFTEST_CHECK(std::abs(Aim(Camera, TargetRange) - 1.41f) < 0.02f, "near glass must set the aim range");
	SELFTEST_CHECK(Aim(Close, 0.6f) < 0.32f && BreakPane(), "intact glass must obstruct a close muzzle");
	SELFTEST_CHECK(Aim(Close, 0.6f) == 0.6f, "the muzzle must fit through the open near window");
	SELFTEST_CHECK(Aim(Fvector(-1.25f, 1.3f, -0.02f), 0.6f) < 0.3f, "metal below the window must still obstruct the muzzle");
	SELFTEST_CHECK(Aim(Camera, 2.5f) == 2.5f, "a closer target must win over the far pane");
	SELFTEST_CHECK(std::abs(Aim(Camera, TargetRange) - 3.29f) < 0.02f && BreakPane(), "the far pane must still obstruct the aim ray");
	const float Through = Aim(Camera, TargetRange);
	SELFTEST_CHECK(Through == TargetRange, "two open windows must preserve the target behind the van");

	// The lowered muzzle used to converge on the invisible cabin box.
	// At this distance that line strikes the trim above the opposite window.
	const Fvector Muzzle(-1.83f, 1.525f, -0.08f);
	const auto HitsVan = [&](float Range)
	{
		Fvector Target, Direction;
		Target.mad(Camera, Forward, Range);
		Direction.sub(Target, Muzzle).normalize_safe();
		return Model->TraceBullet(Fidentity, Muzzle, Direction, TargetRange, u32(-1), false, Hit);
	};
	SELFTEST_CHECK(HitsVan(1.332f) && !Hit.Glass && Hit.Point.y > 1.9f, "the old box range must reproduce the roof hit");
	SELFTEST_CHECK(!HitsVan(Through), "aiming behind the van must clear both windows from the muzzle");
	Glass.Repair(*Model);
	SELFTEST_CHECK(std::abs(Aim(Camera, TargetRange) - 1.41f) < 0.02f, "repair must restore the near pane");
	return true;
}

bool ValidateBodyWallSeriesForTest(IKinematics& Model);

SELFTEST(vehicle_bullet_collision, true)
{
	// Two opposite side windows. Each pane in this Car Pack fixture has
	// coincident front and back faces and shares a metal door bone.
	constexpr const char* Fixture = "dynamics\\vehicles\\gaz66\\veh_gaz66_u_02";
	string_path Path;
	if (!FS.exist(Path, _game_meshes_, Fixture, ".ogf"))
	{
		Msg("* [selftest] vehicle_bullet_collision skipped (Car Pack GAZ-66 unavailable)");
		return true;
	}
	SELFTEST_CHECK(::Render, "vehicle bullet test requires a renderer");
	SelfTestDetail::VehicleModelGuard Guard{ ::Render->model_Create(Fixture) };
	IKinematics* Model = Guard.Visual ? Guard.Visual->dcast_PKinematics() : nullptr;
	SELFTEST_CHECK(Model, "the GAZ-66 must have a skeleton");
	SELFTEST_CHECK(Model->BindBulletMesh(), "the active renderer must supply vehicle bullet geometry");
	Model->CalculateBones_Invalidate();

	const Fvector Start(-3.f, 2.15f, 1.8f);
	const Fvector Direction(1.f, 0.f, 0.f);
	const auto Trace = [&](const Fvector& Origin, float Range, SkeletonBulletHit& Hit)
	{
		return Model->TraceBullet(Fidentity, Origin, Direction, Range, u32(-1), false, Hit);
	};
	SkeletonBulletHit First, Second, Other;
	SELFTEST_CHECK(!Trace(Start, 1.f, Other), "a short ray must not reach the door");
	SELFTEST_CHECK(!Trace(Fvector(-3.f, 2.7f, 1.85f), 6.f, Other), "a ray above the cab must miss");
	SELFTEST_CHECK(Trace(Start, 6.f, First) && First.Glass && First.Pane != u32(-1), "the first pane must override the door material");
	Fvector PaneSize;
	SELFTEST_CHECK(Model->GetGlassPaneSize(First.Pane, PaneSize) && PaneSize.y > 0.f && PaneSize.z > PaneSize.x, "side glass must supply the emitter span");
	SELFTEST_CHECK(!Model->GetGlassPaneSize(u32(-1), PaneSize), "invalid glass cannot supply an emitter");
	Fvector PaneCenter;
	u16 PaneBone = BI_NONE;
	SELFTEST_CHECK(Model->GetGlassPaneCenter(First.Pane, PaneCenter, PaneBone) && PaneBone < Model->LL_BoneCount() && std::abs(PaneCenter.x) > 0.5f,
		"side glass must supply its bind-space center and mount");
	SELFTEST_CHECK(!Model->GetGlassPaneCenter(u32(-1), PaneCenter, PaneBone), "invalid glass cannot supply an emitter center");
	SELFTEST_CHECK(std::abs(First.Distance - 1.9013f) < 0.02f && First.Normal.dotproduct(Direction) < -0.9f, "near glass position and normal");
	SELFTEST_CHECK(Model->TraceBullet(Fidentity, First.Point, Direction, 4.f, First.Pane, true, Second) &&
		Second.Glass && Second.Pane != First.Pane && Second.Distance > 2.f, "the same pane must not block twice");
	SELFTEST_CHECK(Trace(Fvector(-3.f, 1.54f, 1.85f), 6.f, Other) && !Other.Glass, "the lower door must retain its bone material");

	// Run before binding collision dents. A stand-alone glass mask must
	// become visible to the next trace in the same frame, without a draw.
	CarBulletGlass Glass;
	Glass.Bind(*Model, 0.f);
	SELFTEST_CHECK(!Glass.Hit(*Model, First.Pane, 1.f) && !Glass.Damaged(), "zero durability disables bullet breakage");
	Glass.Bind(*Model, 0.5f);
	SELFTEST_CHECK(!Glass.Hit(*Model, u32(-1), 1.f) && !Glass.Hit(*Model, First.Pane, 0.f) && !Glass.Damaged(), "invalid hits must not consume durability");
	SELFTEST_CHECK(!Glass.Hit(*Model, First.Pane, 0.25f) && Glass.Damaged() && Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "a partial hit must leave the pane in the trace");
	SELFTEST_CHECK(Glass.Hit(*Model, First.Pane, 0.25f) && !Glass.Hit(*Model, First.Pane, 1.f), "the threshold must fire exactly once");
	Fvector BrokenCenter;
	u16 BrokenBone = BI_NONE;
	SELFTEST_CHECK(Model->GetGlassPaneCenter(First.Pane, BrokenCenter, BrokenBone) && BrokenCenter.similar(PaneCenter) && BrokenBone == PaneBone,
		"hiding a broken pane must preserve its emitter center and mount");
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane && !Glass.Hit(*Model, Second.Pane, 0.25f), "the opposite pane has independent durability");

	NET_Packet Packet;
	Glass.Save(Packet);
	const size_t Size = Packet.B.data.size();
	SELFTEST_CHECK(Size > 0, "glass damage must be saved without dents");
	Packet.w_u32(0x12345678);
	Packet.w_u32(0x87654321);
	Packet.w_u32(0x12345678);
	Glass.Repair(*Model);
	SELFTEST_CHECK(!Glass.Damaged() && Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "repair restores glass on an undented car");
	IReader Reader(Packet.B.data.data(), Packet.B.data.size());
	Glass.Load(Reader);
	SELFTEST_CHECK(Reader.tell() == intptr_t(Size), "the glass tail must stop before the script binder");
	Glass.Bind(*Model, 0.5f);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "a broken pane must survive save/load");
	SELFTEST_CHECK(Glass.Hit(*Model, Second.Pane, 0.25f) && !Trace(Start, 6.f, Other), "the second pane must retain partial damage across save/load");
	Glass.Repair(*Model);
	CarBulletGlass Legacy;
	Legacy.Load(Reader);
	SELFTEST_CHECK(Reader.tell() == intptr_t(Size) && !Legacy.Damaged(), "a legacy binder must remain untouched");
	IReader Truncated(Packet.B.data.data(), Size - 1);
	Legacy.Load(Truncated);
	SELFTEST_CHECK(Truncated.tell() == 0, "a truncated glass tail must be rejected");
	Packet.B.data.data()[sizeof(u32)] ^= 1;
	IReader DifferentLayout(Packet.B.data.data(), Size);
	Legacy.Load(DifferentLayout);
	Legacy.Bind(*Model, 0.5f);
	SELFTEST_CHECK(!Legacy.Damaged() && Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "a different pane layout must discard stale damage");

	IKinematics::BodyDentSettings Settings;
	Settings.GlassLimit = 0.04f;
	Model->BindBodyDents(Settings, {}, {});
	SELFTEST_CHECK(ValidateBodyWallSeriesForTest(*Model), "alternating corner impacts must press both bumpers without widening post strikes");
	Glass.Bind(*Model, 0.5f);
	xr_vector<IKinematics::BodyDentLight> Lights;
	xr_vector<IKinematics::BodyDentHinge> Hinges;
	IKinematics::BodyDent Dent;
	Dent.Center = First.Point;
	Dent.Offset.set(0.1f, 0.f, 0.f);
	Dent.Radius = 1.f;
	// Offset the footprint origin beyond the old spherical bullet update
	// region. The whole near pane must move and its hit distance must follow.
	{
		auto Grid = xr_make_shared<IKinematics::BodyDentPatch>();
		Grid->Right.set(0.f, 0.f, 1.f);
		Grid->StepX = 0.32f;
		Grid->StepY = 0.2f;
		std::fill_n(Grid->Depth, Grid->Count, u8(255));
		auto Flat = Dent;
		Flat.Center.z -= 1.5f;
		Flat.Patch = Grid;
		Flat.Offset.set(0.025f, 0.f, 0.f);
		IKinematics::BodyDentProfile Before, After;
		SELFTEST_CHECK(Model->GetBodyDentProfile(Flat, *Grid, {}, Before) &&
			Model->GetBodyDentProfile(Flat, *Grid, { Flat }, After), "a wall must sample deformable vertices");
		bool Moved = false;
		for (int I = 0; I < Grid->Count; ++I)
		{
			Moved |= Before.Current[I] != flt_max && After.Current[I] != flt_max && After.Current[I] > Before.Current[I] + 0.01f;
		}
		SELFTEST_CHECK(Moved, "the next stroke must observe the damaged contour");
		SELFTEST_CHECK(Model->SetBodyDents({ Flat }, Lights, Hinges).empty(), "a shallow wall dent must leave the glass intact");
		SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane && Other.Distance > First.Distance + 0.01f,
			"bullet refit must cover the far end of a broad dent");
		Flat.Offset = Dent.Offset;
		SELFTEST_CHECK(!Model->SetBodyDents({ Flat }, Lights, Hinges).empty() && Trace(Start, 6.f, Other) && Other.Pane == Second.Pane,
			"the area dent must crush the near pane only");
		SELFTEST_CHECK(Model->SetBodyDents({}, Lights, Hinges).empty() && Trace(Start, 6.f, Other) && Other.Pane == First.Pane,
			"repair must silently restore the original surface");
	}
	IKinematics::BodyDent Opposite = Dent;
	Opposite.Center = Second.Point;
	Opposite.Offset.invert();
	const auto Breaks = Model->SetBodyDents({ Dent, Opposite }, Lights, Hinges);
	const auto BreakCount = [&](u32 Pane)
	{
		return std::count_if(Breaks.begin(), Breaks.end(), [Pane](const auto& Break)
		{
			return Break.Pane == Pane && Break.DisplacementSquared > 0.f;
		});
	};
	SELFTEST_CHECK(BreakCount(First.Pane) == 1 && BreakCount(Second.Pane) == 1, "one shard burst per newly crushed pane, including double-sided glass");
	SELFTEST_CHECK(Model->SetBodyDents({ Dent, Opposite }, Lights, Hinges).empty(), "persistent dents must not replay break effects");
	SELFTEST_CHECK(Model->SetBodyDents({}, Lights, Hinges).empty(), "repair must be silent");
	Model->SetBodyDents({ Dent }, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Glass && Other.Pane == Second.Pane, "a broken near window must not hide the opposite pane");
	Model->SetBodyDents({}, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane && Other.Point.similar(First.Point, EPS_L), "repair must restore the near window without a draw");
	SELFTEST_CHECK(Glass.Hit(*Model, First.Pane, 1.f), "one powerful hit can break a pane");
	const auto AfterShot = Model->SetBodyDents({ Dent }, Lights, Hinges);
	SELFTEST_CHECK(std::none_of(AfterShot.begin(), AfterShot.end(), [&](const auto& Break)
	{
		return Break.Pane == First.Pane;
	}), "a bullet-broken pane must not emit shards again when crushed");
	Model->SetBodyDents({}, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "removing a dent must preserve bullet damage");
	Model->SetBodyDents({ Dent }, Lights, Hinges);
	Glass.Repair(*Model);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "repairing bullet damage must preserve collision damage");
	Model->SetBodyDents({}, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "clearing both causes must restore the original pane");

	// Evicting a dent does not repair glass. Save both causes, then
	// restore them before the first render pass and repair independently.
	Glass.Bind(*Model, 0.5f, true);
	Model->SetBodyDents({ Dent }, Lights, Hinges, &Glass.CrushedPanes());
	Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes());
	SELFTEST_CHECK(Glass.Damaged() && Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "evicted dents must not restore crushed glass");
	NET_Packet CrushedOnly;
	Glass.Save(CrushedOnly);
	SELFTEST_CHECK(!Glass.Hit(*Model, Second.Pane, 0.25f), "partial shot damage on opposite pane");
	NET_Packet Both;
	Glass.Save(Both);
	const size_t BothSize = Both.B.data.size();
	Both.w_u32(0x12345678);
	Glass.Reset();
	Model->SetBodyDents({}, Lights, Hinges);
	IReader Combined(Both.B.data.data(), Both.B.data.size());
	Glass.Load(Combined);
	Glass.Bind(*Model, 0.5f, true);
	SELFTEST_CHECK(Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes()).empty(), "loading crushed panes must not replay break effects");
	SELFTEST_CHECK(Combined.tell() == intptr_t(BothSize) && Trace(Start, 6.f, Other) && Other.Pane == Second.Pane, "restore crushed pane without consuming binder data");
	SELFTEST_CHECK(Glass.Hit(*Model, Second.Pane, 0.25f) && !Trace(Start, 6.f, Other), "mixed save must keep opposite pane durability");
	Glass.CrushedPanes().clear();
	Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes());
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane, "body repair must restore the crushed pane");
	Glass.Repair(*Model);
	IReader Only(CrushedOnly.B.data.data(), CrushedOnly.B.data.size());
	Glass.Load(Only);
	Glass.Bind(*Model, 0.f, true);
	Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes());
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == Second.Pane && !Glass.Hit(*Model, Second.Pane, 1.f), "collision damage persists with bullet breakage disabled");
	Glass.CrushedPanes().clear();
	Model->SetBodyDents({}, Lights, Hinges, &Glass.CrushedPanes());
	IReader ShortGlass(Both.B.data.data(), BothSize - 1);
	Glass.Load(ShortGlass);
	SELFTEST_CHECK(ShortGlass.tell() == 0 && !Glass.Damaged(), "a truncated mixed glass record must be rejected");

	// Refit the near pane, then move the dent to the opposite door.
	// Old leaf bounds and vertices must revert without a pose change.
	Dent.Offset.set(0.03f, 0.f, 0.f);
	Dent.Radius = 1.5f;
	Model->SetBodyDents({ Dent }, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane && Other.Distance > First.Distance + 0.005f, "a dented pane moves with the refitted mesh");
	Dent.Center = Second.Point;
	Dent.Offset.invert();
	Model->SetBodyDents({ Dent }, Lights, Hinges);
	SELFTEST_CHECK(Trace(Start, 6.f, Other) && Other.Pane == First.Pane && Other.Point.similar(First.Point, EPS_L), "moving a dent must restore the previous region");
	Model->SetBodyDents({}, Lights, Hinges);
	return true;
}
