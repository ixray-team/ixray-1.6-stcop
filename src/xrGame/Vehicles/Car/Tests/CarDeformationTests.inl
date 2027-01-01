// Probe the final R4 displacement at bumper vertices using the same sampler
// as the lights. Keep the synthetic bumper away from the fixture's glass.
bool ValidateBodyWallSeriesForTest(IKinematics& Model)
{
	using namespace CarDeformation;
	const Fvector Size(2.f, 1.4f, 4.f);
	constexpr float Stroke = 0.08f;
	xr_vector<IKinematics::BodyDentHinge> Hinges;
	xr_vector<IKinematics::BodyDentLight> Probes;
	for (float End : { -1.f, 1.f })
	{
		const Fvector Origin(0.f, 0.f, End * 50.f);
		Probes.clear();
		for (int I = -10; I <= 10; ++I)
		{
			Probes.push_back({ 0, Fvector(float(I) * 0.1f, 0.f, Origin.z), 0.f });
		}
		xr_vector<Dent> Stored;
		for (int Hit = 0; Hit < 4; ++Hit)
		{
			const float Side = Hit % 2 == 0 ? -1.f : 1.f;
			const Fvector Corner(Side, 0.f, Origin.z);
			Fvector Axis(-Side * 0.02f, 0.f, End);
			Axis.normalize();
			ImpactPlane Plane;
			ImpactScratch Scratch;
			ImpactGeometry Wall;
			Wall.Static = true;
			Wall.Tolerance = 0.1f;
			if (!Plane.Init(Corner, Axis, Origin, Size))
			{
				return false;
			}
			const Fvector L = Plane.Center - Plane.Grid.Right * 2.f, R = Plane.Center + Plane.Grid.Right * 2.f;
			const Fvector Up(0.f, 1.f, 0.f);
			if (!Scratch.Triangles.emplace_back().Init(L - Up, R - Up, R + Up, Axis) ||
				!Scratch.Triangles.emplace_back().Init(L - Up, L + Up, R + Up, Axis) ||
				!Plane.SampleObstacle(Wall, Corner, Stroke, Scratch))
			{
				return false;
			}
			const Fvector Reference = Plane.Center;
			BodyDentSampling::Projection Surface(Scratch.Profile, 1.f);
			for (const auto& Probe : Probes)
			{
				const Fvector Rest = Probe.Center - Reference;
				const Fvector Current = Rest + Probe.Shift;
				Surface.Point({ Current.dotproduct(Plane.Grid.Right) / Plane.Grid.StepX + 10.f, 7.f,
					Rest.dotproduct(Axis), Current.dotproduct(Axis) });
			}
			if (!Plane.Crush(Scratch, Stroke, 0.55f) || !Plane.Grid.HasStop())
			{
				return false;
			}
			// Deliberately omit the ordinary depth at the very center. A
			// check of the grid alone would miss this regression in the field.
			Plane.Grid.Depth[Patch::Count / 2] = 0;
			Dent Value;
			Value.Offset.mul(Axis, Stroke);
			Value.Center = Plane.Center;
			Value.Radius = 1.f;
			Value.Patch = xr_make_shared<Patch>(Plane.Grid);
			Value.Seed = 7;
			if (!Valid(Value) || !StorePatch(Stored, Value, {}) || Stored.size() != 1 ||
				!Model.SetBodyDents(Stored, Probes, Hinges).empty())
			{
				return false;
			}
			for (const auto& Probe : Probes)
			{
				const float Final = (Probe.Center - Reference + Probe.Shift).dotproduct(Axis);
				if (!_valid(Final) || Final < Scratch.Info.First + Stroke - 0.009f)
				{
					return false;
				}
			}
		}
		if (Probes[10].Shift.z * End < 0.14f)
		{
			return false;
		}
		// Isolate a post strike at the same location. The shoulders must stay put.
		auto Local = xr_make_shared<Patch>();
		Local->StepX = Local->StepY = 0.1f;
		Local->Right.set(1.f, 0.f, 0.f);
		Local->Depth[Patch::Count / 2] = 255;
		Dent Pole;
		Pole.Center = Origin;
		Pole.Offset.set(0.f, 0.f, Stroke * End);
		Pole.Radius = 1.f;
		Pole.Patch = Local;
		Model.SetBodyDents({ Pole }, Probes, Hinges);
		if (!fsimilar(Probes[10].Shift.z * End, Stroke) || !fis_zero(Probes[7].Shift.square_magnitude()) ||
			!fis_zero(Probes[13].Shift.square_magnitude()))
		{
			return false;
		}
	}
	Model.SetBodyDents({}, Probes, Hinges);
	return true;
}

bool ValidateBodyImpactSurfacesForTest()
{
	using namespace CarDeformation;
	const Fvector Center(0.f, 0.f, 0.f), Axis(0.f, 0.f, 1.f);
	const Fvector Size(2.f, 1.4f, 4.f);
	const Fvector Left(-1.f, 0.f, 0.f), Right(1.f, 0.f, 0.f);
	constexpr int Mid = Patch::Count / 2;
	constexpr int A = Mid - Patch::Columns / 2, B = Mid + Patch::Columns / 2;
	ImpactGeometry Wall;
	Wall.Static = true;
	Wall.Tolerance = 0.1f;
	ImpactScratch Scratch;
	// Two finite triangles, with opposite winding and an interior seam.
	const Fvector P(-2.f, -1.f, 0.f), Q(2.f, -1.f, 0.f), R(2.f, 1.f, 0.f), S(-2.f, 1.f, 0.f);
	ImpactTriangle Degenerate;
	if (!Scratch.Triangles.emplace_back().Init(P, Q, R, Axis) || !Scratch.Triangles.emplace_back().Init(P, S, R, Axis) ||
		Degenerate.Init(P, Q, Q, Axis) || Degenerate.Init(P, Q, R, Fvector(0.f, 1.f, 0.f)))
	{
		return false;
	}
	ImpactPlane Plane;
	if (!Plane.Init(Left, Axis, Center, Size) || !Plane.SampleObstacle(Wall, Left, 0.2f, Scratch))
	{
		return false;
	}
	for (int I = 0; I < Patch::Count; ++I)
	{
		if (!fis_zero(Scratch.Surface[I]))
		{
			return false;
		}
		Scratch.Profile.Rest[I] = Scratch.Profile.Current[I] = 0.f;
	}
	// The visually protruding center must take the next stroke, even when
	// the rigid collision reports only the already recessed left corner.
	Scratch.Profile.Current[A] = Scratch.Profile.Current[B] = 0.15f;
	if (!Plane.Crush(Scratch, 0.2f, 0.55f) || Plane.Grid.Depth[A] != 64 || Plane.Grid.Depth[Mid] != 255 || Plane.Grid.Depth[B] != 64 ||
		Plane.Grid.Stop[A] != 200 || Plane.Grid.Stop[Mid] != 200 || Plane.Grid.Stop[B] != 200 || Scratch.Info.Pressed != Patch::Count)
	{
		return false;
	}
	// Compare bounded rasterization with an exhaustive sample on a ramp
	// crossing the grid border and a small near face over the wall seam.
	ImpactScratch Mixed;
	Mixed.Triangles = Scratch.Triangles;
	if (!Mixed.Triangles.emplace_back().Init(Fvector(-1.3f, -0.5f, 0.02f),
			Fvector(-0.15f, 0.3f, 0.07f), Fvector(-0.1f, -0.4f, 0.01f), Axis) ||
		!Mixed.Triangles.emplace_back().Init(Fvector(-0.03f, -0.02f, 0.05f),
			Fvector(0.f, 0.04f, 0.05f), Fvector(0.03f, -0.02f, 0.05f), Axis))
	{
		return false;
	}
	ImpactPlane TestPlane;
	if (!TestPlane.Init(Right, Axis, Center, Size) || !TestPlane.SampleObstacle(Wall, Right, 0.2f, Mixed) ||
		TestPlane.Wall.Left != 0 || TestPlane.Wall.Right != Patch::Columns - 1)
	{
		return false;
	}
	for (int I = 0; I < Patch::Count; ++I)
	{
		float Expected = -flt_max;
		for (const auto& Tri : Mixed.Triangles)
		{
			float Z;
			if (Tri.Height(TestPlane.Sample(I), Axis, Z))
			{
				Expected = std::max(Expected, Z);
			}
		}
		if (!fsimilar(Expected, Mixed.Surface[I], EPS_L))
		{
			return false;
		}
	}
	// Two layers project to one cell. The front layer changed after a dent.
	// An interior sample on a large triangle must survive either winding.
	IKinematics::BodyDentProfile Profile;
	BodyDentSampling::Projection Projection(Profile, 1.f);
	Projection.Point({ 10.f, 7.f, 0.f, 0.15f });
	Projection.Point({ 10.f, 7.f, 0.05f, 0.05f });
	if (!Projection.HasSamples() || !fsimilar(Profile.Rest[Mid], 0.05f) || !fsimilar(Profile.Current[Mid], 0.05f))
	{
		return false;
	}
	const BodyDentSampling::Vertex T0{ 2.f, 3.f, 0.f, 0.f }, T1{ 18.f, 3.f, 0.f, 0.f }, T2{ 10.f, 11.f, 0.02f, 0.06f };
	Projection.Triangle(T0, T0, T1);
	Projection.Triangle(T0, T1, T2);
	Projection.Triangle(T2, T1, T0);
	if (!fsimilar(Profile.Rest[Mid], 0.01f) || !fsimilar(Profile.Current[Mid], 0.03f) || Profile.Current[A] != flt_max)
	{
		return false;
	}
	Fvector Gradient;
	const float Press = BodyDentSampling::Press(Plane.Grid, Plane.Up, Axis, Center, 0.004f, Gradient);
	if (!(Press > 0.195f && Press < 0.2f) || !_valid(Gradient) ||
		BodyDentSampling::Press(Plane.Grid, Plane.Up, Axis, Fvector(0.f, 0.f, 0.23f), 0.004f, Gradient) != 0.f)
	{
		return false;
	}
	ImpactPlane Angled;
	if (!Angled.Init(Right, Axis, Center, Size) || !Angled.SampleObstacle(Wall, Right, 0.15f, Scratch))
	{
		return false;
	}
	for (int I = 0; I < Patch::Count; ++I)
	{
		// 30 degrees from a straight impact, 0.15 m stroke.
		Scratch.Profile.Current[I] = (Angled.Sample(I).x + 1.f) * 0.5f;
	}
	if (!Angled.Crush(Scratch, 0.15f, 0.55f) || Angled.Grid.Depth[A] != 255 || Angled.Grid.Depth[A + 2] == 0 ||
		Angled.Grid.Depth[A + 4] != 0 || Angled.Grid.Depth[Mid] != 0 || Angled.Grid.Depth[B] != 0)
	{
		return false;
	}
	// A gap in a compound body must not fill like the face of its bounding box.
	ImpactGeometry Pair;
	Pair.Tolerance = 0.1f;
	Shape Part;
	Part.Form.identity();
	Part.Form.c.set(-0.9f, 0.f, -0.5f);
	Part.HalfSize.set(0.15f, 0.4f, 0.5f);
	Pair.Shapes.push_back(Part);
	Part.Form.c.x = 0.9f;
	Pair.Shapes.push_back(Part);
	ImpactPlane Split;
	if (!Split.Init(Left, Axis, Center, Size) || !Split.SampleObstacle(Pair, Left, 0.2f, Scratch) ||
		Split.Wall.Right >= 0 || !fis_zero(Scratch.Surface[A]) || !fis_zero(Scratch.Surface[B]) ||
		Scratch.Surface[Mid] != -flt_max || Scratch.Surface[A + Patch::Columns * 6] != -flt_max)
	{
		return false;
	}
	// Even a full-size adjacent part must not upgrade the narrow hit.
	Shape Wide;
	Wide.Form.identity();
	Wide.Form.c.set(0.f, 0.f, -0.5f);
	Wide.HalfSize.set(1.1f, 0.8f, 0.5f);
	Pair.Shapes.push_back(Wide);
	if (!Split.SampleObstacle(Pair, Left, 0.2f, Scratch) || Split.Wall.Right >= 0)
	{
		return false;
	}
	Pair.Shapes = { Wide };
	if (!Split.SampleObstacle(Pair, Left, 0.2f, Scratch) || Split.Wall.Right != Patch::Columns - 1 ||
		!Split.Crush(Scratch, 0.2f, 0.55f) || !Split.Grid.HasStop())
	{
		return false;
	}
	// A static wall ending at the middle of the bumper has a finite edge.
	ImpactScratch Edge;
	const Fvector Base(0.f, -1.f, 0.f), Top(0.f, 1.f, 0.f);
	if (!Edge.Triangles.emplace_back().Init(P, Base, Top, Axis) || !Edge.Triangles.emplace_back().Init(P, Top, S, Axis))
	{
		return false;
	}
	std::fill_n(Edge.Profile.Rest, Patch::Count, 0.f);
	std::fill_n(Edge.Profile.Current, Patch::Count, 0.f);
	ImpactPlane Half;
	if (!Half.Init(Left, Axis, Center, Size) || !Half.SampleObstacle(Wall, Left, 0.2f, Edge) ||
		!Half.Crush(Edge, 0.2f, 0.55f) || Half.Grid.Stop[Mid] != 200 || Half.Grid.Stop[Mid + 1] || Half.Grid.Depth[B] ||
		BodyDentSampling::Press(Half.Grid, Half.Up, Axis, Fvector(0.06f, 0.f, 0.f), 0.004f, Gradient) != 0.f)
	{
		return false;
	}
	ImpactGeometry Pole;
	Pole.Tolerance = 0.08f;
	Part.Form.c.set(0.05f, 0.f, -0.02f);
	Part.Type = Shape::Kind::Cylinder;
	Part.HalfSize.set(0.02f, 0.8f, 0.f);
	Pole.Shapes.push_back(Part);
	// A wide face just behind the end of the stroke still lies inside
	// the sampling slab. It cannot replace this 4 cm pole at the anchor.
	Wide.Form.c.z = -0.65f;
	Pole.Shapes.push_back(Wide);
	std::fill_n(Scratch.Profile.Current, Patch::Count, 0.f);
	ImpactPlane Narrow;
	const Fvector Tip(0.05f, 0.f, 0.f);
	if (!Narrow.Init(Tip, Axis, Center, Size) || !Narrow.SampleObstacle(Pole, Tip, 0.1f, Scratch) ||
		(!fis_zero(Scratch.Surface[Mid]) && !fis_zero(Scratch.Surface[Mid + 1])) || Narrow.Wall.Right >= 0 ||
		!Narrow.Crush(Scratch, 0.1f, 0.55f) || Narrow.Grid.HasStop() || Narrow.Grid.Depth[A] || Narrow.Grid.Depth[B] ||
		Narrow.Grid.Depth[Mid - 1] || Narrow.Grid.Depth[Mid + 2] || Narrow.Grid.Depth[Mid] + Narrow.Grid.Depth[Mid + 1] != 255)
	{
		return false;
	}
	Part.Form.c.set(0.f, 0.f, -0.5f);
	Part.HalfSize.set(0.5f, 0.8f, 0.f);
	Part.Type = Shape::Kind::Cylinder;
	float Height = 0.f;
	const Fvector Curve(0.3f, 0.f, 0.f), Up(0.f, 1.f, 0.f);
	if (!ShapeHeight(Part, Curve, Axis, Height) || !fsimilar(Height, -0.1f) ||
		!ShapeHeight(Part, Part.Form.c, Up, Height) || !fsimilar(Height, 0.8f) ||
		ShapeHeight(Part, Up, Axis, Height) || ShapeHeight(Part, Right, Up, Height))
	{
		return false;
	}
	Part.Type = Shape::Kind::Sphere;
	if (!ShapeHeight(Part, Curve, Axis, Height) || !fsimilar(Height, -0.1f) || ShapeHeight(Part, Right, Axis, Height))
	{
		return false;
	}
	Wide.Form.c.z = -0.5f;
	Pole.Shapes = { Part, Wide };
	if (!Narrow.Init(Center, Axis, Center, Size) || !Narrow.SampleObstacle(Pole, Center, 0.1f, Scratch) || Narrow.Wall.Right >= 0)
	{
		return false;
	}
	Dent First;
	First.Center = Center;
	First.Offset.mul(Axis, 0.2f);
	First.Radius = 1.f;
	First.Seed = 5;
	First.Patch = xr_make_shared<Patch>(Plane.Grid);
	xr_vector<Dent> Stored;
	if (!Valid(First) || !StorePatch(Stored, First, {}))
	{
		return false;
	}
	const auto Original = Stored;
	auto Later = xr_make_shared<Patch>(*First.Patch);
	std::fill_n(Later->Stop, Patch::Count, u16(400));
	Dent Second = First;
	Second.Patch = Later;
	if (!StorePatch(Stored, Second, {}) || Stored.size() != 1 || !fsimilar(Stored.front().Offset.z, 0.4f) ||
		Stored.front().Patch->Stop[Mid] != 400 || Original.front().Patch->Stop[Mid] != 200 ||
		!fsimilar(Original.front().Offset.z, 0.2f) || Stored.front().Patch == Original.front().Patch)
	{
		return false;
	}
	// Each step is less than half a millimetre. Rounding each one would
	// leave the stop fixed while the rest of the panel recovers.
	auto Gradual = Stored;
	for (int I = 0; I < 100; ++I)
	{
		Repair(Gradual, float(I), float(I + 1), 1000.f);
	}
	if (!fsimilar(Gradual.front().Patch->Stop[Mid], 360.f, 0.01f) ||
		!fsimilar(Gradual.front().Offset.z, 0.36f, EPS_L))
	{
		return false;
	}
	Repair(Stored, 0.5f, 0.75f, 1.f);
	if (!fsimilar(Stored.front().Offset.z, 0.2f) || Stored.front().Patch->Stop[Mid] != 200 || Later->Stop[Mid] != 400 ||
		!Add(Stored, Center, Axis, 0.1f, 1.f) || Stored.size() != 2)
	{
		return false;
	}
	NET_Packet Packet;
	WriteDents(Packet, Stored);
	const auto Bytes = Packet.B.data.size();
	Packet.w_u32(0x12345678);
	xr_vector<Dent> Loaded;
	IReader Truncated(Packet.B.data.data(), Bytes - 1);
	ReadDents(Truncated, Loaded, true);
	if (!Loaded.empty() || Truncated.tell() != 0)
	{
		return false;
	}
	IReader Reader(Packet.B.data.data(), Packet.B.data.size());
	ReadDents(Reader, Loaded, true);
	if (Loaded.size() != 2 || !Loaded.front().Patch || Loaded.back().Patch || Reader.tell() != intptr_t(Bytes) ||
		Reader.r_u32() != 0x12345678 || !fsimilar(Loaded.front().Offset.z, 0.2f) ||
		Loaded.front().Patch->Depth[Mid] != 255 || Loaded.front().Patch->Depth[A] != 64 || Loaded.front().Patch->Stop[Mid] != 200)
	{
		return false;
	}
	// A local footprint must keep the DNT4 format and a separate slot.
	Dent Local = First;
	auto Legacy = xr_make_shared<Patch>(*First.Patch);
	std::fill_n(Legacy->Stop, Patch::Count, u16(0));
	Local.Patch = Legacy;
	if (!StorePatch(Stored, Local, {}) || Stored.size() != 3 || Stored.back().Patch->HasStop())
	{
		return false;
	}
	NET_Packet Previous;
	WriteDents(Previous, { Local });
	IReader Older(Previous.B.data.data(), Previous.B.data.size());
	if (Older.r_u32() != PatchMagic)
	{
		return false;
	}
	Older.seek(0);
	xr_vector<Dent> Converted;
	ReadDents(Older, Converted, true);
	if (Converted.size() != 1 || !Converted.front().Patch || Converted.front().Patch->HasStop() ||
		Converted.front().Patch->Depth[Mid] != 255 || Older.elapsed() != 0)
	{
		return false;
	}
	auto Invalid = xr_make_shared<Patch>(*First.Patch);
	First.Patch = Invalid;
	Invalid->StepX = 0.f;
	if (Valid(First))
	{
		return false;
	}
	Invalid->StepX = 0.1f;
	Invalid->Right = Axis;
	Repair(Loaded, 0.75f, 1.f, 1.f);
	return !Valid(First) && Loaded.empty();
}

bool ValidateBodyDentsForTest()
{
	using namespace CarDeformation;
	if (!CarLightDamage::ValidateForTest())
	{
		return false;
	}
#ifndef IXRAY_PHYSICS_BOX3D
	if (!ValidatePointImpactForTest())
	{
		return false;
	}
#endif
	// Silence an already broken lamp, pick only one new failure, and
	// allow the same fixture to break again after a repair.
	xr_vector<IKinematics::BodyDentLight> Lamps;
	Lamps.push_back({ 1, Fvector(0.f, 0.f, 0.f), 0.08f });
	Lamps.push_back({ 2, Fvector(1.f, 0.f, 0.f), 0.08f });
	Lamps[0].Shift.set(0.1f, 0.f, 0.f);
	Lamps[1].Shift.set(0.2f, 0.f, 0.f);
	if (NewBrokenLight(Lamps, { 0, 0 }) != &Lamps[1] || NewBrokenLight(Lamps, { 1, 1 }) ||
		NewBrokenLight(Lamps, { 0, 1 }) != &Lamps[0])
	{
		return false;
	}
	Lamps[1].Shift.set(0.f, 0.f, 0.f);
	if (NewBrokenLight(Lamps, { 1, 1 }))
	{
		return false;
	}
	Lamps[1].Shift.set(0.f, 0.08f, 0.f);
	if (NewBrokenLight(Lamps, { 1, 0 }) != &Lamps[1])
	{
		return false;
	}
	// Several panes share one event. An old failure must stay hidden
	// without drowning out a smaller, newly broken pane.
	IKinematics::BodyDentGlassBreak Glass;
	const Fvector GlassPoint(0.f, 1.f, 2.f);
	const Fvector LimitShift(0.f, 0.f, -0.04f);
	const float GlassLimitSquared = 0.04f * 0.04f;
	if (Glass.CheckPoint(GlassPoint, 1, LimitShift, 0.f, false) ||
		Glass.CheckPoint(GlassPoint, 1, Fvector(0.f, 0.039f, 0.f), GlassLimitSquared, false) ||
		!Glass.CheckPoint(GlassPoint, 1, Fvector(0.f, 0.2f, 0.f), GlassLimitSquared, true) ||
		Glass.DisplacementSquared != 0.f || !Glass.CheckPoint(GlassPoint, 2, LimitShift, GlassLimitSquared, false) ||
		Glass.Bone != 2 || !Glass.Position.similar(Fvector(0.f, 1.f, 1.96f)))
	{
		return false;
	}
	if (!Glass.CheckPoint(GlassPoint, 3, Fvector(0.06f, 0.f, 0.f), GlassLimitSquared, false) ||
		!Glass.CheckPoint(GlassPoint, 4, LimitShift, GlassLimitSquared, false) || Glass.Bone != 3)
	{
		return false;
	}
	// A crushed hinge must follow its mount for every opening angle.
	// Use a moving cab and an anchor away from the origin to catch mistakes
	// involving world translation, rotation order and double displacement.
	IKinematics::BodyDentHinge Hinge{ 2, 1, Fvector(0.8f, 1.1f, 0.6f), Fvector(-0.09f, 0.04f, 0.13f) };
	Fmatrix Mount;
	Mount.rotateZ(0.32f);
	Mount.c.set(0.4f, -0.3f, 1.f);
	if (!fis_zero(Hinge.Correction(Mount, Mount).square_magnitude()))
	{
		return false;
	}
	for (float Angle : { -1.3f, 0.4f, 1.57f })
	{
		Fmatrix Rotation, Leaf;
		Rotation.rotateY(Angle);
		Fvector RotatedAnchor;
		Rotation.transform_dir(RotatedAnchor, Hinge.Anchor);
		Rotation.c.sub(Hinge.Anchor, RotatedAnchor);
		Leaf.mul_43(Mount, Rotation);
		Fvector Deformed, Expected, Actual;
		Deformed.add(Hinge.Anchor, Hinge.Shift);
		Mount.transform_tiny(Expected, Deformed);
		Leaf.transform_tiny(Actual, Deformed);
		Actual.add(Hinge.Correction(Mount, Leaf));
		if (!Actual.similar(Expected, 0.00001f))
		{
			return false;
		}
	}
	// Wheel motion is evaluated in bind space. Neither a vertical hit nor
	// chassis roll may change world height, including after a partial repair.
	const Fvector Up(0.f, 1.f, 0.f);
	const Fvector RolledUp(0.6f, 0.8f, 0.f);
	const Fvector DentShift(0.2f, -0.5f, -0.1f);
	const Fvector Horizontal = IKinematics::BodyDentWheel::HorizontalShift(DentShift, Up);
	const Fvector Rolled = IKinematics::BodyDentWheel::HorizontalShift(DentShift, RolledUp);
	Fvector Half;
	Half.mul(DentShift, 0.5f);
	if (!Horizontal.similar(Fvector(0.2f, 0.f, -0.1f)) || !fis_zero(Rolled.dotproduct(RolledUp)) ||
		!Rolled.similar(Fvector(0.128f, -0.096f, -0.1f)) ||
		!IKinematics::BodyDentWheel::HorizontalShift(Half, RolledUp).similar(Fvector(0.064f, -0.048f, -0.05f)) ||
		!fis_zero(IKinematics::BodyDentWheel::HorizontalShift(Up, RolledUp).square_magnitude()))
	{
		return false;
	}
	xr_vector<Dent> Dents;
	const Fvector Front(0.f, 0.8f, 2.f);
	const Fvector Inward(0.f, 0.f, -1.f);
	Add(Dents, Front, Inward, 0.25f, 0.f);
	if (!Dents.empty())
	{
		return false;
	}
	Add(Dents, Front, Inward, 0.25f, 1.f);
	if (Dents.size() != 1 || !Valid(Dents.front()))
	{
		return false;
	}
	const float Depth = Dents.front().Offset.magnitude();
	const u32 Seed = Dents.front().Seed;
	IKinematics::BodyDentSettings Extreme;
	Extreme.Randomness = 4.f;
	Extreme.Bulge = 0.5f;
	Extreme.Spread = 0.5f;
	Extreme.RadiusFactor = 0.1f;
	const float NarrowDepth = DepthLimit(1.f, Extreme);
	Extreme.Bulge = 2.f;
	Extreme.Spread = 2.f;
	const float PeakDepth = DepthLimit(1.f, Extreme);
	const float PatchDepth = DepthLimit(1.f, Extreme, true);
	Extreme.Randomness = IKinematics::BodyDentSettings::MaxRandomness;
	Extreme.Bulge = IKinematics::BodyDentSettings::MaxBulge;
	Extreme.Spread = IKinematics::BodyDentSettings::MaxSpread;
	if (!fsimilar(PatchDepth, DepthLimit(1.f, Extreme, true)))
	{
		return false;
	}
	if (!(PeakDepth > 0.f && PeakDepth < NarrowDepth && NarrowDepth < MaxDepthRatio * Extreme.RadiusFactor))
	{
		return false;
	}
	IKinematics::BodyDentSettings Settings;
	Settings.MaxOffset = 0.1f;
	xr_vector<Dent> Limited;
	Add(Limited, Front, Inward, 0.25f, 1.f, Settings);
	Add(Limited, Front, Inward, 0.25f, 1.f, Settings);
	if (Limited.size() != 1 || !fsimilar(Limited.front().Offset.magnitude(), Settings.MaxOffset))
	{
		return false;
	}
	Repair(Limited, 0.5f, 0.75f, 1.f);
	if (!fsimilar(Limited.front().Offset.magnitude(), 0.05f))
	{
		return false;
	}
	Settings.RadiusFactor = 0.5f;
	const Fvector Nearby(0.4f, 0.8f, 2.f);
	Add(Limited, Nearby, Inward, 0.25f, 1.f, Settings);
	if (Limited.size() != 2)
	{
		return false;
	}
	Settings.RadiusFactor = 1.f;
	Add(Limited, Front, Inward, 0.25f, 1.f, Settings);
	if (Limited.size() != 2 || !fsimilar(Limited.front().Offset.magnitude(), Settings.MaxOffset))
	{
		return false;
	}
	Add(Dents, Front, Inward, 0.25f, 1.f);
	if (Dents.size() != 1 || Seed == 0 || Dents.front().Seed != Seed || !fsimilar(Dents.front().Offset.magnitude(), 2.f * Depth))
	{
		return false;
	}
	Repair(Dents, 0.5f, 0.75f, 1.f);
	if (Dents.front().Seed != Seed || !fsimilar(Dents.front().Offset.magnitude(), Depth))
	{
		return false;
	}

	for (u8 Index = 1; Index <= Limit; ++Index)
	{
		Add(Dents, Fvector(float(Index), 0.8f, 2.f), Inward, 0.25f, 2.f);
	}
	if (Dents.size() != Limit || !fsimilar(Dents.front().Offset.magnitude(), 2.f * Depth))
	{
		return false;
	}
	// Opposite corners of the PAZ roof on a rotating vehicle. A late
	// stronger sample becomes the anchor without summing the impacts.
	ContactWindow Roof;
	Roof.VisualOnly = true;
	Roof.Size.set(2.7f, 3.1f, 7.8f);
	const Fvector Down(0.f, -1.f, 0.f);
	const Fvector Rear(-0.65f, 2.865f, -3.456f);
	const Fvector Nose(0.65f, 2.865f, 1.404f);
	Roof.Observe(Rear, Down, 5.f);
	Roof.Observe(Nose, Down, 10.f);
	Dent RoofDent;
	RoofDent.Center = Nose;
	RoofDent.Offset.mul(Down, 0.1f);
	RoofDent.Radius = 1.f;
	if (!Roof.Center.similar(Nose) || Roof.Count != 1 || !Roof.Extend(RoofDent, 1.f) ||
		!fsimilar(RoofDent.Span.Front, Nose.distance_to(Rear), EPS_L) ||
		!fsimilar(RoofDent.Span.FrontWeight, 0.5f) || !Valid(RoofDent))
	{
		return false;
	}
	Roof.Observe(Fvector(-3.f, 2.865f, 1.404f), Down, 20.f);
	if (!Roof.Center.similar(Nose) || !fsimilar(Roof.Power, 10.f))
	{
		return false;
	}
	ContactWindow Window;
	Window.Size.set(2.f, 3.f, 4.f);
	Window.Center = Dents.front().Center;
	Window.Inward = Inward;
	Window.Power = 10.f;
	Window.Bone = 5;
	Window.Position.set(-0.9f, 0.3f, 2.2f);
	// A static hit is attributed to the car but retains INVALID_OBJECT_ID
	// in the weapon slot. High object IDs must not alias their low 16 bits.
	for (const ALife::_OBJECT_ID Source : { ALife::INVALID_OBJECT_ID, ALife::_OBJECT_ID(42), ALife::_OBJECT_ID(0x1002a) })
	{
		Window.Source = Source;
		SHit Sent(Window.Power, Inward, nullptr, Window.Bone, Window.Position, 0.f, ALife::eHitTypeStrike, 0.f, false);
		Sent.PACKET_TYPE = GE_HIT;
		Sent.DestID = 7;
		Sent.whoID = Source == ALife::INVALID_OBJECT_ID ? Sent.DestID : Source;
		Sent.weaponID = Source;
		NET_Packet Packet;
		Sent.Write_Packet(Packet);
		SHit Event;
		Event.Read_Packet(Packet);
		if (Event.weaponID != Source || !Window.Matches(Event))
		{
			return false;
		}
		Event.weaponID = Source ^ 0x10000u;
		if (Window.Matches(Event))
		{
			return false;
		}
	}
	Fvector Upper, Lower;
	Upper.add(Window.Center, Fvector(0.f, 1.8f, 0.f));
	Lower.add(Window.Center, Fvector(0.f, -1.6f, 0.f));
	Window.Collect(Upper, Inward, 0.5f);
	Window.Collect(Upper, Fvector(1.f, 0.f, 0.f), 15.f);
	Window.Collect(Window.Center, Inward, 15.f);
	if (Window.Count != 0 || Window.Extend(Dents.front(), 1.f))
	{
		return false;
	}
	Fvector Cab;
	Cab.add(Upper, Fvector(0.f, 0.f, -0.5f));
	ContactWindow Slanted = Window;
	Slanted.Collect(Cab, Inward, 5.f);
	Dent TestDent = Dents.front();
	if (!Slanted.Extend(TestDent, 1.f))
	{
		return false;
	}
	Fvector EndPoint;
	EndPoint.mad(Slanted.Center, TestDent.Span.Axis, TestDent.Span.Front);
	if (!EndPoint.similar(Cab) || !fsimilar(TestDent.Span.FrontWeight, 0.5f))
	{
		return false;
	}
	Window.Collect(Upper, Inward, 5.f);
	Window.Collect(Upper, Inward, 2.f);
	Window.Collect(Lower, Inward, 15.f);
	const Fvector Before = Dents.front().Offset;
	if (Window.Count != 2 || !Window.Extend(Dents.front(), 1.f) || Window.Extend(Dents.front(), 1.f))
	{
		return false;
	}
	const auto& Span = Dents.front().Span;
	if (!Valid(Dents.front()) || !Dents.front().Offset.similar(Before) || !fsimilar(Span.Front, 1.8f) ||
		!fsimilar(Span.Back, 1.6f) || !fsimilar(Span.FrontWeight, 0.5f) || !fsimilar(Span.BackWeight, 1.f))
	{
		return false;
	}
	// A second impact must not drag either end of the old capsule.
	xr_vector<Dent> Merged{ Dents.front() };
	ContactWindow Later = Window;
	Later.VisualOnly = true;
	Later.Seed = 123;
	Later.Center.y += 0.2f;
	Later.Count = 0;
	Later.Collect(Upper, Inward, 5.f);
	Later.Collect(Lower, Inward, 10.f);
	if (!ApplyContact(Merged, Later, 40.f, 1.f, 1.f, {}) || Merged.size() != 1 ||
		!Merged.front().Center.similar(Window.Center) || !fsimilar(Merged.front().Span.Front, 1.8f) ||
		!fsimilar(Merged.front().Span.Back, 1.6f))
	{
		return false;
	}
	xr_vector<Dent> Preview, Final;
	if (!ApplyContact(Preview, Later, 40.f, 1.f, 1.f, {}) || Preview.front().Seed != Later.Seed)
	{
		return false;
	}
	Later.Collect(Fvector(Upper.x, Upper.y + 0.6f, Upper.z), Inward, 10.f);
	if (!ApplyContact(Final, Later, 40.f, 1.f, 1.f, {}) || Final.front().Seed != Preview.front().Seed ||
		Final.front().Span.Front <= Preview.front().Span.Front)
	{
		return false;
	}
	NET_Packet Packet;
	WriteDents(Packet, Dents);
	const auto Size = Packet.B.data.size();
	Packet.w_u32(0x12345678);
	Packet.w_u8(0);
	IReader Reader(Packet.B.data.data(), Packet.B.data.size());
	xr_vector<Dent> Loaded;
	ReadDents(Reader, Loaded, true);
	if (Loaded.size() != Limit || Reader.tell() != intptr_t(Size) ||
		!Loaded.front().Center.similar(Dents.front().Center) || !Loaded.front().Offset.similar(Dents.front().Offset) ||
		!Loaded.front().Span.Axis.similar(Span.Axis) || !fsimilar(Loaded.front().Span.Front, Span.Front) ||
		!fsimilar(Loaded.front().Span.Back, Span.Back) || !fsimilar(Loaded.front().Span.FrontWeight, Span.FrontWeight))
	{
		return false;
	}
	for (u8 Index = 0; Index < Limit; ++Index)
	{
		if (Loaded[Index].Seed != Dents[Index].Seed || (Index && Loaded[Index].Seed == Loaded[Index - 1].Seed))
		{
			return false;
		}
	}
	// The binder follows the final optional car field in both old and new saves.
	ReadDents(Reader, Loaded, true);
	if (Reader.elapsed() != 5 || Reader.r_u32() != 0x12345678)
	{
		return false;
	}
	NET_Packet Legacy;
	Legacy.w_u32(LegacyMagic);
	Legacy.w_u8(1);
	Legacy.w_vec3(Front);
	Legacy.w_vec3(Dents.front().Offset);
	Legacy.w_float(Dents.front().Radius);
	Legacy.w_u32(0x12345678);
	IReader OldReader(Legacy.B.data.data(), Legacy.B.data.size());
	xr_vector<Dent> OldDents;
	ReadDents(OldReader, OldDents, true);
	if (OldDents.size() != 1 || OldDents.front().Seed != 0 || OldReader.elapsed() != 4 || OldReader.r_u32() != 0x12345678)
	{
		return false;
	}
	NET_Packet LongPacket;
	xr_vector<Dent> LongDents;
	LongDents.push_back(RoofDent);
	WriteDents(LongPacket, LongDents);
	IReader LongReader(LongPacket.B.data.data(), LongPacket.B.data.size());
	LongDents.clear();
	ReadDents(LongReader, LongDents, true);
	if (LongDents.size() != 1 || !fsimilar(LongDents.front().Span.Front, RoofDent.Span.Front))
	{
		return false;
	}
	NET_Packet SeededPacket;
	SeededPacket.w_u32(SeedMagic);
	SeededPacket.w_u8(1);
	SeededPacket.w_vec3(Front);
	SeededPacket.w_vec3(Dents.front().Offset);
	SeededPacket.w_float(Dents.front().Radius);
	SeededPacket.w_u32(Seed);
	IReader SeededReader(SeededPacket.B.data.data(), SeededPacket.B.data.size());
	OldDents.clear();
	ReadDents(SeededReader, OldDents, true);
	if (OldDents.size() != 1 || OldDents.front().Seed != Seed || OldDents.front().Span.Front != 0.f || SeededReader.elapsed() != 0)
	{
		return false;
	}
	Repair(Loaded, 0.5f, 0.75f, 1.f);
	if (!fsimilar(Loaded.front().Span.Front, Span.Front) || !fsimilar(Loaded.front().Offset.magnitude(), Depth))
	{
		return false;
	}
	Repair(Loaded, 0.75f, 1.f, 1.f);
	IReader Disabled(Packet.B.data.data(), Size);
	ReadDents(Disabled, Loaded, false);
	IReader Truncated(Packet.B.data.data(), Size - 1);
	ReadDents(Truncated, Loaded, true);
	return Loaded.empty() && Disabled.elapsed() == 0 && Truncated.tell() == 0;
}
