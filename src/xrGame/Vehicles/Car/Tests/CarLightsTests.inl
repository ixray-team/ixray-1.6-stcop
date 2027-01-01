	bool ValidateForTest()
	{
		using Lamp = IKinematics::BodyDentLight;
		xr_vector<Lamp> Lights;
		const Fvector Front(0.f, 1.f, 3.f);
		const Fvector Tail(0.f, 1.f, -3.95f);
		const size_t Head = BindLamp(Lights, 0, 1, Front, 0.08f);
		Lights[Head].LocalOnly = true;
		const size_t Fill = BindLamp(Lights, 0, 1, Fvector(0.f, 1.f, 3.06f), 0.f);
		const size_t Rear = BindLamp(Lights, 0, 1, Tail, 0.08f);
		const size_t Brake = BindLamp(Lights, Lights.size(), 1, Fvector(0.f, 1.f, -3.9f), 0.f);
		const size_t Cabin = BindLamp(Lights, 0, 2, Front, 0.08f);
		if (Lights.size() != 4 || Head != Fill || Rear == Brake || Lights[Head].Limit != 0.08f)
		{
			return false;
		}

		Lights[Head].Shift.set(0.f, 0.f, -0.08f);
		Lights[Brake].Shift.set(0.25f, 0.f, 0.f);
		const Fvector Panel(0.f, 1.f, 2.f);
		if (!Lamp::Hidden(Lights, 1, Front) || Lamp::Hidden(Lights, 1, Tail) ||
			Lamp::Hidden(Lights, 1, Panel) || Lamp::Hidden(Lights, 2, Front) || Lights[Brake].Broken())
		{
			return false;
		}
		// A marker half a metre away follows the headlight only with the
		// larger radius. Protect the panel and geometry on other bones.
		const Fvector Marker(0.f, 0.5f, 3.f);
		const Fvector Gauges(0.f, 1.62f, 3.f);
		if (Lamp::Hidden(Lights, 1, Marker))
		{
			return false;
		}
		Lights[Head].Radius = 0.55f;
		if (!Lamp::Hidden(Lights, 1, Marker) || Lamp::Hidden(Lights, 1, Gauges) ||
			Lamp::Hidden(Lights, 2, Marker) || Lamp::Hidden(Lights, 1, Tail))
		{
			return false;
		}
		Lights[Head].Shift.mul(0.5f);
		Lights[Rear].Shift.set(0.09f, 0.f, 0.f);
		Lights[Cabin].Shift.set(0.f, 0.1f, 0.f);
		if (Lamp::Hidden(Lights, 1, Front) || !Lamp::Hidden(Lights, 1, Tail) ||
			Lamp::Hidden(Lights, 1, Lights[Brake].Center) || !Lamp::Hidden(Lights, 2, Panel))
		{
			return false;
		}

		// The right marker mesh can be skinned to the left lamp bone.
		// The similarly placed brake light has its own switch.
		Lights.clear();
		const size_t Left = BindLamp(Lights, 0, 3, Fvector(-1.f, 1.f, -2.f), 0.08f);
		const size_t Right = BindLamp(Lights, 0, 4, Fvector(1.f, 1.f, -2.f), 0.08f);
		const size_t Stop = BindLamp(Lights, 0, 5, Lights[Right].Center, 0.08f);
		Lights[Stop].Group = 1;
		Lights[Right].Shift.set(0.f, 0.f, 0.12f);
		if (!Lamp::Hidden(Lights, 3, Lights[Right].Center) || Lamp::Hidden(Lights, 3, Lights[Left].Center) ||
			Lamp::Hidden(Lights, 5, Lights[Stop].Center))
		{
			return false;
		}

		Fmatrix Skin;
		Skin.rotateY(PI * 0.5f);
		Skin.c = Tail;
		Fmatrix Pose = LocalPose(Fidentity, Front, Fvector(0.2f, 0.f, 0.f));
		const Fmatrix Original = Pose;
		ShiftPose(Pose, Skin, Fvector(0.f, 0.f, -0.04f));
		Fvector Expected;
		Expected.mad(Original.c, Skin.k, -0.04f);
		return Pose.c.similar(Expected) && Pose.k.similar(Original.k) && Pose.i.similar(Original.i);
	}
