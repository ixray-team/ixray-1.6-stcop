#include "StdAfx.h"
#include "Vehicles/Car/CarDriverHands.h"
#include "Actor.h"
#include "CameraRig.h"
#include "PlayerHudIK.h"
#include "CustomOutfit.h"
#include "player_hud.h"
#include "../Include/xrRender/Kinematics.h"
#include "../Include/xrRender/RenderVisual.h"
#include "../xrEngine/Render.h"
#include "../xrCore/xrAddons.h"

extern float rs_car_steer_factor;

namespace
{
	// Phase of a hand-release motion. It drives the finger grip, the active-hand
	// state and the regrip path. A sharp input must not snap the fingers or the
	// hand state, so the phase follows its target with a first-order lag. The
	// regrip path is built from the phase wheel transform, so this lag does not
	// move the grip points with the wheel.
	float SmoothHandReleasePhase(float Current, float Target, float Lag, float Dt)
	{
		if (Lag <= 0.f)
		{
			return Target;
		}

		const float Alpha = 1.f - expf(-Dt / Lag);
		float Phase = Current + (Target - Current) * Alpha;

		// The exponential approach never exactly reaches the target. Snap the
		// tail so the hand lands on the rim and the fingers can close.
		constexpr float SnapDistance = 0.01f;
		if (fabsf(Target - Phase) < SnapDistance)
		{
			Phase = Target;
		}

		return Phase;
	}

	// The passive hand can follow the rim for about half a turn. Past that it
	// takes a new grip, this far beyond the end of the first regrip.
	constexpr float SecondRegripDelay = 40.f * PI / 180.f;
	constexpr float SecondRegripHysteresis = 5.f * PI / 180.f;
	// The new grip starts on the far side of home and passes it near full lock.
	constexpr float SecondRegripLead = 25.f * PI / 180.f;
	constexpr float SecondRegripTime = 0.25f;

	// Legacy mode uses linear travel after the lower arc dead zone.
	float ElbowOutTravelScale(float HomeAngle, float Travel, float ElbowOutLowerDeadZone)
	{
		const float AbsTravel = fabsf(Travel);

		// The top direction of the authored grip is the same one the regrip
		// path uses to go over the wheel, so a hand moving that way is on the
		// upper arc even on a custom or tilted wheel.
		const float TopDirection = (angle_normalize_signed(PI * 0.5f - HomeAngle) >= 0.f) ? 1.f : -1.f;
		const float TravelDirection = (Travel > 0.f) ? 1.f : ((Travel < 0.f) ? -1.f : 0.f);
		if (TravelDirection == 0.f || TravelDirection == TopDirection)
		{
			return std::clamp(AbsTravel / PI, 0.f, 1.f);
		}

		return std::clamp((AbsTravel - ElbowOutLowerDeadZone) / (PI - ElbowOutLowerDeadZone), 0.f, 1.f);
	}

	// Finger bend keys accept the legacy single grip angle, the "grip, air"
	// pair, or the "grip, air, gear" triple. The gear angle is used by the
	// right hand on the gear lever; if it is omitted, the grip angle is used.
	// Negative values unbend the finger past the bind pose.
	void ReadDriverFingerAngles(const CInifile& Ini, const char* Section, const char* Key, float DefaultGrip, float& Grip, float& Air, float& Gear)
	{
		Grip = DefaultGrip;
		Air = 0.f;
		Gear = DefaultGrip;

		const char* Value = Ini.read_if_exists<str_c>(Section, Key, nullptr);
		if (Value == nullptr || Value[0] == '\0')
		{
			return;
		}

		float ParsedGrip = DefaultGrip;
		float ParsedAir = 0.f;
		float ParsedGear = DefaultGrip;
		const int Count = sscanf(Value, "%f , %f , %f", &ParsedGrip, &ParsedAir, &ParsedGear);
		if (Count >= 1)
		{
			Grip = ParsedGrip;
			Gear = ParsedGrip;
		}
		if (Count >= 2)
		{
			Air = ParsedAir;
		}
		if (Count >= 3)
		{
			Gear = ParsedGear;
		}
	}

	// Profile keys accept one value for all five finger groups or five
	// comma-separated values in thumb, index, middle, ring, pinky order.
	void ReadProfileFingerValues(const CInifile& Ini, const char* Section, const char* Key, float DefaultValue, float (&Out)[5])
	{
		for (float& Value : Out)
		{
			Value = DefaultValue;
		}

		const char* Value = Ini.read_if_exists<str_c>(Section, Key, nullptr);
		if (Value == nullptr || Value[0] == '\0')
		{
			return;
		}

		float Parsed[5] = {DefaultValue, DefaultValue, DefaultValue, DefaultValue, DefaultValue};
		const int Count = sscanf(Value, "%f , %f , %f , %f , %f", &Parsed[0], &Parsed[1], &Parsed[2], &Parsed[3], &Parsed[4]);
		if (Count <= 0)
		{
			return;
		}

		if (Count == 1)
		{
			for (float& Item : Out)
			{
				Item = Parsed[0];
			}
			return;
		}

		for (int Index = 0; Index < 5 && Index < Count; ++Index)
		{
			Out[Index] = Parsed[Index];
		}
	}

	bool EqualsNoCase(const char* Left, const char* Right)
	{
		if (Left == nullptr || Right == nullptr)
		{
			return false;
		}

		while (*Left != '\0' && *Right != '\0')
		{
			if (tolower((u8)*Left) != tolower((u8)*Right))
			{
				return false;
			}
			++Left;
			++Right;
		}

		return *Left == '\0' && *Right == '\0';
	}

	bool StartsWithNoCase(const char* Text, const char* Prefix)
	{
		if (Text == nullptr || Prefix == nullptr)
		{
			return false;
		}

		while (*Prefix != '\0')
		{
			if (*Text == '\0' || tolower((u8)*Text) != tolower((u8)*Prefix))
			{
				return false;
			}
			++Text;
			++Prefix;
		}

		return true;
	}

	xr_string TrimSelector(const char* Text)
	{
		return Text != nullptr ? xr_string(Text).Trim() : xr_string();
	}

	// Selector values may list several alternatives separated by commas, for
	// example several addons that provide hand models with the same skeleton.
	bool SelectorListContainsNoCase(const xr_string& List, const char* Value)
	{
		if (Value == nullptr || Value[0] == '\0')
		{
			return false;
		}

		const char* Begin = List.c_str();
		while (*Begin != '\0')
		{
			while (*Begin == ' ' || *Begin == '\t' || *Begin == ',')
			{
				++Begin;
			}

			const char* End = Begin;
			while (*End != '\0' && *End != ',')
			{
				++End;
			}

			const char* TrimEnd = End;
			while (TrimEnd > Begin && (TrimEnd[-1] == ' ' || TrimEnd[-1] == '\t'))
			{
				--TrimEnd;
			}

			if (TrimEnd > Begin)
			{
				xr_string Item;
				for (const char* It = Begin; It != TrimEnd; ++It)
				{
					Item.push_back(*It);
				}
				if (EqualsNoCase(Item.c_str(), Value))
				{
					return true;
				}
			}

			Begin = End;
		}

		return false;
	}

	bool HasSelectorListItem(const xr_string& List)
	{
		for (const char Character : List)
		{
			if (Character != ' ' && Character != '\t' && Character != ',')
			{
				return true;
			}
		}

		return false;
	}

	bool IsSkeletonSignatureText(const xr_string& Value)
	{
		if (Value.size() != 16)
		{
			return false;
		}

		for (const char Character : Value)
		{
			if (!isxdigit((u8)Character))
			{
				return false;
			}
		}

		return true;
	}

	// Visual selectors are model paths relative to the meshes root. Compare
	// them case-insensitively, with either slash direction and with or without
	// the .ogf extension.
	void NormalizeVisualPath(xr_string& Out, const char* Path)
	{
		Out.clear();
		if (Path == nullptr)
		{
			return;
		}

		const xr_string Trimmed = TrimSelector(Path);
		bool LastSeparator = true;
		for (const char Character : Trimmed)
		{
			char Lower = char(tolower((u8)Character));
			if (Lower == '/')
			{
				Lower = '\\';
			}
			if (Lower == '\\')
			{
				if (!LastSeparator)
				{
					Out.push_back(Lower);
				}
				LastSeparator = true;
				continue;
			}

			LastSeparator = false;
			Out.push_back(Lower);
		}

		if (Out.size() > 4 && Out.compare(Out.size() - 4, 4, ".ogf") == 0)
		{
			Out.resize(Out.size() - 4);
		}
	}

	void LowerTrimmed(string128& Out, const char* In)
	{
		Out[0] = '\0';
		if (In == nullptr)
		{
			return;
		}

		while (*In == ' ' || *In == '\t')
		{
			++In;
		}

		size_t Length = strlen(In);
		while (Length > 0 && (In[Length - 1] == ' ' || In[Length - 1] == '\t'))
		{
			--Length;
		}

		const size_t Limit = std::min<size_t>(Length, sizeof(string128) - 1);
		for (size_t Index = 0; Index < Limit; ++Index)
		{
			Out[Index] = char(tolower((u8)In[Index]));
		}
		Out[Limit] = '\0';
	}

	void FormatSkeletonSignature(u64 Signature, string128& Out)
	{
		xr_sprintf(Out, "%016llx", (unsigned long long)Signature);
	}

	// A hand target is a rigid transform, so the gear transition interpolates
	// its position and orientation separately. The slerp keeps the wrist from
	// rolling through an arbitrary intermediate rotation.
	void BlendHandTargets(const Fmatrix& From, const Fmatrix& To, float T, Fmatrix& Result)
	{
		if (T <= 0.f)
		{
			Result = From;
			return;
		}
		if (T >= 1.f)
		{
			Result = To;
			return;
		}

		Fquaternion FromRotation;
		Fquaternion ToRotation;
		Fquaternion BlendRotation;
		FromRotation.set(From);
		ToRotation.set(To);
		BlendRotation.slerp(FromRotation, ToRotation, T);

		Result.rotation(BlendRotation);
		Result.c.lerp(From.c, To.c, T);
	}

	void StretchArmSegment(IKinematics* Model, u16 StartBone, u16 EndBone, float ExtraRatio)
	{
		const Fvector Start = Model->LL_GetTransform(StartBone).c;
		Fvector Segment;
		Segment.sub(Model->LL_GetTransform(EndBone).c, Start);
		const Fvector Axis = Fvector().normalize_safe(Segment);
		const Fvector Gain = Fvector().mul(Axis, ExtraRatio);

		// Extend the sleeve and its twist bones along the segment, about its start.
		// The next joint and its children inherit the tip displacement, not the scale.
		Fmatrix Stretch = Fidentity;
		Stretch.i.mad(Gain, Axis.x);
		Stretch.j.mad(Gain, Axis.y);
		Stretch.k.mad(Gain, Axis.z);
		Stretch.c.mul(Gain, -Axis.dotproduct(Start));
		PlayerHudIK::TransformBone(Model, StartBone, Stretch, EndBone);

		Fmatrix Shift;
		Shift.translate(Segment.mul(ExtraRatio));
		PlayerHudIK::TransformBone(Model, EndBone, Shift);
	}

	// Fmatrix::mul_43(Left, Right) stores Right * Left in row-vector order.
	Fmatrix MultiplyRow(const Fmatrix& A, const Fmatrix& B)
	{
		Fmatrix Result;
		Result.mul_43(B, A);
		return Result;
	}

	Fmatrix MakeBasisRotation(const Fvector& I, const Fvector& J, const Fvector& K)
	{
		Fmatrix Result = Fidentity;
		Result.i.set(I);
		Result.j.set(J);
		Result.k.set(K);
		return Result;
	}

	// Stock wpn_hand_01 bind rotations of l_hand/r_hand in model space.
	Fmatrix StockHandBindRotation(bool Left)
	{
		if (Left)
		{
			return MakeBasisRotation(
				Fvector().set(0.5073802899f, -0.0326884327f, -0.8611020310f),
				Fvector().set(0.8467865084f, 0.2041563875f, 0.4911952551f),
				Fvector().set(0.1597430768f, -0.9783923731f, 0.1312650509f));
		}
		return MakeBasisRotation(
			Fvector().set(-0.5073803065f, -0.0326886520f, -0.8611020129f),
			Fvector().set(0.1597429156f, 0.9783923780f, -0.1312652111f),
			Fvector().set(0.8467865289f, -0.2041563292f, -0.4911952440f));
	}

	// Stock wpn_hand_01 anatomical frame in model space: rows are the distal
	// (wrist to the finger roots), radial (index to pinky) and palm normal axes.
	Fmatrix StockHandAnatomyFrame(bool Left)
	{
		if (Left)
		{
			return MakeBasisRotation(
				Fvector().set(-0.4629165605f, -0.1147532372f, 0.8789425195f),
				Fvector().set(-0.2029968426f, 0.9789563683f, 0.0208976261f),
				Fvector().set(-0.8628444471f, -0.1687486991f, -0.4764696597f));
		}
		return MakeBasisRotation(
			Fvector().set(0.4629106132f, -0.1147542836f, 0.8789455151f),
			Fvector().set(0.2029946451f, 0.9789567456f, 0.0209013006f),
			Fvector().set(-0.8628481548f, 0.1687457991f, 0.4764639725f));
	}

	// Distance from the stock l_hand/r_hand wrist to the mean of the four
	// bip01_*_finger1..4 roots in the wpn_hand_01 bind pose.
	float StockHandAnchorLength(bool Left)
	{
		return Left ? 0.0658979509f : 0.0658978272f;
	}

	// Build the same anatomical frame from the alternative model's bind pose.
	// The result is expressed in model space and does not depend on bone local
	// axes, so it can be compared directly with the stock reference frame.
	// OutAnchorLocal is the wrist-to-finger-root vector in the hand bone's
	// local axes; its magnitude is the anchor length in model units.
	bool BuildHandAnatomyFrame(IKinematics* Model, const xr_vector<Fmatrix>& Bind, u16 HandBone, const char* Finger1, const char* Finger2, const char* Finger3, const char* Finger4, Fmatrix& OutFrame, Fvector& OutAnchorLocal)
	{
		if (Model == nullptr || HandBone == BI_NONE || HandBone >= Bind.size())
		{
			return false;
		}

		const char* Names[4] = {Finger1, Finger2, Finger3, Finger4};
		u16 FingerBones[4];
		for (u8 Index = 0; Index < 4; ++Index)
		{
			FingerBones[Index] = Model->LL_BoneID(Names[Index]);
			if (FingerBones[Index] == BI_NONE || FingerBones[Index] >= Bind.size())
			{
				return false;
			}
		}

		const Fvector Wrist = Bind[HandBone].c;
		const Fvector IndexRoot = Bind[FingerBones[0]].c;
		const Fvector PinkyRoot = Bind[FingerBones[3]].c;
		Fvector Average = IndexRoot;
		Average.add(Bind[FingerBones[1]].c);
		Average.add(Bind[FingerBones[2]].c);
		Average.add(PinkyRoot);
		Average.mul(0.25f);

		Fvector Anchor;
		Anchor.sub(Average, Wrist);
		const float AnchorLength = Anchor.magnitude();
		if (AnchorLength <= EPS_L)
		{
			return false;
		}
		Fvector Distal = Anchor;
		Distal.mul(1.f / AnchorLength);

		Fvector Across;
		Across.sub(IndexRoot, PinkyRoot);
		Across.mad(Distal, -Across.dotproduct(Distal));
		if (Across.magnitude() <= EPS_L)
		{
			return false;
		}
		Across.normalize();

		Fvector Normal;
		Normal.crossproduct(Distal, Across);
		if (Normal.magnitude() <= EPS_L)
		{
			return false;
		}
		Normal.normalize();

		OutFrame = MakeBasisRotation(Distal, Across, Normal);

		Fmatrix HandRotation = Bind[HandBone];
		HandRotation.c.set(0.f, 0.f, 0.f);
		Fmatrix HandRotationInverse;
		HandRotationInverse.invert(HandRotation);
		HandRotationInverse.transform_dir(OutAnchorLocal, Anchor);
		return OutAnchorLocal.magnitude() > EPS_L;
	}
}

CCarDriverHands::CCarDriverHands()
{
	ResetStates();
}

CCarDriverHands::~CCarDriverHands()
{
	Destroy();
}

shared_str CCarDriverHands::ResolveSection(CActor* Actor)
{
	if (pSettings == nullptr)
	{
		return shared_str();
	}

	// The car asks for the section every frame while the first-person driver
	// is in the seat. The answer depends only on the outfit's HUD section and
	// on the player HUD section, both of which change on a loadout swap, so
	// keep the last answer and skip the ini lookups while they stay the same.
	static CInifile* CachedIni = nullptr;
	static shared_str CachedOutfitSection;
	static shared_str CachedHudSection;
	static shared_str CachedSection;

	CCustomOutfit* Outfit = Actor != nullptr ? Actor->GetOutfit() : nullptr;
	const shared_str OutfitSection = Outfit != nullptr ? Outfit->OutfitDesc().PlayerHudSection : shared_str();
	const shared_str HudSection = g_player_hud != nullptr ? g_player_hud->section_name() : shared_str();

	if (CachedIni == pSettings && CachedOutfitSection == OutfitSection && CachedHudSection == HudSection)
	{
		return CachedSection;
	}

	CachedIni = pSettings;
	CachedOutfitSection = OutfitSection;
	CachedHudSection = HudSection;
	CachedSection = shared_str();

	if (OutfitSection.size() != 0 && pSettings->line_exist(OutfitSection, "visual"))
	{
		CachedSection = OutfitSection;
		return CachedSection;
	}

	if (HudSection.size() != 0 && pSettings->line_exist(HudSection, "visual"))
	{
		CachedSection = HudSection;
		return CachedSection;
	}

	const char* DefaultSection = pSettings->read_if_exists<str_c>("actor", "player_hud_default", "actor_hud");
	if (DefaultSection != nullptr && pSettings->line_exist(DefaultSection, "visual"))
	{
		CachedSection = shared_str(DefaultSection);
	}

	return CachedSection;
}

void CCarDriverHands::Load(const SLoadParams& Params, const shared_str& HandsSection)
{
	Destroy();
	SourceSectionName = HandsSection;

	if (g_dedicated_server || pSettings == nullptr)
	{
		return;
	}

	const char* Section = Params.CarSection;
	if (Section == nullptr || !pSettings->section_exist(Section))
	{
		return;
	}

	if (!pSettings->read_if_exists<bool>(Section, "driver_hands", false))
	{
		return;
	}

	IKinematics* CarKinematics = Params.CarKinematics;
	if (CarKinematics == nullptr)
	{
		return;
	}

	const char* BoneName = pSettings->read_if_exists<str_c>(Section, "driver_hands_steer_bone", "");
	if (BoneName == nullptr || BoneName[0] == '\0')
	{
		BoneName = pSettings->read_if_exists<str_c>(Section, "driver_hands_bone", "stearing_wheel");
	}
	u16 WheelBone = BoneName != nullptr ? CarKinematics->LL_BoneID(BoneName) : BI_NONE;
	if (WheelBone == BI_NONE || WheelBone >= CarKinematics->LL_BoneCount())
	{
		WheelBone = Params.DefaultSteerBone;
	}
	if (WheelBone == BI_NONE || WheelBone >= CarKinematics->LL_BoneCount())
	{
		return;
	}

	// The wheel bone callback rotates the visual wheel by the steer angle times
	// the per-bone factor. The hand-over-hand target must use exactly the same
	// value, otherwise the grips drift against the visible rim. Key the factor
	// by the resolved bone, not by the configured name: a name that is missing
	// from the model falls back to the car's default steer bone above, and that
	// bone is the one whose callback actually applies the factor.
	SteerFactored = false;
	SteerFactor = 1.f;
	if (CInifile* CarIni = CarKinematics->LL_UserData())
	{
		const char* FactorBone = CarKinematics->LL_BoneName_dbg(WheelBone);
		if (FactorBone != nullptr)
		{
			string128 FactorKey;
			xr_sprintf(FactorKey, "%s_factor", FactorBone);
			if (CarIni->line_exist("car_definition", FactorKey))
			{
				SteerFactor = CarIni->r_float("car_definition", FactorKey);
				SteerFactored = true;
			}
		}
	}

	const char* VisualName = nullptr;
	if (HandsSection.size() != 0)
	{
		VisualName = pSettings->read_if_exists<str_c>(HandsSection, "visual", nullptr);
	}
	if (VisualName == nullptr || VisualName[0] == '\0')
	{
		VisualName = pSettings->read_if_exists<str_c>(Section, "driver_hands_visual", "dynamics\\weapons\\wpn_hand\\wpn_hand_01");
	}
	if (VisualName == nullptr || VisualName[0] == '\0')
	{
		return;
	}

	string_path VisualFile;
	xr_strconcat(VisualFile, VisualName, strext(VisualName) ? "" : ".ogf");
	if (!FS.exist(_game_meshes_, VisualFile))
	{
		Msg("! [%s] driver hands visual not found: %s", Section, VisualName);
		return;
	}

	IRenderVisual* NewVisual = ::Render->model_Create(VisualName);
	IKinematics* HandsKinematics = NewVisual != nullptr ? NewVisual->dcast_PKinematics() : nullptr;
	if (HandsKinematics == nullptr)
	{
		if (NewVisual != nullptr)
		{
			::Render->model_Delete(NewVisual);
		}
		return;
	}

	Visual = NewVisual;
	Kinematics = HandsKinematics;
	SteerBone = WheelBone;

	LeftClavicle = HandsKinematics->LL_BoneID("l_clavicle");
	RightClavicle = HandsKinematics->LL_BoneID("r_clavicle");
	LeftIK[0] = HandsKinematics->LL_BoneID("l_upperarm");
	LeftIK[1] = HandsKinematics->LL_BoneID("l_forearm");
	LeftIK[2] = HandsKinematics->LL_BoneID("l_hand");
	RightIK[0] = HandsKinematics->LL_BoneID("r_upperarm");
	RightIK[1] = HandsKinematics->LL_BoneID("r_forearm");
	RightIK[2] = HandsKinematics->LL_BoneID("r_hand");
	IKReady =
		LeftIK[0] != BI_NONE && LeftIK[1] != BI_NONE && LeftIK[2] != BI_NONE &&
		RightIK[0] != BI_NONE && RightIK[1] != BI_NONE && RightIK[2] != BI_NONE;

	if (!IKReady)
	{
		Msg("! [%s] driver hands: IK arm bones not found", Section);
		Destroy();
		return;
	}

	HandsKinematics->CalculateBones_Invalidate();
	HandsKinematics->CalculateBones(TRUE);
	HandsKinematics->LL_GetBindTransform(BindPose);
	if (BindPose.size() != HandsKinematics->LL_BoneCount())
	{
		Msg("! [%s] driver hands: invalid bind pose", Section);
		Destroy();
		return;
	}
	BindShoulderWidth = fabsf(BindPose[RightIK[0]].c.x - BindPose[LeftIK[0]].c.x);

	BindRenderPose.resize(BindPose.size());
	for (u16 Bone = 0; Bone < BindPose.size(); ++Bone)
	{
		BindRenderPose[Bone].mul_43(BindPose[Bone], HandsKinematics->LL_GetData(Bone).m2b_transform);
	}

	// The profile is selected from the loaded bind skeleton and the addon that
	// owns the model, then applied on top of the car's driver_hands_* section.
	SkeletonSignature = ComputeSkeletonSignature();
	SelectProfile(Section, VisualFile);
	ReadConfig(Section);

	GearBone = BI_NONE;
	if (GearBoneName.size() != 0)
	{
		GearBone = CarKinematics->LL_BoneID(GearBoneName.c_str());
		if (GearBone == BI_NONE || GearBone >= CarKinematics->LL_BoneCount())
		{
			// The default bone name is inherited by every car, including models
			// without a gear lever. Only report explicitly configured names.
			if (GearDebug || xr_strcmp(GearBoneName.c_str(), "gear") != 0)
			{
				Msg("! [%s] driver hands: gear bone not found: %s", Section, GearBoneName.c_str());
			}
			GearBone = BI_NONE;
		}
	}

	SetupFingers();
	BuildAnatomicalCalibration(Section);

	LeftHandOffset.identity();
	RightHandOffset.identity();
	Ready = false;
	IKInitialized = false;
	CarBonesFrame = u32(-1);
	Xform.identity();
	ResetStates();

	BuildFingerAxes();

	Msg("* [%s] driver hands: %s (hud %s, ik %s/%s/%s, %s/%s/%s)", Section, VisualName, HandsSection.size() != 0 ? HandsSection.c_str() : "-", HandsKinematics->LL_BoneName_dbg(LeftIK[0]), HandsKinematics->LL_BoneName_dbg(LeftIK[1]), HandsKinematics->LL_BoneName_dbg(LeftIK[2]), HandsKinematics->LL_BoneName_dbg(RightIK[0]), HandsKinematics->LL_BoneName_dbg(RightIK[1]), HandsKinematics->LL_BoneName_dbg(RightIK[2]));

	if (RegripDebug)
	{
		Msg("* [%s] driver hands regrip: enabled=%d trigger=%.1f end=%.1f travel=%.1f lag=%.2f lift=%.2f over=%.2f twist=%.1f start=%.1f upperarm=%.2f limit=%.1f forearm=%.2f elbow_out=%.2f wheel_factor=%.2f%s",
			Section,
			RegripEnabled ? 1 : 0,
			RegripTrigger,
			RegripEnd,
			RegripTravel,
			RegripLag,
			RegripLift,
			RegripOverRadial,
			SteerTwist,
			SteerTwistStart,
			UpperArmTwistShare,
			rad2deg(UpperArmTwistLimit),
			ForearmTwistShare,
			ElbowOut,
			SteerFactor,
			SteerFactored ? "" : " (unfactored)");
		Msg("* [%s] driver hands fingers: thumb=%.1f/%.1f/%.1f index=%.1f/%.1f/%.1f middle=%.1f/%.1f/%.1f ring=%.1f/%.1f/%.1f pinky=%.1f/%.1f/%.1f speed=%.1f",
			Section,
			FingerAngles[0], FingerAirAngles[0], FingerGearAngles[0],
			FingerAngles[1], FingerAirAngles[1], FingerGearAngles[1],
			FingerAngles[2], FingerAirAngles[2], FingerGearAngles[2],
			FingerAngles[3], FingerAirAngles[3], FingerGearAngles[3],
			FingerAngles[4], FingerAirAngles[4], FingerGearAngles[4],
			FingerSpeed);
	}

	if (GearDebug)
	{
		if (GearBone != BI_NONE)
		{
			Msg("* [%s] driver hands gear: bone=%s hand=%s auto=%d offset=(%.3f, %.3f, %.3f) wrist=(%.1f, %.1f, %.1f) speed=%.2f path=(%.3f, %.3f, %.3f) hold=%.2f gear_pos_add=(%.4f, %.4f, %.4f)",
				Section,
				GearBoneName.c_str(),
				GearLeftHand ? "left" : "right",
				GearAuto ? 1 : 0,
				GearOffset.x, GearOffset.y, GearOffset.z,
				GearRotation.x, GearRotation.y, GearRotation.z,
				GearSpeed,
				GearPath.x, GearPath.y, GearPath.z,
				GearHoldExtra,
				Profile.GearPositionAdd.x, Profile.GearPositionAdd.y, Profile.GearPositionAdd.z);
		}
		else
		{
			Msg("* [%s] driver hands gear: disabled", Section);
		}
	}
}

u64 CCarDriverHands::ComputeSkeletonSignature() const
{
	// FNV-1a over the bind skeleton: bone names, bind orientations and bind
	// positions, quantized to 0.1 mm / 0.0001 to ignore last-bit noise from
	// re-exporting the same model. The signature is logged on every load so a
	// modder can pin a profile to an exact skeleton.
	u64 Hash = 14695981039346656037ull;
	const auto Mix = [&Hash](u64 Value)
	{
		Hash ^= Value;
		Hash *= 1099511628211ull;
	};
	const auto MixFloat = [&Mix](float Value, float Precision)
	{
		const float Scaled = Value * Precision;
		const s64 Quantized = s64(Scaled >= 0.f ? Scaled + 0.5f : Scaled - 0.5f);
		Mix(u64(Quantized));
	};

	if (Kinematics == nullptr)
	{
		return Hash;
	}

	const u16 BoneCount = Kinematics->LL_BoneCount();
	Mix(BoneCount);
	for (u16 Bone = 0; Bone < BoneCount && Bone < BindPose.size(); ++Bone)
	{
		Mix(0x100000001b3ull);
		if (const char* Name = Kinematics->LL_BoneName_dbg(Bone))
		{
			for (const char* P = Name; *P != '\0'; ++P)
			{
				Mix(u64(tolower((u8)*P)));
			}
		}
		Mix(0xffull);

		const Fmatrix& Matrix = BindPose[Bone];
		for (int Row = 0; Row < 3; ++Row)
		{
			for (int Column = 0; Column < 3; ++Column)
			{
				MixFloat(Matrix.m[Row][Column], 10000.f);
			}
		}
		MixFloat(Matrix.c.x, 10000.f);
		MixFloat(Matrix.c.y, 10000.f);
		MixFloat(Matrix.c.z, 10000.f);
	}

	return Hash;
}

bool CCarDriverHands::ReadProfileSelectors(const char* Section, SProfileSelectors& Out, bool Validate) const
{
	Out = SProfileSelectors{};
	if (pSettings == nullptr || Section == nullptr || !pSettings->section_exist(Section))
	{
		return false;
	}

	const auto ReadSelector = [this, Section, Validate](const char* Key, xr_string& Result)
	{
		Result.clear();
		if (!pSettings->line_exist(Section, Key))
		{
			return false;
		}

		const char* Raw = pSettings->read_if_exists<str_c>(Section, Key, "");
		Result = TrimSelector(Raw);
		if (Result.empty())
		{
			if (Validate)
			{
				Msg("! [%s] driver hands profile: %s is empty, ignored", Section, Key);
			}
			return false;
		}

		return true;
	};

	if (ReadSelector("skeleton", Out.Skeleton) && !IsSkeletonSignatureText(Out.Skeleton))
	{
		if (Validate)
		{
			Msg("! [%s] driver hands profile: skeleton '%s' must be 16 hex digits, ignored", Section, Out.Skeleton.c_str());
		}
		Out.Skeleton.clear();
	}

	if (ReadSelector("visual", Out.Visual))
	{
		xr_string Normalized;
		NormalizeVisualPath(Normalized, Out.Visual.c_str());
		if (Normalized.empty())
		{
			if (Validate)
			{
				Msg("! [%s] driver hands profile: visual '%s' is invalid, ignored", Section, Out.Visual.c_str());
			}
			Out.Visual.clear();
		}
		else
		{
			Out.Visual = Normalized;
		}
	}

	if (ReadSelector("addon", Out.Addon) && !HasSelectorListItem(Out.Addon))
	{
		if (Validate)
		{
			Msg("! [%s] driver hands profile: addon '%s' has no valid addon names, ignored", Section, Out.Addon.c_str());
		}
		Out.Addon.clear();
	}

	if (Validate && Out.Skeleton.empty() && Out.Visual.empty() && Out.Addon.empty())
	{
		Msg("! [%s] driver hands profile: no valid selectors (skeleton, visual or addon); only explicit selection can use it", Section);
	}

	return true;
}

bool CCarDriverHands::ReadProfileValues(const char* Section, SHandProfile& Out, bool ValidateSelectors) const
{
	if (pSettings == nullptr || Section == nullptr || !pSettings->section_exist(Section))
	{
		return false;
	}

	Out = SHandProfile{};
	Out.Active = true;
	Out.Section = shared_str(Section);

	const char* Prefix = "driver_hands_profile_";
	const char* Id = StartsWithNoCase(Section, Prefix) ? Section + strlen(Prefix) : Section;
	Out.Id = shared_str(Id);

	SProfileSelectors Selectors;
	ReadProfileSelectors(Section, Selectors, ValidateSelectors);
	Out.Skeleton = shared_str(Selectors.Skeleton.c_str());
	Out.Visual = shared_str(Selectors.Visual.c_str());
	Out.Addon = shared_str(Selectors.Addon.c_str());

	Out.ScaleFactor = std::clamp(pSettings->read_if_exists<float>(Section, "scale_factor", 1.f), 0.05f, 20.f);
	Out.PositionOffset = pSettings->read_if_exists<Fvector3>(Section, "position_offset", Fvector().set(0.f, 0.f, 0.f));

	Out.RotationOffsetEnabled = pSettings->line_exist(Section, "rotation_offset");
	if (Out.RotationOffsetEnabled)
	{
		Out.RotationOffset = pSettings->read_if_exists<Fvector3>(Section, "rotation_offset", Fvector().set(0.f, 0.f, 0.f));
	}

	Out.AnatomicalCalibration = pSettings->read_if_exists<bool>(Section, "anatomical_calibration", false);

	Out.LeftHandAnatomyRotationEnabled = pSettings->line_exist(Section, "left_hand_anatomy_rotation");
	if (Out.LeftHandAnatomyRotationEnabled)
	{
		Out.LeftHandAnatomyRotation = pSettings->read_if_exists<Fvector3>(Section, "left_hand_anatomy_rotation", Fvector().set(0.f, 0.f, 0.f));
	}

	Out.RightHandAnatomyRotationEnabled = pSettings->line_exist(Section, "right_hand_anatomy_rotation");
	if (Out.RightHandAnatomyRotationEnabled)
	{
		Out.RightHandAnatomyRotation = pSettings->read_if_exists<Fvector3>(Section, "right_hand_anatomy_rotation", Fvector().set(0.f, 0.f, 0.f));
	}

	Out.AnatomicalPositionCalibration = pSettings->read_if_exists<bool>(Section, "anatomical_position_calibration", false);

	Out.LeftHandAnatomyPositionEnabled = pSettings->line_exist(Section, "left_hand_anatomy_position");
	if (Out.LeftHandAnatomyPositionEnabled)
	{
		Out.LeftHandAnatomyPosition = pSettings->read_if_exists<Fvector3>(Section, "left_hand_anatomy_position", Fvector().set(0.f, 0.f, 0.f));
	}

	Out.RightHandAnatomyPositionEnabled = pSettings->line_exist(Section, "right_hand_anatomy_position");
	if (Out.RightHandAnatomyPositionEnabled)
	{
		Out.RightHandAnatomyPosition = pSettings->read_if_exists<Fvector3>(Section, "right_hand_anatomy_position", Fvector().set(0.f, 0.f, 0.f));
	}

	Out.LeftHandRotationAddEnabled = pSettings->line_exist(Section, "left_hand_rotation_add");
	if (Out.LeftHandRotationAddEnabled)
	{
		Out.LeftHandRotationAdd = pSettings->read_if_exists<Fvector3>(Section, "left_hand_rotation_add", Fvector().set(0.f, 0.f, 0.f));
	}

	Out.RightHandRotationAddEnabled = pSettings->line_exist(Section, "right_hand_rotation_add");
	if (Out.RightHandRotationAddEnabled)
	{
		Out.RightHandRotationAdd = pSettings->read_if_exists<Fvector3>(Section, "right_hand_rotation_add", Fvector().set(0.f, 0.f, 0.f));
	}

	Out.LeftHandPositionAdd = pSettings->read_if_exists<Fvector3>(Section, "left_hand_position_add", Fvector().set(0.f, 0.f, 0.f));
	Out.RightHandPositionAdd = pSettings->read_if_exists<Fvector3>(Section, "right_hand_position_add", Fvector().set(0.f, 0.f, 0.f));
	Out.GearRotationAdd = pSettings->read_if_exists<Fvector3>(Section, "gear_rotation_add", Fvector().set(0.f, 0.f, 0.f));
	Out.GearPositionAdd = pSettings->read_if_exists<Fvector3>(Section, "gear_position_add", Fvector().set(0.f, 0.f, 0.f));

	Out.LeftGearRotationAddEnabled = pSettings->line_exist(Section, "left_gear_rotation_add");
	if (Out.LeftGearRotationAddEnabled)
	{
		Out.LeftGearRotationAdd = pSettings->read_if_exists<Fvector3>(Section, "left_gear_rotation_add", Fvector().set(0.f, 0.f, 0.f));
	}
	Out.RightGearRotationAddEnabled = pSettings->line_exist(Section, "right_gear_rotation_add");
	if (Out.RightGearRotationAddEnabled)
	{
		Out.RightGearRotationAdd = pSettings->read_if_exists<Fvector3>(Section, "right_gear_rotation_add", Fvector().set(0.f, 0.f, 0.f));
	}
	Out.LeftGearPositionAddEnabled = pSettings->line_exist(Section, "left_gear_position_add");
	if (Out.LeftGearPositionAddEnabled)
	{
		Out.LeftGearPositionAdd = pSettings->read_if_exists<Fvector3>(Section, "left_gear_position_add", Fvector().set(0.f, 0.f, 0.f));
	}
	Out.RightGearPositionAddEnabled = pSettings->line_exist(Section, "right_gear_position_add");
	if (Out.RightGearPositionAddEnabled)
	{
		Out.RightGearPositionAdd = pSettings->read_if_exists<Fvector3>(Section, "right_gear_position_add", Fvector().set(0.f, 0.f, 0.f));
	}

	ReadProfileFingerValues(*pSettings, Section, "finger_angle_mul", 1.f, Out.FingerAngleMul);
	ReadProfileFingerValues(*pSettings, Section, "finger_angle_add", 0.f, Out.FingerAngleAdd);
	for (u8 Group = 0; Group < FingerGroupCount; ++Group)
	{
		Out.FingerAngleMul[Group] = std::clamp(Out.FingerAngleMul[Group], 0.f, 10.f);
		Out.FingerAngleAdd[Group] = std::clamp(Out.FingerAngleAdd[Group], -360.f, 360.f);
	}

	const auto ReadAxis = [this, Section](const char* Key, bool& Explicit, Fvector& Axis)
	{
		if (!pSettings->line_exist(Section, Key))
		{
			return;
		}

		Fvector Value = pSettings->read_if_exists<Fvector3>(Section, Key, Fvector().set(0.f, 0.f, 0.f));
		if (Value.magnitude() <= EPS_L)
		{
			Msg("! [%s] driver hands profile: %s must be a non-zero vector", Section, Key);
			return;
		}

		Value.normalize();
		Axis = Value;
		Explicit = true;
	};
	ReadAxis("thumb_axis_left", Out.ThumbAxisExplicit[0], Out.ThumbAxis[0]);
	ReadAxis("thumb_axis_right", Out.ThumbAxisExplicit[1], Out.ThumbAxis[1]);
	ReadAxis("finger_axis_left", Out.FingerAxisExplicit[0], Out.FingerAxis[0]);
	ReadAxis("finger_axis_right", Out.FingerAxisExplicit[1], Out.FingerAxis[1]);

	Out.ElbowMul = std::clamp(pSettings->read_if_exists<float>(Section, "elbow_mul", 1.f), 0.05f, 10.f);
	Out.GearElbowMul = std::clamp(pSettings->read_if_exists<float>(Section, "gear_elbow_mul", 1.f), 0.05f, 10.f);
	Out.GearPathMul = std::clamp(pSettings->read_if_exists<float>(Section, "gear_path_mul", 1.f), 0.05f, 10.f);

	Out.ShoulderWidthOverrideEnabled = pSettings->line_exist(Section, "shoulder_width");
	if (Out.ShoulderWidthOverrideEnabled)
	{
		Out.ShoulderWidthOverride = pSettings->read_if_exists<float>(Section, "shoulder_width", -1.f);
	}
	Out.ShoulderWidthMul = std::clamp(pSettings->read_if_exists<float>(Section, "shoulder_width_mul", 1.f), 0.05f, 10.f);
	Out.ShoulderWidthAdd = std::clamp(pSettings->read_if_exists<float>(Section, "shoulder_width_add", 0.f), -2.f, 2.f);

	Out.StretchOverrideEnabled = pSettings->line_exist(Section, "stretch");
	if (Out.StretchOverrideEnabled)
	{
		Out.StretchOverride = std::clamp(pSettings->read_if_exists<float>(Section, "stretch", 0.f), 0.f, 1.f);
	}

	return true;
}

void CCarDriverHands::SelectProfile(const char* CarSection, const char* VisualFile)
{
	Profile = SHandProfile{};
	if (pSettings == nullptr || CarSection == nullptr)
	{
		return;
	}

	string128 SignatureText;
	FormatSkeletonSignature(SkeletonSignature, SignatureText);

	const char* OwnerAddon = nullptr;
	if (VisualFile != nullptr && GAddonsManager != nullptr)
	{
		if (const CLocatorAPI::file* Desc = FS.exist(_game_meshes_, VisualFile))
		{
			if (const CAddonManager::AddonInfo* Info = GAddonsManager->FindAddon(*Desc))
			{
				OwnerAddon = Info->AddonName.c_str();
			}
		}
	}
	const char* AddonText = OwnerAddon != nullptr && OwnerAddon[0] != '\0' ? OwnerAddon : "-";

	xr_string NormalizedVisual;
	NormalizeVisualPath(NormalizedVisual, VisualFile);
	const char* VisualText = !NormalizedVisual.empty() ? NormalizedVisual.c_str() : "-";

	const char* Prefix = "driver_hands_profile_";
	string128 Requested;
	LowerTrimmed(Requested, pSettings->read_if_exists<str_c>(CarSection, "driver_hands_profile", "auto"));

	if (xr_strcmp(Requested, "none") == 0)
	{
		Msg("* [%s] driver hands: skeleton %s, addon %s, visual %s, profile disabled", CarSection, SignatureText, AddonText, VisualText);
		return;
	}

	if (Requested[0] != '\0' && xr_strcmp(Requested, "auto") != 0)
	{
		// Section names are case-sensitive in CInifile, so look the requested
		// id up case-insensitively instead of formatting an exact section name.
		xr_vector<xr_string> ExplicitMatches;
		for (const CInifile::Sect& Section : pSettings->sections())
		{
			const char* Name = Section.Name.c_str();
			if (!StartsWithNoCase(Name, Prefix))
			{
				continue;
			}
			if (EqualsNoCase(Name + strlen(Prefix), Requested))
			{
				ExplicitMatches.push_back(xr_string(Name));
			}
		}

		if (!ExplicitMatches.empty())
		{
			if (ExplicitMatches.size() > 1)
			{
				Msg("! [%s] driver hands: ambiguous explicit profile '%s' (%u), using %s", CarSection, Requested, u32(ExplicitMatches.size()), ExplicitMatches.front().c_str());
				for (size_t Index = 1; Index < ExplicitMatches.size(); ++Index)
				{
					Msg("! [%s] driver hands: ignored explicit profile candidate %s", CarSection, ExplicitMatches[Index].c_str());
				}
			}

			if (ReadProfileValues(ExplicitMatches.front().c_str(), Profile, true))
			{
				Msg("* [%s] driver hands: skeleton %s, addon %s, visual %s, profile %s (explicit)", CarSection, SignatureText, AddonText, VisualText, Profile.Id.c_str());
				return;
			}
		}

#ifdef DEBUG_DRAW
		Msg("* [%s] driver hands: profile '%s' not found, using auto detection", CarSection, Requested);
#endif
		Profile = SHandProfile{};
	}

	// Any specified selector may match a profile. A candidate that matches all
	// of its specified selectors outranks a partial match; within the same
	// class, more matched selectors win, then skeleton > visual > addon.
	u32 BestRank = 0;
	bool BestAllMatched = false;
	bool BestBySkeleton = false;
	bool BestByVisual = false;
	bool BestByAddon = false;
	xr_vector<xr_string> BestMatches;

	for (const CInifile::Sect& Section : pSettings->sections())
	{
		const char* Name = Section.Name.c_str();
		if (!StartsWithNoCase(Name, Prefix))
		{
			continue;
		}

		SProfileSelectors Selectors;
		if (!ReadProfileSelectors(Name, Selectors, true))
		{
			continue;
		}

		const bool BySkeleton =
			!Selectors.Skeleton.empty() && EqualsNoCase(Selectors.Skeleton.c_str(), SignatureText);
		const bool ByVisual =
			!Selectors.Visual.empty() && !NormalizedVisual.empty() && Selectors.Visual == NormalizedVisual;
		const bool ByAddon =
			!Selectors.Addon.empty() && OwnerAddon != nullptr && OwnerAddon[0] != '\0' &&
			SelectorListContainsNoCase(Selectors.Addon, OwnerAddon);

		const u8 MatchedCount = u8(BySkeleton) + u8(ByVisual) + u8(ByAddon);
		if (MatchedCount == 0)
		{
			continue;
		}

		const u8 SpecifiedCount =
			u8(!Selectors.Skeleton.empty()) + u8(!Selectors.Visual.empty()) + u8(!Selectors.Addon.empty());
		const bool AllMatched = MatchedCount == SpecifiedCount;
		const u32 Rank =
			(AllMatched ? 0x1000u : 0u) |
			(u32(MatchedCount) << 8) |
			(BySkeleton ? 0x4u : 0u) |
			(ByVisual ? 0x2u : 0u) |
			(ByAddon ? 0x1u : 0u);

		if (Rank > BestRank)
		{
			BestRank = Rank;
			BestMatches.clear();
			BestMatches.push_back(xr_string(Name));
			BestAllMatched = AllMatched;
			BestBySkeleton = BySkeleton;
			BestByVisual = ByVisual;
			BestByAddon = ByAddon;
		}
		else if (Rank == BestRank)
		{
			BestMatches.push_back(xr_string(Name));
		}
	}

	if (!BestMatches.empty())
	{
		if (BestMatches.size() > 1)
		{
			Msg("! [%s] driver hands: ambiguous profile match (%u), using %s", CarSection, u32(BestMatches.size()), BestMatches.front().c_str());
			for (size_t Index = 1; Index < BestMatches.size(); ++Index)
			{
				Msg("! [%s] driver hands: ignored profile candidate %s", CarSection, BestMatches[Index].c_str());
			}
		}

		if (ReadProfileValues(BestMatches.front().c_str(), Profile, false))
		{
			xr_string MatchText;
			const auto AppendMatch = [&MatchText](const char* Text)
			{
				if (!MatchText.empty())
				{
					MatchText += "+";
				}
				MatchText += Text;
			};
			if (BestBySkeleton)
			{
				AppendMatch("skeleton");
			}
			if (BestByVisual)
			{
				AppendMatch("visual");
			}
			if (BestByAddon)
			{
				AppendMatch("addon");
			}
			Msg("* [%s] driver hands: skeleton %s, addon %s, visual %s, profile %s (by %s%s)",
				CarSection, SignatureText, AddonText, VisualText, Profile.Id.c_str(), MatchText.c_str(), BestAllMatched ? "" : ", partial");
			return;
		}
		Profile = SHandProfile{};
	}

#ifdef DEBUG_DRAW
	Msg("* [%s] driver hands: skeleton %s, addon %s, visual %s, no profile matched", CarSection, SignatureText, AddonText, VisualText);
#endif
}

void CCarDriverHands::ApplyProfile(const char* CarSection)
{
	RotationOffsetMatrix.identity();
	HasRotationOffset = false;

	const SHandProfile Source = Profile;
	if (!Source.Active)
	{
		return;
	}

	Scale = std::clamp(Scale * Source.ScaleFactor, 0.05f, 10.f);
	Position.add(Source.PositionOffset);

	if (Source.RotationOffsetEnabled)
	{
		RotationOffsetMatrix.setXYZ(deg2rad(Source.RotationOffset.x), deg2rad(Source.RotationOffset.y), deg2rad(Source.RotationOffset.z));
		HasRotationOffset = true;
	}

	if (Source.StretchOverrideEnabled)
	{
		StretchShare = Source.StretchOverride;
	}

	LeftElbow.mul(Source.ElbowMul);
	RightElbow.mul(Source.ElbowMul);
	GearElbow.mul(Source.ElbowMul * Source.GearElbowMul);
	GearPath.mul(Source.GearPathMul);
	// The gear lever wrist offsets are authored in the selected hand's local
	// frame. Adding a model-specific offset here keeps it independent from the
	// steering rim rotation while preserving each car's base lever pose. The
	// side-specific keys override the shared trim for that hand.
	Fvector GearRotAdd = Source.GearRotationAdd;
	Fvector GearPosAdd = Source.GearPositionAdd;
	if (GearLeftHand)
	{
		if (Source.LeftGearRotationAddEnabled)
		{
			GearRotAdd = Source.LeftGearRotationAdd;
		}
		if (Source.LeftGearPositionAddEnabled)
		{
			GearPosAdd = Source.LeftGearPositionAdd;
		}
	}
	else
	{
		if (Source.RightGearRotationAddEnabled)
		{
			GearRotAdd = Source.RightGearRotationAdd;
		}
		if (Source.RightGearPositionAddEnabled)
		{
			GearPosAdd = Source.RightGearPositionAdd;
		}
	}
	GearRotation.add(GearRotAdd);
	Profile.GearPositionAdd = GearPosAdd;

	float BaseWidth = ShoulderWidth;
	bool ShoulderDisabled = false;
	if (Source.ShoulderWidthOverrideEnabled)
	{
		if (Source.ShoulderWidthOverride > 0.f)
		{
			BaseWidth = Source.ShoulderWidthOverride;
		}
		else
		{
			// An explicit non-positive profile width disables shoulder sizing
			// completely, including shoulder_width_mul/add.
			BaseWidth = -1.f;
			ShoulderDisabled = true;
		}
	}

	float EffectiveWidth = BaseWidth;
	if (!ShoulderDisabled)
	{
		if (BaseWidth > 0.f)
		{
			EffectiveWidth = BaseWidth * Source.ShoulderWidthMul + Source.ShoulderWidthAdd;
		}
		else if ((Source.ShoulderWidthMul != 1.f || Source.ShoulderWidthAdd != 0.f) && BindShoulderWidth > 0.f)
		{
			// When the car disables shoulder sizing, the profile multipliers
			// still need a model-space reference: the bind-pose X distance
			// between the upper-arm roots.
			EffectiveWidth = BindShoulderWidth * Source.ShoulderWidthMul + Source.ShoulderWidthAdd;
		}
	}
	if (EffectiveWidth > 0.f)
	{
		clamp(EffectiveWidth, 0.05f, 2.f);
	}
	else
	{
		EffectiveWidth = -1.f;
	}
	ShoulderWidth = EffectiveWidth;
	Msg("* [%s] driver hands shoulder: bind=%.4f base=%.4f mul=%.4f add=%.4f effective=%.4f",
		CarSection,
		BindShoulderWidth,
		BaseWidth,
		Source.ShoulderWidthMul,
		Source.ShoulderWidthAdd,
		ShoulderWidth);

	for (u8 Group = 0; Group < FingerGroupCount; ++Group)
	{
		const float Multiplier = Source.FingerAngleMul[Group];
		const float Add = Source.FingerAngleAdd[Group];
		FingerAngles[Group] = std::clamp(FingerAngles[Group] * Multiplier + Add, -90.f, 90.f);
		FingerAirAngles[Group] = std::clamp(FingerAirAngles[Group] * Multiplier + Add, -90.f, 90.f);
		FingerGearAngles[Group] = std::clamp(FingerGearAngles[Group] * Multiplier + Add, -90.f, 90.f);
	}
}

void CCarDriverHands::ReadConfig(const char* Section)
{
	Position = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_position", Fvector().set(0.f, 0.45f, 0.10f));
	Rotation = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_rotation", Fvector().set(0.f, 0.f, 0.f));
	LeftGrip = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_left_grip", Fvector().set(-0.16f, 0.f, 0.f));
	RightGrip = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_right_grip", Fvector().set(0.16f, 0.f, 0.f));
	LeftHandRotation = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_left_hand_rotation", Fvector().set(0.f, 0.f, 0.f));
	RightHandRotation = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_right_hand_rotation", Fvector().set(0.f, 0.f, 0.f));
	LeftHandRotationExplicit = pSettings->line_exist(Section, "driver_hands_left_hand_rotation");
	RightHandRotationExplicit = pSettings->line_exist(Section, "driver_hands_right_hand_rotation");
	LeftElbow = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_left_elbow", Fvector().set(-0.15f, -0.35f, -0.10f));
	RightElbow = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_right_elbow", Fvector().set(0.15f, -0.35f, -0.10f));
	ElbowOut = pSettings->read_if_exists<float>(Section, "driver_hands_elbow_out", 0.f);
	clamp(ElbowOut, 0.f, 1.f);
	const float DeadZoneDegrees = pSettings->read_if_exists<float>(Section, "driver_hands_elbow_out_dead_zone", 45.f);
	ElbowOutLowerDeadZone = deg2rad(std::clamp(DeadZoneDegrees, 0.f, 179.f));

	// Optional gear shift. The bone belongs to the car visual; the offset
	// positions the wrist in that bone's local space. GearRotation is a wrist
	// offset in the selected gear hand's local frame. GearLeftHand selects the
	// side; GearAuto limits the hand to forward <-> reverse shifts.
	GearLeftHand = pSettings->read_if_exists<bool>(Section, "driver_hands_gear_left_hand", false);
	GearAuto = pSettings->read_if_exists<bool>(Section, "driver_hands_gear_auto", false);
	GearBoneName = pSettings->read_if_exists<str_c>(Section, "driver_hands_gear_bone", "");
	GearOffset = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_gear_offset", Fvector().set(0.f, 0.f, 0.f));
	GearRotation = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_gear_rotation", Fvector().set(0.f, 0.f, 0.f));
	if (GearLeftHand)
	{
		GearElbow = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_gear_left_elbow", LeftElbow);
	}
	else
	{
		// driver_hands_gear_elbow is the legacy right-hand name.
		const Fvector3 LegacyElbow = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_gear_elbow", RightElbow);
		GearElbow = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_gear_right_elbow", LegacyElbow);
	}
	GearSpeed = pSettings->read_if_exists<float>(Section, "driver_hands_gear_speed", 8.f);
	clamp(GearSpeed, 0.1f, 20.f);
	GearPath = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_gear_path", Fvector().set(0.f, 0.05f, 0.f));
	GearHoldExtra = pSettings->read_if_exists<float>(Section, "driver_hands_gear_hold_extra", 0.f);
	clamp(GearHoldExtra, 0.f, 2.f);
	GearDebug = pSettings->read_if_exists<bool>(Section, "driver_hands_gear_debug", false);
	Scale = pSettings->read_if_exists<float>(Section, "driver_hands_scale", 1.f);
	clamp(Scale, 0.05f, 10.f);
	BaseScale = Scale;
	ShoulderWidth = pSettings->read_if_exists<float>(Section, "driver_hands_shoulder_width", -1.f);
	if (ShoulderWidth > 0.f)
	{
		clamp(ShoulderWidth, 0.05f, 2.f);
	}
	StretchShare = pSettings->read_if_exists<float>(Section, "driver_hands_stretch", 0.f);
	clamp(StretchShare, 0.f, 1.f);
	RegripEnabled = pSettings->read_if_exists<bool>(Section, "driver_hands_regrip", false);
	RegripTrigger = pSettings->read_if_exists<float>(Section, "driver_hands_regrip_trigger", 15.f);
	clamp(RegripTrigger, 0.f, 179.f);
	RegripEnd = pSettings->read_if_exists<float>(Section, "driver_hands_regrip_end", 165.f);
	clamp(RegripEnd, 1.f, 180.f);
	if (RegripEnd <= RegripTrigger)
	{
		RegripEnd = std::min(180.f, RegripTrigger + 1.f);
	}
	RegripTravel = pSettings->read_if_exists<float>(Section, "driver_hands_regrip_travel", 90.f);
	clamp(RegripTravel, 0.f, 180.f);
	RegripLag = pSettings->read_if_exists<float>(Section, "driver_hands_regrip_lag", 0.08f);
	clamp(RegripLag, 0.f, 1.f);
	RegripLift = pSettings->read_if_exists<float>(Section, "driver_hands_regrip_lift", 0.07f);
	clamp(RegripLift, -0.2f, 0.2f);
	RegripOverRadial = pSettings->read_if_exists<float>(Section, "driver_hands_regrip_over_radial", 0.04f);
	clamp(RegripOverRadial, 0.f, 0.15f);
	RegripDebug = pSettings->read_if_exists<bool>(Section, "driver_hands_regrip_debug", false);
	SteerTwist = pSettings->read_if_exists<float>(Section, "driver_hands_steer_twist", 0.f);
	clamp(SteerTwist, -180.f, 180.f);
	SteerTwistStart = pSettings->read_if_exists<float>(Section, "driver_hands_steer_twist_start", 90.f);
	clamp(SteerTwistStart, 0.f, 179.f);
	UpperArmTwistShare = pSettings->read_if_exists<float>(Section, "driver_hands_steer_twist_upperarm", 0.f);
	clamp(UpperArmTwistShare, 0.f, 1.f);
	const float LimitDegrees = pSettings->read_if_exists<float>(Section, "driver_hands_steer_twist_upperarm_limit", 75.f);
	UpperArmTwistLimit = deg2rad(std::clamp(LimitDegrees, 0.f, 180.f));
	ForearmTwistShare = pSettings->read_if_exists<float>(Section, "driver_hands_steer_twist_forearm", 0.5f);
	clamp(ForearmTwistShare, 0.f, 1.f);
	const bool LegacyTwistAxisExists = pSettings->line_exist(Section, "driver_hands_steer_twist_axis");
	const bool LeftTwistAxisExists = pSettings->line_exist(Section, "driver_hands_left_steer_twist_axis");
	const bool RightTwistAxisExists = pSettings->line_exist(Section, "driver_hands_right_steer_twist_axis");
	const Fvector LegacyTwistAxis = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_steer_twist_axis", Fvector().set(0.f, 0.f, 1.f));

	// Keep the raw configured axes here. They are authored in the anatomical
	// wrist frame, normalized and converted to wheel-local space, and mirrored
	// for a missing side in CalibrateHandOffsets, after the calibrated hand
	// offsets exist.
	LeftSteerTwistAxis = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_left_steer_twist_axis", Fvector().set(0.f, 0.f, 0.f));
	RightSteerTwistAxis = pSettings->read_if_exists<Fvector3>(Section, "driver_hands_right_steer_twist_axis", LegacyTwistAxis);
	LeftSteerTwistAxisExplicit = LeftTwistAxisExists;
	RightSteerTwistAxisExplicit = RightTwistAxisExists || LegacyTwistAxisExists;

	const float FingerOthers = pSettings->read_if_exists<float>(Section, "driver_hands_finger_others", 35.f);
	ReadDriverFingerAngles(*pSettings, Section, "driver_hands_finger_thumb", 30.f, FingerAngles[0], FingerAirAngles[0], FingerGearAngles[0]);
	ReadDriverFingerAngles(*pSettings, Section, "driver_hands_finger_index", 40.f, FingerAngles[1], FingerAirAngles[1], FingerGearAngles[1]);
	ReadDriverFingerAngles(*pSettings, Section, "driver_hands_finger_middle", 35.f, FingerAngles[2], FingerAirAngles[2], FingerGearAngles[2]);
	ReadDriverFingerAngles(*pSettings, Section, "driver_hands_finger_ring", FingerOthers, FingerAngles[3], FingerAirAngles[3], FingerGearAngles[3]);
	ReadDriverFingerAngles(*pSettings, Section, "driver_hands_finger_pinky", FingerOthers, FingerAngles[4], FingerAirAngles[4], FingerGearAngles[4]);

	for (u8 Group = 0; Group < FingerGroupCount; ++Group)
	{
		clamp(FingerAngles[Group], -90.f, 90.f);
		clamp(FingerAirAngles[Group], -90.f, 90.f);
		clamp(FingerGearAngles[Group], -90.f, 90.f);
	}

	FingerSpeed = pSettings->read_if_exists<float>(Section, "driver_hands_finger_speed", 12.f);
	clamp(FingerSpeed, 0.f, 120.f);

	ApplyProfile(Section);
}

void CCarDriverHands::SetupFingers()
{
	// Curl axes are in the proximal (chain root) bone's local space. The local
	// axis is baked into the engine and the same for both hands; the geometric
	// hinge for the remaining fingers is rebuilt from the index finger, while
	// the thumb hinge is derived from its own bind chain at calibration.
	const Fvector CurlAxis = {0.f, 0.f, -1.f};
	const Fvector DefaultThumbAxis[2] = {{0.f, 0.f, -1.f}, {0.f, 0.f, 1.f}};

	for (u8 Hand = 0; Hand < 2; ++Hand)
	{
		// Explicit profile thumb axes and the automatic bind-chain hinge are
		// resolved in CalibrateHandOffsets; before that the built-in defaults
		// seed both hands as a fallback for a model without a usable chain.
		FingerState[Hand][0].Axis = DefaultThumbAxis[Hand];
		const Fvector& HandCurlAxis = (Profile.Active && Profile.FingerAxisExplicit[Hand]) ? Profile.FingerAxis[Hand] : CurlAxis;
		for (u8 Group = 1; Group < FingerGroupCount; ++Group)
		{
			FingerState[Hand][Group].Axis = HandCurlAxis;
		}
		for (SFingerBend& State : FingerState[Hand])
		{
			State.Angle = 0.f;
		}
	}

	FingerBoneGroup.assign(Kinematics->LL_BoneCount(), NoFingerGroup);
	FingerBoneRoot.assign(Kinematics->LL_BoneCount(), BI_NONE);
	const auto AddFinger = [this](u8 Hand, u8 Group, std::initializer_list<const char*> Names)
	{
		u16 Root = BI_NONE;
		for (const char* Name : Names)
		{
			const u16 Bone = Kinematics->LL_BoneID(Name);
			if (Bone != BI_NONE && Bone < FingerBoneGroup.size())
			{
				if (Root == BI_NONE)
				{
					Root = Bone;
				}

				FingerBoneGroup[Bone] = u8(Hand * FingerGroupCount + Group);
				FingerBoneRoot[Bone] = Root;
			}
		}
	};

	AddFinger(0, 0, {"l_finger0", "l_finger01", "l_finger02"});
	AddFinger(0, 1, {"bip01_l_finger1", "bip01_l_finger11", "bip01_l_finger12"});
	AddFinger(0, 2, {"bip01_l_finger2", "bip01_l_finger21", "bip01_l_finger22"});
	AddFinger(0, 3, {"bip01_l_finger3", "bip01_l_finger31", "bip01_l_finger32"});
	AddFinger(0, 4, {"bip01_l_finger4", "bip01_l_finger41", "bip01_l_finger42"});
	AddFinger(1, 0, {"r_finger0", "r_finger01", "r_finger02"});
	AddFinger(1, 1, {"bip01_r_finger1", "bip01_r_finger11", "bip01_r_finger12"});
	AddFinger(1, 2, {"bip01_r_finger2", "bip01_r_finger21", "bip01_r_finger22"});
	AddFinger(1, 3, {"bip01_r_finger3", "bip01_r_finger31", "bip01_r_finger32"});
	AddFinger(1, 4, {"bip01_r_finger4", "bip01_r_finger41", "bip01_r_finger42"});

	LeftThumbRoot = Kinematics->LL_BoneID("l_finger0");
	RightThumbRoot = Kinematics->LL_BoneID("r_finger0");
}

void CCarDriverHands::BuildAnatomicalCalibration(const char* Section)
{
	for (u8 Hand = 0; Hand < 2; ++Hand)
	{
		AutoAnatomyRotation[Hand].identity();
		AutoAnatomyRotationValid[Hand] = false;
		AutoAnatomyAnchor[Hand].set(0.f, 0.f, 0.f);
		AutoAnatomyAnchorValid[Hand] = false;
		AnatomyPosition[Hand].set(0.f, 0.f, 0.f);
		AnatomyPositionActive[Hand] = false;
		GearRotationFrame[Hand].identity();
		GearRotationFrameInverse[Hand].identity();
		GearRotationFrameValid[Hand] = false;
	}

	if (!Profile.Active)
	{
		return;
	}

	const char* FingerNames[2][4] = {
		{"bip01_l_finger1", "bip01_l_finger2", "bip01_l_finger3", "bip01_l_finger4"},
		{"bip01_r_finger1", "bip01_r_finger2", "bip01_r_finger3", "bip01_r_finger4"}};

	for (u8 Hand = 0; Hand < 2; ++Hand)
	{
		const bool ExplicitPositionEnabled = Hand == 0 ? Profile.LeftHandAnatomyPositionEnabled : Profile.RightHandAnatomyPositionEnabled;
		const Fvector& ExplicitPosition = Hand == 0 ? Profile.LeftHandAnatomyPosition : Profile.RightHandAnatomyPosition;
		if (ExplicitPositionEnabled && ExplicitPosition.magnitude() > EPS_L)
		{
			AnatomyPosition[Hand] = ExplicitPosition;
			AnatomyPositionActive[Hand] = true;
		}

		const bool NeedAutoRotation = Profile.AnatomicalCalibration;
		const bool NeedAutoPosition = Profile.AnatomicalPositionCalibration;
		if (!NeedAutoRotation && !NeedAutoPosition)
		{
			continue;
		}

		const u16 HandBone = Hand == 0 ? LeftIK[2] : RightIK[2];
		Fmatrix AltFrame;
		Fvector AnchorLocal;
		if (!BuildHandAnatomyFrame(Kinematics, BindPose, HandBone,
			FingerNames[Hand][0], FingerNames[Hand][1], FingerNames[Hand][2], FingerNames[Hand][3], AltFrame, AnchorLocal))
		{
			Msg("! [%s] driver hands anatomy: %s hand reference bones not found, automatic calibration disabled for it",
				Section, Hand == 0 ? "left" : "right");
			continue;
		}

		AutoAnatomyAnchor[Hand] = AnchorLocal;
		AutoAnatomyAnchorValid[Hand] = true;

		if (NeedAutoRotation)
		{
			Fmatrix AltInverse;
			AltInverse.transpose(AltFrame);
			AutoAnatomyRotation[Hand] = MultiplyRow(AltInverse, StockHandAnatomyFrame(Hand == 0));
			AutoAnatomyRotationValid[Hand] = true;
		}

		if (NeedAutoPosition)
		{
			// The stock hand was authored at the car's original driver_hands_scale.
			// Move the alternative wrist back along its own wrist-to-finger-root
			// anchor by the difference between the rendered anchor lengths. The
			// explicit anatomy_position correction is added on top below. The
			// hand target then places the finger roots where the stock hand had
			// them, and the remaining manual position keys stay residual trims.
			const float AnchorLength = AnchorLocal.magnitude();
			const float StockLength = StockHandAnchorLength(Hand == 0) * BaseScale;
			const float AltLength = AnchorLength * Scale;
			Fvector AutoPosition = AnchorLocal;
			AutoPosition.mul((StockLength - AltLength) / AnchorLength);
			AnatomyPosition[Hand].add(AutoPosition);
			AnatomyPositionActive[Hand] = true;
		}
	}
}

void CCarDriverHands::ResetStates()
{
	const auto ResetHand = [](SHandState& Hand, const Fvector& Grip, float DefaultAngle)
	{
		const float Radius = sqrtf(Grip.x * Grip.x + Grip.y * Grip.y);
		if (Radius > EPS_L)
		{
			Hand.HomeAngle = atan2f(Grip.y, Grip.x);
			Hand.Radius = Radius;
		}
		else
		{
			Hand.HomeAngle = DefaultAngle;
			Hand.Radius = 0.16f;
		}

		Hand.Z = Grip.z;
	};

	ResetHand(LeftState, LeftGrip, PI);
	ResetHand(RightState, RightGrip, 0.f);
	ActiveHand = HandNone;
	ActiveSign = 0;
	DebugHand = HandNone;
	Progress = 0.f;
	SecondHand = HandNone;
	SecondSign = 0;
	SecondProgress = 0.f;
	GearActive = false;
	GearReturning = false;
	GearStartPending = false;
	GearOffWheel = false;
	GearWaiting = false;
	GearShiftActive = false;
	GearShiftWasHeld = false;
	GearTookActiveHand = false;
	GearBlend = 0.f;
	GearStartLocal.identity();
	LastGearLocal.identity();
	GearStartPose = {};
	LastGearPose = {};
	HasLastGearLocal = false;
	LeftForearmTwistAngle = 0.f;
	RightForearmTwistAngle = 0.f;
	ForearmTwistSeeded = false;

	for (auto& Hand : FingerState)
	{
		for (SFingerBend& State : Hand)
		{
			State.Angle = 0.f;
		}
	}
}

void CCarDriverHands::Destroy()
{
	if (Visual != nullptr)
	{
		::Render->model_Delete(Visual);
		Visual = nullptr;
	}

	ResetStates();

	Kinematics = nullptr;
	BindPose.clear();
	BindRenderPose.clear();
	BindShoulderWidth = -1.f;
	FingerBoneAxis.clear();
	FingerBoneGroup.clear();
	FingerBoneRoot.clear();
	SteerBone = BI_NONE;
	GearBone = BI_NONE;
	GearBoneName = shared_str();
	LeftClavicle = BI_NONE;
	RightClavicle = BI_NONE;
	for (u16& Bone : LeftIK)
	{
		Bone = BI_NONE;
	}
	for (u16& Bone : RightIK)
	{
		Bone = BI_NONE;
	}
	LeftHandOffset.identity();
	RightHandOffset.identity();
	LeftGrip.set(0.f, 0.f, 0.f);
	RightGrip.set(0.f, 0.f, 0.f);
	IKReady = false;
	Ready = false;
	IKInitialized = false;
	CarBonesFrame = u32(-1);
	Profile = SHandProfile{};
	SkeletonSignature = 0;
	HasRotationOffset = false;
	RotationOffsetMatrix.identity();
	for (u8 Hand = 0; Hand < 2; ++Hand)
	{
		AutoAnatomyRotation[Hand].identity();
		AutoAnatomyRotationValid[Hand] = false;
		AutoAnatomyAnchor[Hand].set(0.f, 0.f, 0.f);
		AutoAnatomyAnchorValid[Hand] = false;
		AnatomyPosition[Hand].set(0.f, 0.f, 0.f);
		AnatomyPositionActive[Hand] = false;
		GearRotationFrame[Hand].identity();
		GearRotationFrameInverse[Hand].identity();
		GearRotationFrameValid[Hand] = false;
	}
}

void CCarDriverHands::Hide()
{
	// A hidden frame (another camera, a drawn personal weapon, the gunner
	// seat) must only stop rendering. Resetting the pose here would drop the
	// shift latches and restart a lever trip that was in progress, so keep the
	// state until the next Load() or Destroy().
	Ready = false;
}

void CCarDriverHands::UpdateFingerStates(float Dt, float WheelAngle)
{
	const float Alpha = (FingerSpeed > 0.f) ? (1.f - expf(-FingerSpeed * Dt)) : 1.f;
	const u8 GearHandIndex = GearLeftHand ? u8(HandLeft - 1) : u8(HandRight - 1);
	const float TwistScale = GetSteerTwistScale(WheelAngle);
	const u8 UpperHand = GetUpperHand(WheelAngle);
	for (u8 Hand = 0; Hand < 2; ++Hand)
	{
		const bool Active = (ActiveHand == u8(Hand + 1));
		// The selected gear hand uses its dedicated gear angle. The grip angle
		// is used on the rim, the air angle while the regripping hand is off
		// the wheel. The hand that receives the steering wrist twist blends
		// from the grip to the air angle with the same scale as the twist.
		const bool GearHand = (Hand == GearHandIndex) && GearActive && GearOffWheel &&
			(!GearReturning || GearBlend > 0.5f);
		const bool Second = (SecondHand == u8(Hand + 1));
		const bool InAir =
			(Active && Progress > EPS_L && Progress < 1.f - EPS_L) ||
			(Second && SecondProgress > EPS_L && SecondProgress < 1.f - EPS_L);
		// The twist is gone once this hand has taken its new grip.
		const bool TwistHand = (u8(Hand + 1) == UpperHand) && !Second && TwistScale > EPS_L;
		for (u8 Group = 0; Group < FingerGroupCount; ++Group)
		{
			SFingerBend& State = FingerState[Hand][Group];
			float TargetDeg = FingerAngles[Group];
			if (GearHand)
			{
				TargetDeg = FingerGearAngles[Group];
			}
			else if (InAir)
			{
				TargetDeg = FingerAirAngles[Group];
			}
			else if (TwistHand)
			{
				TargetDeg = FingerAngles[Group] + (FingerAirAngles[Group] - FingerAngles[Group]) * TwistScale;
			}

			const float Target = deg2rad(TargetDeg);
			State.Angle += (Target - State.Angle) * Alpha;
			if (fabsf(State.Angle) < 1e-5f)
			{
				State.Angle = 0.f;
			}
		}
	}
}

void CCarDriverHands::ApplyBindPose()
{
	// An IKinematicsAnimated without a motion does not apply the bind pose, so
	// every bone stays at the model origin and the hands collapse into a blob.
	// Restore the bind skeleton explicitly before solving the arms.
	const u16 BoneCount = Kinematics->LL_BoneCount();
	for (u16 Bone = 0; Bone < BoneCount; ++Bone)
	{
		CBoneInstance& Instance = Kinematics->LL_GetBoneInstance(Bone);
		Instance.mTransform.set(BindPose[Bone]);
		Instance.mRenderTransform.set(BindRenderPose[Bone]);
	}
}

void CCarDriverHands::ApplyFingerBend()
{
	PROF_EVENT("Car.DriverFingerBend");
	// Bend the fingers using the per-bone local curl axes built once at load.
	// The delta is built around the bone's current model-space origin and the
	// chain axis; TransformBone applies it to the whole child chain so the
	// segments follow the parent instead of rotating in place.
	const u16 BoneCount = std::min<u16>(Kinematics->LL_BoneCount(), u16(FingerBoneGroup.size()));
	for (u16 Bone = 0; Bone < BoneCount; ++Bone)
	{
		const u8 Group = FingerBoneGroup[Bone];
		if (Group == NoFingerGroup)
		{
			continue;
		}

		const SFingerBend& State = FingerState[Group / FingerGroupCount][Group % FingerGroupCount];
		if (fabsf(State.Angle) <= EPS_L)
		{
			continue;
		}

		if (Bone >= FingerBoneAxis.size())
		{
			continue;
		}

		const Fvector& AxisLocal = FingerBoneAxis[Bone];
		if (AxisLocal.square_magnitude() <= EPS_L * EPS_L)
		{
			continue;
		}

		const Fmatrix& BoneXform = Kinematics->LL_GetBoneInstance(Bone).mTransform;

		Fvector AxisModel;
		BoneXform.transform_dir(AxisModel, AxisLocal);
		const float LengthSquared = AxisModel.square_magnitude();
		if (!(LengthSquared > EPS_L * EPS_L) || !std::isfinite(LengthSquared))
		{
			continue;
		}
		AxisModel.mul(1.f / std::sqrt(LengthSquared));

		Fmatrix Delta;
		Delta.rotation(AxisModel, State.Angle);
		Fvector RotatedOrigin;
		Delta.transform_dir(RotatedOrigin, BoneXform.c);
		Delta.c.sub(BoneXform.c, RotatedOrigin);

		PlayerHudIK::TransformBone(Kinematics, Bone, Delta);
	}
}

void CCarDriverHands::BuildFingerAxes()
{
	FingerBoneAxis.clear();
	if (Kinematics == nullptr)
	{
		return;
	}

	const u16 BoneCount = Kinematics->LL_BoneCount();
	if (BindPose.size() < BoneCount)
	{
		return;
	}

	FingerBoneAxis.resize(BoneCount);
	for (Fvector& Axis : FingerBoneAxis)
	{
		Axis.set(0.f, 0.f, 0.f);
	}

	xr_vector<Fvector> FingerRootAxis(BoneCount);
	for (Fvector& Axis : FingerRootAxis)
	{
		Axis.set(0.f, 0.f, 0.f);
	}

	for (u16 Bone = 0; Bone < BoneCount; ++Bone)
	{
		if (Bone >= FingerBoneRoot.size())
		{
			break;
		}

		const u16 Root = FingerBoneRoot[Bone];
		if (Root == BI_NONE || Root >= FingerRootAxis.size() || Root >= FingerBoneGroup.size())
		{
			continue;
		}
		if (FingerRootAxis[Root].magnitude() > EPS_L)
		{
			continue;
		}

		const u8 RootState = FingerBoneGroup[Root];
		if (RootState == NoFingerGroup)
		{
			continue;
		}

		const SFingerBend& State = FingerState[RootState / FingerGroupCount][RootState % FingerGroupCount];
		const Fmatrix& RootXform = BindPose[Root];
		RootXform.transform_dir(FingerRootAxis[Root], State.Axis);
		if (FingerRootAxis[Root].magnitude() > EPS_L)
		{
			FingerRootAxis[Root].normalize();
		}
		else
		{
			FingerRootAxis[Root].set(0.f, 0.f, 0.f);
		}
	}

	// The middle and little fingers have their own root rolls in the model, so
	// using the same local axis on every finger tilts them sideways. Derive a
	// common palm normal from the index finger, then rebuild each finger's
	// hinge as palm_normal x finger_direction.
	for (u8 Hand = 0; Hand < 2; ++Hand)
	{
		// BI_NONE is not zero: a hand model without a finger group must leave
		// its slot empty instead of pointing at the skeleton root.
		u16 RootByGroup[FingerGroupCount];
		for (u16& Root : RootByGroup)
		{
			Root = BI_NONE;
		}
		for (u16 Bone = 0; Bone < BoneCount; ++Bone)
		{
			if (Bone >= FingerBoneGroup.size() || Bone >= FingerBoneRoot.size())
			{
				break;
			}

			const u8 FingerStateIdx = FingerBoneGroup[Bone];
			if (FingerStateIdx == NoFingerGroup || FingerStateIdx / FingerGroupCount != Hand)
			{
				continue;
			}

			const u8 Group = FingerStateIdx % FingerGroupCount;
			if (Group == 0)
			{
				continue;
			}

			const u16 Root = FingerBoneRoot[Bone];
			if (Root == Bone)
			{
				RootByGroup[Group] = Root;
			}
		}

		if (Profile.Active && Profile.FingerAxisExplicit[Hand])
		{
			// The profile supplies the local curl axis for all finger groups.
			continue;
		}

		const u16 IndexRoot = RootByGroup[1];
		if (IndexRoot == BI_NONE || IndexRoot >= BindPose.size())
		{
			continue;
		}

		const auto BoneDirection = [&](u16 Root, Fvector& Dir)
		{
			if (Root == BI_NONE || Root >= BindPose.size())
			{
				return false;
			}

			const CBoneData& Data = Kinematics->LL_GetData(Root);
			if (Data.children.empty())
			{
				return false;
			}

			const u16 Child = Data.children.front()->GetSelfID();
			if (Child == BI_NONE || Child >= BindPose.size())
			{
				return false;
			}

			Dir.sub(BindPose[Child].c, BindPose[Root].c);
			if (Dir.magnitude() <= EPS_L)
			{
				return false;
			}
			Dir.normalize();
			return true;
		};

		Fvector IndexDir;
		Fvector IndexHinge = FingerRootAxis[IndexRoot];
		if (!BoneDirection(IndexRoot, IndexDir) || IndexHinge.magnitude() <= EPS_L)
		{
			continue;
		}

		IndexHinge.mad(IndexDir, -IndexHinge.dotproduct(IndexDir));
		if (IndexHinge.magnitude() <= EPS_L)
		{
			continue;
		}
		IndexHinge.normalize();

		Fvector PalmNormal;
		PalmNormal.crossproduct(IndexDir, IndexHinge);
		if (PalmNormal.magnitude() <= EPS_L)
		{
			continue;
		}
		PalmNormal.normalize();

		for (u8 Group = 1; Group < FingerGroupCount; ++Group)
		{
			const u16 Root = RootByGroup[Group];
			Fvector Dir;
			if (Root == BI_NONE || !BoneDirection(Root, Dir))
			{
				continue;
			}

			Fvector Hinge;
			Hinge.crossproduct(PalmNormal, Dir);
			if (Hinge.magnitude() <= EPS_L)
			{
				continue;
			}
			Hinge.normalize();
			if (Hinge.dotproduct(IndexHinge) < 0.f)
			{
				Hinge.mul(-1.f);
			}
			FingerRootAxis[Root] = Hinge;
		}
	}

	// Express the chain's model-space curl axis in each segment's own bind
	// frame. At runtime it follows the parent bend instead of staying fixed in
	// model space.
	for (u16 Bone = 0; Bone < BoneCount; ++Bone)
	{
		if (Bone >= FingerBoneRoot.size() || Bone >= BindPose.size())
		{
			break;
		}

		const u16 Root = FingerBoneRoot[Bone];
		if (Root == BI_NONE || Root >= FingerRootAxis.size())
		{
			continue;
		}
		if (FingerRootAxis[Root].magnitude() <= EPS_L)
		{
			continue;
		}

		Fmatrix BindInv;
		BindInv.invert(BindPose[Bone]);
		BindInv.transform_dir(FingerBoneAxis[Bone], FingerRootAxis[Root]);
		if (FingerBoneAxis[Bone].magnitude() > EPS_L)
		{
			FingerBoneAxis[Bone].normalize();
		}
		else
		{
			FingerBoneAxis[Bone].set(0.f, 0.f, 0.f);
		}
	}
}

void CCarDriverHands::ResolveThumbAxes(const Fmatrix& Mirror)
{
	if (Kinematics == nullptr ||
		LeftThumbRoot == BI_NONE || RightThumbRoot == BI_NONE ||
		LeftThumbRoot >= BindPose.size() || RightThumbRoot >= BindPose.size())
	{
		return;
	}

	Fmatrix ThumbLeft = BindPose[LeftThumbRoot];
	ThumbLeft.c.set(0.f, 0.f, 0.f);
	Fmatrix ThumbRight = BindPose[RightThumbRoot];
	ThumbRight.c.set(0.f, 0.f, 0.f);
	Fmatrix ThumbLeftInv;
	ThumbLeftInv.invert(ThumbLeft);
	Fmatrix ThumbRightInv;
	ThumbRightInv.invert(ThumbRight);

	const auto SetLocalAxis = [this](u8 Hand, const Fmatrix& RootInv, const Fvector& ModelAxis)
	{
		Fvector Local;
		RootInv.transform_dir(Local, ModelAxis);
		if (Local.magnitude() > EPS_L)
		{
			Local.normalize();
			FingerState[Hand][0].Axis = Local;
		}
	};

	const bool LeftExplicit = Profile.Active && Profile.ThumbAxisExplicit[0];
	const bool RightExplicit = Profile.Active && Profile.ThumbAxisExplicit[1];
	if (LeftExplicit || RightExplicit)
	{
		// Both profile keys are authored in the common left thumb-root bind
		// frame. The left model axis is B_left * V_left; the right model axis
		// is the reflected pseudovector -Mirror * B_left * V_right. A key
		// omitted on one side reuses the other side's common direction, so
		// equal values produce a mirror-symmetric pair.
		const Fvector& LeftCommon = LeftExplicit ? Profile.ThumbAxis[0] : Profile.ThumbAxis[1];
		const Fvector& RightCommon = RightExplicit ? Profile.ThumbAxis[1] : Profile.ThumbAxis[0];

		Fvector LeftModel;
		ThumbLeft.transform_dir(LeftModel, LeftCommon);
		Fvector RightModel;
		ThumbLeft.transform_dir(RightModel, RightCommon);
		Fvector Mirrored;
		Mirror.transform_dir(Mirrored, RightModel);
		Mirrored.mul(-1.f);

		Fvector LeftLocal;
		ThumbLeftInv.transform_dir(LeftLocal, LeftModel);
		if (LeftLocal.magnitude() > EPS_L)
		{
			LeftLocal.normalize();
			FingerState[0][0].Axis = LeftLocal;
		}
		Fvector RightLocal;
		ThumbRightInv.transform_dir(RightLocal, Mirrored);
		if (RightLocal.magnitude() > EPS_L)
		{
			RightLocal.normalize();
			FingerState[1][0].Axis = RightLocal;
		}
		return;
	}

	// The thumb bones use a different local Z direction on the left and right
	// hand, and the built-in default is inverted on some imported rigs such as
	// Gunslinger. Derive the hinge from the bind chain itself: the normal of
	// the finger0 -> finger01 -> finger02 bend plane makes a positive angle
	// bend the thumb in the same direction as its authored bind bend (curl)
	// and a negative angle unbend it.
	const auto ThumbPlaneAxis = [this](u16 Root, Fvector& OutAxis) -> bool
	{
		if (Root == BI_NONE || Root >= BindPose.size())
		{
			return false;
		}

		const CBoneData& RootData = Kinematics->LL_GetData(Root);
		if (RootData.children.empty())
		{
			return false;
		}
		const u16 Middle = RootData.children.front()->GetSelfID();
		if (Middle == BI_NONE || Middle >= BindPose.size())
		{
			return false;
		}

		const CBoneData& MiddleData = Kinematics->LL_GetData(Middle);
		if (MiddleData.children.empty())
		{
			return false;
		}
		const u16 End = MiddleData.children.front()->GetSelfID();
		if (End == BI_NONE || End >= BindPose.size())
		{
			return false;
		}

		Fvector Dir01;
		Dir01.sub(BindPose[Middle].c, BindPose[Root].c);
		Fvector Dir12;
		Dir12.sub(BindPose[End].c, BindPose[Middle].c);
		if (Dir01.magnitude() <= EPS_L || Dir12.magnitude() <= EPS_L)
		{
			return false;
		}
		Dir01.normalize();
		Dir12.normalize();

		OutAxis.crossproduct(Dir01, Dir12);
		// A nearly straight bind chain has no reliable bend plane.
		constexpr float MinPlaneSin = 0.05f;
		if (OutAxis.magnitude() <= MinPlaneSin)
		{
			return false;
		}
		OutAxis.normalize();
		return true;
	};

	Fvector LeftModel = {0.f, 0.f, 0.f};
	Fvector RightModel = {0.f, 0.f, 0.f};
	const bool LeftAuto = ThumbPlaneAxis(LeftThumbRoot, LeftModel);
	const bool RightAuto = ThumbPlaneAxis(RightThumbRoot, RightModel);
	if (LeftAuto || RightAuto)
	{
		// Both sides normally provide their own bind bend plane; the normals
		// are mirror pseudovectors for a mirrored hand rig. If one chain is
		// missing or degenerate, derive that side through the neutral wheel
		// mirror plane like an explicit common profile axis.
		if (!LeftAuto)
		{
			Mirror.transform_dir(LeftModel, RightModel);
			LeftModel.mul(-1.f);
		}
		else if (!RightAuto)
		{
			Mirror.transform_dir(RightModel, LeftModel);
			RightModel.mul(-1.f);
		}

		SetLocalAxis(0, ThumbLeftInv, LeftModel);
		SetLocalAxis(1, ThumbRightInv, RightModel);
		return;
	}

	// Last-resort built-in fallback for a rig without a usable thumb chain:
	// mirror the right thumb's default local axis into the left root through
	// the neutral wheel plane.
	Fvector FallbackRightModel;
	ThumbRight.transform_dir(FallbackRightModel, FingerState[1][0].Axis);
	Fvector Mirrored;
	Mirror.transform_dir(Mirrored, FallbackRightModel);
	Mirrored.mul(-1.f);
	Fvector LeftLocal;
	ThumbLeftInv.transform_dir(LeftLocal, Mirrored);
	if (LeftLocal.magnitude() > EPS_L)
	{
		LeftLocal.normalize();
		FingerState[0][0].Axis = LeftLocal;
	}
}

void CCarDriverHands::ApplyShoulderWidth()
{
	if (ShoulderWidth <= 0.f)
	{
		return;
	}

	// Shoulder width is a model-space X distance between the upper-arm
	// roots. Translate the clavicles (their children carry the arms) so
	// the shoulders can be narrowed or widened independently of the hand
	// grips and the arm scale.
	const Fvector LeftRoot = Kinematics->LL_GetTransform(LeftIK[0]).c;
	const Fvector RightRoot = Kinematics->LL_GetTransform(RightIK[0]).c;
	const float CenterX = (LeftRoot.x + RightRoot.x) * 0.5f;
	const float HalfWidth = ShoulderWidth * 0.5f;
	const u16 LeftBone = LeftClavicle != BI_NONE ? LeftClavicle : LeftIK[0];
	const u16 RightBone = RightClavicle != BI_NONE ? RightClavicle : RightIK[0];

	Fmatrix Delta;
	Delta.identity();
	Delta.c.set((CenterX - HalfWidth) - LeftRoot.x, 0.f, 0.f);
	PlayerHudIK::TransformBone(Kinematics, LeftBone, Delta);

	Delta.identity();
	Delta.c.set((CenterX + HalfWidth) - RightRoot.x, 0.f, 0.f);
	PlayerHudIK::TransformBone(Kinematics, RightBone, Delta);
}

void CCarDriverHands::CalibrateHandOffsets(const Fmatrix& WheelNeutralInGrip, const char* CarSection)
{
	// Hand rotation offsets are authored in one common coordinate system:
	// the left hand's local frame. The right hand's local frame is mirrored,
	// so its local rotation is derived from the same common angles below.
	Fmatrix LeftCommonRot;
	if (LeftHandRotationExplicit)
	{
		LeftCommonRot.setXYZ(deg2rad(LeftHandRotation.x), deg2rad(LeftHandRotation.y), deg2rad(LeftHandRotation.z));
	}
	else if (RightHandRotationExplicit)
	{
		LeftCommonRot.setXYZ(deg2rad(RightHandRotation.x), deg2rad(RightHandRotation.y), deg2rad(RightHandRotation.z));
	}
	else
	{
		LeftCommonRot.identity();
	}

	Fmatrix RightCommonRot;
	if (RightHandRotationExplicit)
	{
		RightCommonRot.setXYZ(deg2rad(RightHandRotation.x), deg2rad(RightHandRotation.y), deg2rad(RightHandRotation.z));
	}
	else
	{
		RightCommonRot = LeftCommonRot;
	}

	Fmatrix LeftConfigRot = LeftCommonRot;

	Fmatrix HandRotLeft = Kinematics->LL_GetTransform(LeftIK[2]);
	HandRotLeft.c.set(0.f, 0.f, 0.f);
	Fmatrix HandRotRight = Kinematics->LL_GetTransform(RightIK[2]);
	HandRotRight.c.set(0.f, 0.f, 0.f);

	Fmatrix Mirror;
	Mirror.identity();
	Mirror.i.x = -1.f;

	// Mirror about the wheel's neutral left-right plane, not the hands
	// model X axis: on an offset or tilted wheel those differ.
	Fvector Normal = WheelNeutralInGrip.i;
	if (Normal.magnitude() > EPS_L)
	{
		Normal.normalize();
		const float nx = Normal.x;
		const float ny = Normal.y;
		const float nz = Normal.z;
		Mirror._11 = 1.f - 2.f * nx * nx;
		Mirror._12 = -2.f * nx * ny;
		Mirror._13 = -2.f * nx * nz;
		Mirror._21 = -2.f * ny * nx;
		Mirror._22 = 1.f - 2.f * ny * ny;
		Mirror._23 = -2.f * ny * nz;
		Mirror._31 = -2.f * nz * nx;
		Mirror._32 = -2.f * nz * ny;
		Mirror._33 = 1.f - 2.f * nz * nz;
	}

	Fmatrix LeftInv;
	LeftInv.invert(HandRotLeft);
	Fmatrix RightInv;
	RightInv.invert(HandRotRight);

	Fmatrix RightConfigRot;

	// Convert the common rotation into the right hand's local frame:
	// C_right = B_right * M * B_left^-1 * C_common * B_left * M * B_right^-1.
	// Fmatrix::mul_43(A, B) computes B * A, so the operands are passed in
	// the reverse order.
	Fmatrix Temp;
	Temp.mul_43(Mirror, HandRotRight);           // B_right * M
	Fmatrix Temp2;
	Temp2.mul_43(LeftInv, Temp);                 // Temp * B_left^-1
	Fmatrix Temp3;
	Temp3.mul_43(RightCommonRot, Temp2);         // Temp2 * C_common
	Temp.mul_43(HandRotLeft, Temp3);             // Temp3 * B_left
	Fmatrix Temp4;
	Temp4.mul_43(Mirror, Temp);                  // Temp * M
	RightConfigRot.mul_43(RightInv, Temp4);      // Temp4 * B_right^-1

	// Reference anatomical calibration. The car rotations are authored for the
	// stock hand model, so convert them to the stock model-space render, map the
	// bind geometry through the constant anatomical rotation, and convert the
	// result back to the alternative hand bone axes. The right stock render
	// keeps the same wheel-plane mirror conversion as the stock path.
	const Fmatrix StockBind = StockHandBindRotation(true);
	Fmatrix StockBindInverse;
	StockBindInverse.invert(StockBind);
	const Fmatrix StockRenderLeft = MultiplyRow(MultiplyRow(StockBindInverse, LeftCommonRot), StockBind);
	const Fmatrix StockRenderRightBase = MultiplyRow(MultiplyRow(StockBindInverse, RightCommonRot), StockBind);
	const Fmatrix StockRenderRight = MultiplyRow(MultiplyRow(Mirror, StockRenderRightBase), Mirror);

	Fmatrix LeftCalibration = Fidentity;
	Fmatrix RightCalibration = Fidentity;
	bool CalibrateLeft = false;
	bool CalibrateRight = false;
	if (Profile.Active)
	{
		const auto ResolveCalibration = [this](u8 Hand, Fmatrix& Calibration, bool& Calibrate)
		{
			const bool Auto = Profile.AnatomicalCalibration &&
				(Hand == 0 ? AutoAnatomyRotationValid[0] : AutoAnatomyRotationValid[1]);
			if (Auto)
			{
				Calibration = Hand == 0 ? AutoAnatomyRotation[0] : AutoAnatomyRotation[1];
				Calibrate = true;
			}

			const bool ExplicitEnabled = Hand == 0 ? Profile.LeftHandAnatomyRotationEnabled : Profile.RightHandAnatomyRotationEnabled;
			const Fvector& ExplicitValue = Hand == 0 ? Profile.LeftHandAnatomyRotation : Profile.RightHandAnatomyRotation;
			if (!ExplicitEnabled || ExplicitValue.magnitude() <= EPS_L)
			{
				return;
			}

			Fmatrix Explicit;
			Explicit.setXYZ(deg2rad(ExplicitValue.x), deg2rad(ExplicitValue.y), deg2rad(ExplicitValue.z));
			if (Calibrate)
			{
				// Explicit anatomy rotation is a correction after the automatic
				// calibration: P = P_auto * Delta in the row-vector order.
				Calibration = MultiplyRow(Calibration, Explicit);
			}
			else
			{
				// With automatic calibration off or unavailable the correction is
				// relative to the identity calibration: P = Delta.
				Calibration = Explicit;
				Calibrate = true;
			}
		};
		ResolveCalibration(0, LeftCalibration, CalibrateLeft);
		ResolveCalibration(1, RightCalibration, CalibrateRight);
	}

	// Car-authored gear lever rotations are expressed in the stock hand
	// bone's local axes. For a calibrated hand, convert them from stock local
	// axes into the calibrated hand's local axes through
	// Q = HandRot * Calibration * StockBind^-1, so the anatomical hand pose
	// on the lever matches the stock pose instead of inheriting the
	// alternative model's local axes. Keep the legacy local formula for
	// uncalibrated hands.
	for (u8 Hand = 0; Hand < 2; ++Hand)
	{
		GearRotationFrame[Hand].identity();
		GearRotationFrameInverse[Hand].identity();
		GearRotationFrameValid[Hand] = false;
		const bool Calibrate = Hand == 0 ? CalibrateLeft : CalibrateRight;
		if (!Calibrate)
		{
			continue;
		}
		const Fmatrix& HandRot = Hand == 0 ? HandRotLeft : HandRotRight;
		const Fmatrix& Calibration = Hand == 0 ? LeftCalibration : RightCalibration;
		Fmatrix StockBindInv;
		StockBindInv.invert(StockHandBindRotation(Hand == 0));
		const Fmatrix CalibratedBind = MultiplyRow(HandRot, Calibration);
		GearRotationFrame[Hand] = MultiplyRow(CalibratedBind, StockBindInv);
		GearRotationFrameInverse[Hand].invert(GearRotationFrame[Hand]);
		GearRotationFrameValid[Hand] = true;
	}

	// The gear lever keeps the selected hand's authored local orientation
	// instead of taking the lever bone's arbitrary axes. This is the same
	// local rotation the hand has on the wheel at its neutral position.
	if (CalibrateLeft)
	{
		LeftNeutralLocalRot = MultiplyRow(HandRotLeft, MultiplyRow(LeftCalibration, StockRenderLeft));
	}
	else
	{
		LeftNeutralLocalRot = Kinematics->LL_GetTransform(LeftIK[2]);
		LeftNeutralLocalRot.c.set(0.f, 0.f, 0.f);
		LeftNeutralLocalRot.mulB_43(LeftConfigRot);
	}

	if (CalibrateRight)
	{
		RightNeutralLocalRot = MultiplyRow(HandRotRight, MultiplyRow(RightCalibration, StockRenderRight));
	}
	else
	{
		RightNeutralLocalRot = Kinematics->LL_GetTransform(RightIK[2]);
		RightNeutralLocalRot.c.set(0.f, 0.f, 0.f);
		RightNeutralLocalRot.mulB_43(RightConfigRot);
	}

	// The same authored wrists, expressed in wheel space for steering.
	Fmatrix GripToWheel;
	GripToWheel.invert(WheelNeutralInGrip);
	GripToWheel.c.set(0.f, 0.f, 0.f);
	LeftHandOffset.mul_43(GripToWheel, LeftNeutralLocalRot);
	RightHandOffset.mul_43(GripToWheel, RightNeutralLocalRot);

	// Wheel-space profile rotations are applied only to the steering target.
	// They are expressed in the neutral wheel's local frame, so the same
	// angles keep working when a car tilts or resizes its wheel. They are a
	// residual after the anatomical calibration and leave the neutral local
	// rotations above untouched, which keeps the lever pose separate.
	if (Profile.Active)
	{
		if (Profile.LeftHandRotationAddEnabled)
		{
			Fmatrix Add;
			Add.setXYZ(deg2rad(Profile.LeftHandRotationAdd.x), deg2rad(Profile.LeftHandRotationAdd.y), deg2rad(Profile.LeftHandRotationAdd.z));
			LeftHandOffset.mulA_43(Add);
		}
		if (Profile.RightHandRotationAddEnabled)
		{
			Fmatrix Add;
			Add.setXYZ(deg2rad(Profile.RightHandRotationAdd.x), deg2rad(Profile.RightHandRotationAdd.y), deg2rad(Profile.RightHandRotationAdd.z));
			RightHandOffset.mulA_43(Add);
		}
	}

	// Resolve the passive steering twist axes into the neutral wheel-local
	// frame after all hand offsets are known. The raw axes are authored in the
	// anatomical wrist rotation frame: X across the palm (bend up/down), Y
	// along the palm normal (side bend) and Z from the wrist to the finger
	// roots (twist around its own axis). WristFrame holds those axes in
	// hand-local coordinates; HandOffset then maps them to wheel-local. The
	// combined transform maps the configured axis to the wheel-local axis
	// around which the same local twist is produced. A side without a
	// nonzero explicit axis mirrors the other side's wheel-local X; with
	// neither side set, both keep the wheel-space +Z default. Zero or
	// near-zero explicit axes count as unspecified.
	Fmatrix LeftWristToWheel = LeftHandOffset;
	Fmatrix RightWristToWheel = RightHandOffset;
	const char* FingerNames[2][4] = {
		{"bip01_l_finger1", "bip01_l_finger2", "bip01_l_finger3", "bip01_l_finger4"},
		{"bip01_r_finger1", "bip01_r_finger2", "bip01_r_finger3", "bip01_r_finger4"}};
	for (u8 Hand = 0; Hand < 2; ++Hand)
	{
		const u16 HandBone = Hand == 0 ? LeftIK[2] : RightIK[2];
		const Fmatrix& HandOffset = Hand == 0 ? LeftHandOffset : RightHandOffset;
		Fmatrix AnatomyFrame;
		Fvector AnchorLocal;
		if (!BuildHandAnatomyFrame(Kinematics, BindPose, HandBone,
			FingerNames[Hand][0], FingerNames[Hand][1], FingerNames[Hand][2], FingerNames[Hand][3], AnatomyFrame, AnchorLocal))
		{
			Msg("! [%s] driver hands: %s wrist twist axis needs finger reference bones, using hand axes",
				CarSection, Hand == 0 ? "left" : "right");
			continue;
		}

		Fmatrix HandRotation = BindPose[HandBone];
		HandRotation.c.set(0.f, 0.f, 0.f);
		Fmatrix HandInverse;
		HandInverse.invert(HandRotation);
		Fvector AcrossLocal;
		Fvector NormalLocal;
		Fvector DistalLocal;
		HandInverse.transform_dir(AcrossLocal, AnatomyFrame.j);
		HandInverse.transform_dir(NormalLocal, AnatomyFrame.k);
		HandInverse.transform_dir(DistalLocal, AnatomyFrame.i);
		if (AcrossLocal.magnitude() <= EPS_L || NormalLocal.magnitude() <= EPS_L || DistalLocal.magnitude() <= EPS_L)
		{
			Msg("! [%s] driver hands: %s wrist twist axis needs finger reference bones, using hand axes",
				CarSection, Hand == 0 ? "left" : "right");
			continue;
		}
		AcrossLocal.normalize();
		NormalLocal.normalize();
		DistalLocal.normalize();
		const Fmatrix WristFrame = MakeBasisRotation(AcrossLocal, NormalLocal, DistalLocal);
		Fmatrix& WristToWheel = Hand == 0 ? LeftWristToWheel : RightWristToWheel;
		WristToWheel = MultiplyRow(WristFrame, HandOffset);
	}

	const auto ResolveWheelTwistAxis = [](const Fvector& Source, const Fmatrix* Transform, Fvector& Out)
	{
		if (Source.magnitude() <= EPS_L)
		{
			return false;
		}
		Fvector Converted = Source;
		if (Transform != nullptr)
		{
			Transform->transform_dir(Converted, Source);
		}
		Converted.normalize_safe();
		if (Converted.magnitude() <= EPS_L)
		{
			return false;
		}
		Out = Converted;
		return true;
	};

	Fvector LeftResolved = {0.f, 0.f, 0.f};
	Fvector RightResolved = {0.f, 0.f, 0.f};
	const bool LeftAxisValid = LeftSteerTwistAxisExplicit && ResolveWheelTwistAxis(LeftSteerTwistAxis, &LeftWristToWheel, LeftResolved);
	const bool RightAxisValid = RightSteerTwistAxisExplicit && ResolveWheelTwistAxis(RightSteerTwistAxis, &RightWristToWheel, RightResolved);
	if (LeftAxisValid && RightAxisValid)
	{
		LeftSteerTwistAxis = LeftResolved;
		RightSteerTwistAxis = RightResolved;
	}
	else if (LeftAxisValid)
	{
		LeftSteerTwistAxis = LeftResolved;
		RightSteerTwistAxis = LeftResolved;
		RightSteerTwistAxis.x = -RightSteerTwistAxis.x;
	}
	else if (RightAxisValid)
	{
		RightSteerTwistAxis = RightResolved;
		LeftSteerTwistAxis = RightResolved;
		LeftSteerTwistAxis.x = -LeftSteerTwistAxis.x;
	}
	else
	{
		LeftSteerTwistAxis.set(0.f, 0.f, 1.f);
		RightSteerTwistAxis.set(0.f, 0.f, 1.f);
	}

	// Resolve the thumb hinge axes against the neutral wheel mirror plane.
	ResolveThumbAxes(Mirror);

	// The thumb axes may have been mirrored during calibration, so rebuild
	// the cached finger hinges with the final axes.
	BuildFingerAxes();

	if (RegripDebug)
	{
		Msg("* [%s] driver hands twist axes: left=(%.3f, %.3f, %.3f) right=(%.3f, %.3f, %.3f)",
			CarSection,
			LeftSteerTwistAxis.x, LeftSteerTwistAxis.y, LeftSteerTwistAxis.z,
			RightSteerTwistAxis.x, RightSteerTwistAxis.y, RightSteerTwistAxis.z);
		Msg("* [%s] driver hands wrist axes: left bend=(%.3f, %.3f, %.3f) side=(%.3f, %.3f, %.3f) twist=(%.3f, %.3f, %.3f) right bend=(%.3f, %.3f, %.3f) side=(%.3f, %.3f, %.3f) twist=(%.3f, %.3f, %.3f)",
			CarSection,
			LeftWristToWheel.i.x, LeftWristToWheel.i.y, LeftWristToWheel.i.z,
			LeftWristToWheel.j.x, LeftWristToWheel.j.y, LeftWristToWheel.j.z,
			LeftWristToWheel.k.x, LeftWristToWheel.k.y, LeftWristToWheel.k.z,
			RightWristToWheel.i.x, RightWristToWheel.i.y, RightWristToWheel.i.z,
			RightWristToWheel.j.x, RightWristToWheel.j.y, RightWristToWheel.j.z,
			RightWristToWheel.k.x, RightWristToWheel.k.y, RightWristToWheel.k.z);
		Msg("* [%s] driver hands thumb axes: left=(%.3f, %.3f, %.3f) right=(%.3f, %.3f, %.3f)",
			CarSection,
			FingerState[0][0].Axis.x, FingerState[0][0].Axis.y, FingerState[0][0].Axis.z,
			FingerState[1][0].Axis.x, FingerState[1][0].Axis.y, FingerState[1][0].Axis.z);
		const auto ThumbModelAxis = [this](u16 Root, const Fvector& LocalAxis)
		{
			Fvector Model = {0.f, 0.f, 0.f};
			if (Root != BI_NONE && Root < BindPose.size())
			{
				Fmatrix Bind = BindPose[Root];
				Bind.c.set(0.f, 0.f, 0.f);
				Bind.transform_dir(Model, LocalAxis);
				if (Model.magnitude() > EPS_L)
				{
					Model.normalize();
				}
			}
			return Model;
		};
		const Fvector LeftThumbModel = ThumbModelAxis(LeftThumbRoot, FingerState[0][0].Axis);
		const Fvector RightThumbModel = ThumbModelAxis(RightThumbRoot, FingerState[1][0].Axis);
		Msg("* [%s] driver hands thumb model axes: left=(%.3f, %.3f, %.3f) right=(%.3f, %.3f, %.3f)",
			CarSection,
			LeftThumbModel.x, LeftThumbModel.y, LeftThumbModel.z,
			RightThumbModel.x, RightThumbModel.y, RightThumbModel.z);
		Fvector LeftHandEuler;
		LeftCommonRot.getXYZ(LeftHandEuler);
		Fvector RightHandEuler;
		RightCommonRot.getXYZ(RightHandEuler);
		Msg("* [%s] driver hands rotation (common): left=(%.2f, %.2f, %.2f) right=(%.2f, %.2f, %.2f)",
			CarSection,
			rad2deg(LeftHandEuler.x), rad2deg(LeftHandEuler.y), rad2deg(LeftHandEuler.z),
			rad2deg(RightHandEuler.x), rad2deg(RightHandEuler.y), rad2deg(RightHandEuler.z));

		Fvector LeftCalibrationEuler = {0.f, 0.f, 0.f};
		Fvector RightCalibrationEuler = {0.f, 0.f, 0.f};
		if (CalibrateLeft)
		{
			LeftCalibration.getXYZ(LeftCalibrationEuler);
		}
		if (CalibrateRight)
		{
			RightCalibration.getXYZ(RightCalibrationEuler);
		}
		const auto AnatomyRotationMode = [this](u8 Hand) -> const char*
		{
			const bool Auto = Profile.AnatomicalCalibration &&
				(Hand == 0 ? AutoAnatomyRotationValid[0] : AutoAnatomyRotationValid[1]);
			const bool ExplicitEnabled = Hand == 0 ? Profile.LeftHandAnatomyRotationEnabled : Profile.RightHandAnatomyRotationEnabled;
			const Fvector& ExplicitValue = Hand == 0 ? Profile.LeftHandAnatomyRotation : Profile.RightHandAnatomyRotation;
			const bool Explicit = ExplicitEnabled && ExplicitValue.magnitude() > EPS_L;
			if (Auto && Explicit)
			{
				return "auto+explicit";
			}
			if (Auto)
			{
				return "auto";
			}
			return Explicit ? "explicit" : "off";
		};
		const char* LeftCalibrationMode = AnatomyRotationMode(0);
		const char* RightCalibrationMode = AnatomyRotationMode(1);
		Msg("* [%s] driver hands anatomy: left=%s rotation=(%.3f, %.3f, %.3f) right=%s rotation=(%.3f, %.3f, %.3f)",
			CarSection,
			LeftCalibrationMode,
			rad2deg(LeftCalibrationEuler.x), rad2deg(LeftCalibrationEuler.y), rad2deg(LeftCalibrationEuler.z),
			RightCalibrationMode,
			rad2deg(RightCalibrationEuler.x), rad2deg(RightCalibrationEuler.y), rad2deg(RightCalibrationEuler.z));
		Msg("* [%s] driver hands gear frame: left=%s right=%s",
			CarSection,
			GearRotationFrameValid[0] ? "calibrated" : "local",
			GearRotationFrameValid[1] ? "calibrated" : "local");

		const auto AnatomyPositionMode = [this](u8 Hand) -> const char*
		{
			const bool Auto = Profile.AnatomicalPositionCalibration && AutoAnatomyAnchorValid[Hand];
			const bool ExplicitEnabled = Hand == 0 ? Profile.LeftHandAnatomyPositionEnabled : Profile.RightHandAnatomyPositionEnabled;
			const Fvector& ExplicitValue = Hand == 0 ? Profile.LeftHandAnatomyPosition : Profile.RightHandAnatomyPosition;
			const bool Explicit = ExplicitEnabled && ExplicitValue.magnitude() > EPS_L;
			if (Auto && Explicit)
			{
				return "auto+explicit";
			}
			if (Auto)
			{
				return "auto";
			}
			return Explicit ? "explicit" : "off";
		};
		const float LeftAnchor = AutoAnatomyAnchorValid[0] ? AutoAnatomyAnchor[0].magnitude() * Scale : 0.f;
		const float RightAnchor = AutoAnatomyAnchorValid[1] ? AutoAnatomyAnchor[1].magnitude() * Scale : 0.f;
		Msg("* [%s] driver hands anatomy position: left=%s offset=(%.4f, %.4f, %.4f) anchor=(%.4f, %.4f) right=%s offset=(%.4f, %.4f, %.4f) anchor=(%.4f, %.4f) scale=(%.3f, %.3f)",
			CarSection,
			AnatomyPositionMode(0),
			AnatomyPosition[0].x, AnatomyPosition[0].y, AnatomyPosition[0].z,
			StockHandAnchorLength(true) * BaseScale, LeftAnchor,
			AnatomyPositionMode(1),
			AnatomyPosition[1].x, AnatomyPosition[1].y, AnatomyPosition[1].z,
			StockHandAnchorLength(false) * BaseScale, RightAnchor,
			BaseScale, Scale);

		const auto NormalizedOrZero = [](const Fvector& Axis)
		{
			Fvector Result = Axis;
			if (Result.magnitude() > EPS_L)
			{
				Result.normalize();
			}
			else
			{
				Result.set(0.f, 0.f, 0.f);
			}
			return Result;
		};
		const Fvector WheelNormal = NormalizedOrZero(WheelNeutralInGrip.k);
		const Fvector MirrorNormal = NormalizedOrZero(WheelNeutralInGrip.i);
		Msg("* [%s] driver hands wheel neutral: i=(%.4f, %.4f, %.4f) j=(%.4f, %.4f, %.4f) k=(%.4f, %.4f, %.4f) normal=(%.4f, %.4f, %.4f) mirror=(%.4f, %.4f, %.4f)",
			CarSection,
			WheelNeutralInGrip.i.x, WheelNeutralInGrip.i.y, WheelNeutralInGrip.i.z,
			WheelNeutralInGrip.j.x, WheelNeutralInGrip.j.y, WheelNeutralInGrip.j.z,
			WheelNeutralInGrip.k.x, WheelNeutralInGrip.k.y, WheelNeutralInGrip.k.z,
			WheelNormal.x, WheelNormal.y, WheelNormal.z,
			MirrorNormal.x, MirrorNormal.y, MirrorNormal.z);
		Msg("* [%s] driver hands wheel add: rot_left=(%.3f, %.3f, %.3f) rot_right=(%.3f, %.3f, %.3f) pos_left=(%.4f, %.4f, %.4f) pos_right=(%.4f, %.4f, %.4f)",
			CarSection,
			Profile.LeftHandRotationAdd.x, Profile.LeftHandRotationAdd.y, Profile.LeftHandRotationAdd.z,
			Profile.RightHandRotationAdd.x, Profile.RightHandRotationAdd.y, Profile.RightHandRotationAdd.z,
			Profile.LeftHandPositionAdd.x, Profile.LeftHandPositionAdd.y, Profile.LeftHandPositionAdd.z,
			Profile.RightHandPositionAdd.x, Profile.RightHandPositionAdd.y, Profile.RightHandPositionAdd.z);
		Msg("* [%s] driver hands wheel grips: left_angle=%.2f left_radius=%.4f left_z=%.4f right_angle=%.2f right_radius=%.4f right_z=%.4f",
			CarSection,
			rad2deg(LeftState.HomeAngle), LeftState.Radius, LeftState.Z,
			rad2deg(RightState.HomeAngle), RightState.Radius, RightState.Z);
	}

	IKInitialized = true;
}

s8 CCarDriverHands::SignOf(float Value)
{
	return (Value > 0.f) ? 1 : ((Value < 0.f) ? -1 : 0);
}

u8 CCarDriverHands::GetLowerHand(float WheelAngle) const
{
	// Each hand has a fixed crossing direction on its authored regrip path:
	// a hand on the left half of the rim moves clockwise, a hand on the right
	// half moves counter-clockwise. For the path to end where it started, that
	// direction must oppose the wheel turn. If it agrees with the turn, the
	// hand travels with the wheel and the wrist rolls through an extra full
	// turn, which breaks and twists the arm.
	const auto CrossesClockwise = [](float HomeAngle)
	{
		return angle_normalize_signed(PI * 0.5f - HomeAngle) < 0.f;
	};

	const bool LeftClockwise = CrossesClockwise(LeftState.HomeAngle);
	const bool RightClockwise = CrossesClockwise(RightState.HomeAngle);
	if (WheelAngle != 0.f && LeftClockwise != RightClockwise)
	{
		const bool WantClockwise = WheelAngle > 0.f;
		return (LeftClockwise == WantClockwise) ? HandLeft : HandRight;
	}

	// Both grips are on the same half of the rim, or the wheel is level: use
	// the hand that is lower on the turned wheel. Compare the current positions
	// rather than the home grips, and treat a small authored height difference
	// (a grip authored a centimetre lower) as a tie instead of letting it
	// decide every turn.
	const float LeftHeight = sinf(LeftState.HomeAngle + WheelAngle);
	const float RightHeight = sinf(RightState.HomeAngle + WheelAngle);

	// The value is a sine of the rim angle, about 6 degrees.
	constexpr float LevelTolerance = 0.1f;
	if (fabsf(LeftHeight - RightHeight) > LevelTolerance)
	{
		return (LeftHeight < RightHeight) ? HandLeft : HandRight;
	}

	return (WheelAngle > 0.f) ? HandLeft : HandRight;
}

u8 CCarDriverHands::GetUpperHand(float WheelAngle) const
{
	if (ActiveHand != HandNone)
	{
		return u8(3 - ActiveHand);
	}

	// The gear lever can clear the active hand while the other one keeps its
	// second grip.
	return (SecondHand != HandNone) ? SecondHand : u8(3 - GetLowerHand(WheelAngle));
}

float CCarDriverHands::GetSecondRegripPhase() const
{
	return SecondProgress * SecondProgress * (3.f - 2.f * SecondProgress);
}

float CCarDriverHands::GetSteerTwistScale(float WheelAngle) const
{
	// The wrist twist grows from the configured start angle to full lock. The
	// finger release uses the same scale so the hand opens together with the
	// wrist instead of snapping at the end of the turn.
	const float AbsWheelAngle = fabsf(WheelAngle);
	const float TwistStartRad = deg2rad(SteerTwistStart);
	if (fabsf(SteerTwist) <= EPS_L || AbsWheelAngle <= TwistStartRad || PI <= TwistStartRad)
	{
		return 0.f;
	}

	return std::clamp((AbsWheelAngle - TwistStartRad) / (PI - TwistStartRad), 0.f, 1.f);
}

float CCarDriverHands::GetRegripTarget(float WheelAngle) const
{
	const float TriggerRad = deg2rad(RegripTrigger);
	const float EndRad = deg2rad(RegripEnd);
	if (!RegripEnabled || EndRad <= TriggerRad)
	{
		return 0.f;
	}

	return std::clamp((fabsf(WheelAngle) - TriggerRad) / (EndRad - TriggerRad), 0.f, 1.f);
}

bool CCarDriverHands::WheelHandInFlight() const
{
	// In the middle of the hand-over-hand path the hand is lifted off the rim.
	// The gear hand itself is excluded: it is allowed to leave for the lever
	// only while the other hand is a grip, and it is the other hand that must
	// not be in the air at that moment.
	const u8 GearHand = GearLeftHand ? HandLeft : HandRight;
	constexpr float FlightLow = 0.06f;
	constexpr float FlightHigh = 0.94f;
	if (SecondHand != HandNone && SecondHand != GearHand && SecondProgress < 1.f)
	{
		return true;
	}

	return ActiveHand != HandNone &&
		ActiveHand != GearHand &&
		Progress > FlightLow &&
		Progress < FlightHigh;
}

void CCarDriverHands::UpdateRegrip(float WheelAngle, const char* CarSection)
{
	// Regrip is a reversible path parameter driven by the wheel angle, not a
	// timed animation. If the wheel stops the hand stops; if the wheel returns
	// the hand goes back along the same path. EndRad is both the point where
	// the forward move finishes and where the return move starts.
	float TargetProgress = GetRegripTarget(WheelAngle);

	const s8 WheelSign = SignOf(WheelAngle);

	const u8 LowerHand = (SecondHand != HandNone) ? u8(3 - SecondHand) : GetLowerHand(WheelAngle);

	// The wheel crossed the centre. The previous hand must return to its home
	// grip before the other hand can start; keep it active until the lag
	// brings the phase back to zero.
	if (ActiveHand != HandNone && WheelSign != 0 && ActiveSign != 0 && WheelSign != ActiveSign)
	{
		TargetProgress = 0.f;
	}

	// The gear lever has priority over the gear hand's regrip while the hand is
	// actually on the lever. The hand departs only once the blend starts, so a
	// trip still waiting at the rim leaves the regrip untouched.
	const u8 GearHand = GearLeftHand ? HandLeft : HandRight;
	const bool GearHold = GearActive && GearOffWheel && !GearReturning;
	if (GearHold)
	{
		if (ActiveHand == GearHand)
		{
			ActiveHand = HandNone;
			ActiveSign = 0;
			Progress = 0.f;
		}
	}

	// On the way back from the lever the hand should land on the grip it would
	// have on the turned wheel, not on its home grip followed by a second
	// regrip. If the gear hand is the lower hand, select it and snap its phase
	// to the wheel-angle target for the return blend.
	bool SnapGearReturn = false;
	if (GearActive && GearReturning &&
		(ActiveHand == HandNone || ActiveHand == GearHand) &&
		LowerHand == GearHand && WheelSign != 0 && TargetProgress > 0.f)
	{
		ActiveHand = GearHand;
		ActiveSign = WheelSign;
		SnapGearReturn = true;
	}

	// Only one hand may be off the wheel. While the lever hand is away, a
	// wheel hand that is resting on the rim keeps the grip it had when the
	// lever hand left: its phase is frozen instead of following the wheel, so
	// it stays on the rim. If the wheel then needs a real regrip, the lever
	// hand is recalled early and the frozen hand resumes only once it is back.
	// The returning gear hand was selected above, so it is not frozen here.
	// When the gear hand left from its own regrip there is no frozen grip of
	// the other hand to protect, so the recall is skipped: the trip ends by
	// itself.
	if (GearActive && GearOffWheel && ActiveHand != GearHand)
	{
		constexpr float RecallGap = 0.2f;
		if (!GearTookActiveHand && !GearReturning &&
			fabsf(GetRegripTarget(WheelAngle) - Progress) > RecallGap)
		{
			GearReturning = true;
		}

		// A hand in the middle of a hand-over-hand move is not on the rim, so
		// freezing it would leave it hanging in the air with open fingers
		// until the lever hand returns. Only a hand that is already at a grip
		// is pinned; a moving hand finishes its move and lands.
		const bool WheelHandInAir = Progress > EPS_L && Progress < 1.f - EPS_L;
		if (!WheelHandInAir)
		{
			TargetProgress = Progress;
		}
	}

	// The phase lag drives the hand-over-hand move. The active hand is built
	// from a phase wheel transform below, so its grip points stay fixed in
	// world space even when the real wheel keeps turning under the hand.
	const float Dt = std::clamp(Device.fTimeDelta, 0.f, 0.1f);
	if (SnapGearReturn)
	{
		Progress = TargetProgress;
	}
	else
	{
		Progress = SmoothHandReleasePhase(Progress, TargetProgress, RegripLag, Dt);
	}

	if (Progress <= 0.f)
	{
		Progress = 0.f;
		ActiveHand = HandNone;
		ActiveSign = 0;
	}
	else if (ActiveHand == HandNone)
	{
		ActiveHand = LowerHand;
		ActiveSign = WheelSign;
	}

	UpdateSecondRegrip(WheelAngle, Dt);

	if (RegripDebug && ActiveHand != DebugHand)
	{
		DebugHand = ActiveHand;
		Msg("* [%s] driver hands: active=%s W=%.1f p=%.2f", CarSection, ActiveHand == HandLeft ? "left" : (ActiveHand == HandRight ? "right" : "none"), rad2deg(WheelAngle), Progress);
	}
}

void CCarDriverHands::UpdateSecondRegrip(float WheelAngle, float Dt)
{
	// The hand that stays on the rim during the first regrip turns with the
	// wheel, and its wrist twist is already at the limit at half a turn. Once
	// the first hand holds the rim again, this one returns to its own side.
	// The move is timed, so it always lands even if the steering lock is close
	// to the start angle.
	if (!RegripEnabled)
	{
		return;
	}

	const float AbsAngle = fabsf(WheelAngle);
	const s8 WheelSign = SignOf(WheelAngle);
	const float EndRad = deg2rad(RegripEnd);
	const float StartRad = EndRad + SecondRegripDelay;
	const float ReleaseRad = StartRad - SecondRegripHysteresis;
	const u8 GearHand = GearLeftHand ? HandLeft : HandRight;
	const bool GearAway = GearActive && GearOffWheel;

	if (SecondHand == HandNone)
	{
		if (AbsAngle < StartRad)
		{
			return;
		}

		const u8 Candidate = GetUpperHand(WheelAngle);
		if (GearAway && Candidate != GearHand)
		{
			// The rim needs the lever hand before this one can let go.
			GearReturning = true;
		}

		if (ActiveHand == HandNone || ActiveSign != WheelSign || Progress < 1.f)
		{
			return;
		}

		SecondHand = Candidate;
		SecondSign = WheelSign;
		SecondProgress = 0.f;
	}

	// The first hand starts back below EndRad, so on the way to the centre the
	// second one must be on its old grip by then however fast the wheel spins.
	const bool SameSide = SecondSign == WheelSign;
	const float Limit = SameSide ? std::clamp((AbsAngle - EndRad) / (ReleaseRad - EndRad), 0.f, 1.f) : 0.f;
	const float Target = (SameSide && AbsAngle >= ReleaseRad) ? 1.f : 0.f;
	if (GearAway && SecondHand == GearHand)
	{
		// The hand is on the lever: only its landing grip changes.
		SecondProgress = Target;
	}
	else
	{
		const float Step = Dt / SecondRegripTime;
		SecondProgress += std::clamp(Target - SecondProgress, -Step, Step);
		SecondProgress = std::min(SecondProgress, Limit);
	}

	if (Target <= 0.f && SecondProgress <= 0.f)
	{
		SecondHand = HandNone;
		SecondSign = 0;
		SecondProgress = 0.f;
	}
}

void CCarDriverHands::UpdateGearState(const char* CarSection, bool Switching, bool ReverseSwitching, float SwitchEnd, float WheelAngle, float Dt)
{
	if (GearBone == BI_NONE)
	{
		GearActive = false;
		GearReturning = false;
		GearStartPending = false;
		GearOffWheel = false;
		GearWaiting = false;
		GearShiftActive = false;
		GearShiftWasHeld = false;
		GearTookActiveHand = false;
		GearBlend = 0.f;
		return;
	}

	// In an automatic gearbox the hand only takes part in forward <-> reverse
	// changes; ordinary automatic up/down shifts keep it on the wheel.
	const bool GearSwitching = Switching && (!GearAuto || ReverseSwitching);

	// A real new press, not the still-held shift that already ran a trip.
	const bool ShiftPressed = GearSwitching && !GearShiftWasHeld;
	GearShiftWasHeld = GearSwitching;

	// GearSwitching is the start/hold trigger: it is lowered by the car after
	// transmission_switch_delay. The reported switch end already includes the
	// gear lever's start delay; GearHoldExtra adds the tail after the lever has
	// started.
	const bool ExtraHold =
		!GearSwitching &&
		GearActive &&
		!GearReturning &&
		SwitchEnd > 0.f &&
		Device.fTimeGlobal < SwitchEnd + GearHoldExtra;
	const bool Hold = GearSwitching || ExtraHold;

	// One trip per continuous hold. A recall can finish the trip while the
	// shift is still held; without this guard the hand would start the trip
	// again on the next frame and visibly jump back and forth.
	if (!Hold)
	{
		GearShiftActive = false;
	}

	const u8 GearHand = GearLeftHand ? HandLeft : HandRight;
	if (GearActive && GearReturning && ShiftPressed)
	{
		// A new shift interrupted the return. Start again from the pose the
		// hand has at this moment, without snapping back to the wheel.
		GearShiftActive = true;
		GearReturning = false;
		GearStartPending = true;
		GearOffWheel = true;
		GearWaiting = false;
		// UpdateRegrip clears the returning hand's phase this frame. Do not
		// mistake that reset for a request to recall the hand from the lever.
		GearTookActiveHand = ActiveHand == GearHand;
		GearBlend = 0.f;
		if (GearDebug)
		{
			Msg("* [%s] driver hands gear: restart", CarSection);
		}
		return;
	}

	if (Hold && !GearActive)
	{
		if (!GearShiftActive)
		{
			GearShiftActive = true;
			GearActive = true;
			GearReturning = false;
			GearStartPending = true;
			GearOffWheel = false;
			GearWaiting = false;
			GearTookActiveHand = false;
			GearBlend = 0.f;
			if (GearDebug)
			{
				Msg("* [%s] driver hands gear: start (%s)", CarSection, GearBoneName.c_str());
			}
		}
		return;
	}

	if (!Hold && GearActive && !GearReturning)
	{
		if (GearBlend <= EPS_L)
		{
			// The shift ended while the gear hand was still waiting at the
			// wheel. Skip the lever trip entirely instead of twitching it out
			// and back; the gearbox has already changed gear.
			GearActive = false;
			GearStartPending = false;
			GearOffWheel = false;
			GearWaiting = false;
			GearTookActiveHand = false;
			if (GearDebug)
			{
				Msg("* [%s] driver hands gear: cancel", CarSection);
			}
			return;
		}

		GearReturning = true;
		GearWaiting = false;
		if (GearDebug)
		{
			Msg("* [%s] driver hands gear: return", CarSection);
		}
		return;
	}

	if (!GearActive)
	{
		return;
	}

	// Do not take the gear hand off the wheel while the other hand is in the
	// middle of a hand-over-hand move, or is still travelling to a grip: the
	// trip would be pulled back at once, and if the shift window closes first
	// the whole trip is skipped above. The gear hand itself is allowed to
	// leave from its own regrip, and that case is marked so the abandoned
	// phase does not look like a frozen grip of the other hand.
	constexpr float RecallGap = 0.2f;
	const bool WheelHandBusy =
		WheelHandInFlight() ||
		(ActiveHand != GearHand && fabsf(GetRegripTarget(WheelAngle) - Progress) > RecallGap);
	if (!GearReturning && !GearOffWheel && WheelHandBusy)
	{
		if (!GearWaiting)
		{
			GearWaiting = true;
			if (GearDebug)
			{
				Msg("* [%s] driver hands gear: wait for the wheel hand", CarSection);
			}
		}
		return;
	}

	GearWaiting = false;
	const float Direction = GearReturning ? -1.f : 1.f;
	GearBlend = std::clamp(GearBlend + Direction * GearSpeed * Dt, 0.f, 1.f);
	if (!GearReturning && GearBlend > 0.f)
	{
		GearOffWheel = true;
		if (ActiveHand == GearHand)
		{
			GearTookActiveHand = true;
		}
	}
}

void CCarDriverHands::SolveArms(const Fmatrix& WheelWorld, const Fmatrix& GearWorld, float WheelAngle, const Fmatrix& GripXform, bool ShouldersTurned)
{
	PROF_EVENT("Car.DriverIK");
	Fmatrix GripInverse;
	GripInverse.invert(GripXform);

	const float TriggerRad = deg2rad(RegripTrigger);
	const float EndRad = deg2rad(RegripEnd);
	const s8 WheelSign = SignOf(WheelAngle);


	Fvector WheelNormal = WheelWorld.k;
	const float NormalSquared = WheelNormal.square_magnitude();
	if (!(NormalSquared > EPS_L * EPS_L) || !std::isfinite(NormalSquared))
	{
		// A degenerate wheel matrix must not poison the lift direction with
		// NaNs; the clearance arc is the only thing that uses it.
		WheelNormal.set(0.f, 1.f, 0.f);
	}
	else
	{
		WheelNormal.mul(1.f / std::sqrt(NormalSquared));
	}

	// Lift must always go towards the driver, not into the dashboard. The
	// hands origin is behind the wheel, so its side of the wheel plane gives
	// the sign without relying on the wheel bone's local Z direction.
	Fvector ToDriver;
	ToDriver.sub(GripXform.c, WheelWorld.c);
	Fvector LiftDir = WheelNormal;
	if (ToDriver.dotproduct(WheelNormal) < 0.f)
	{
		LiftDir.mul(-1.f);
	}

	// The active hand follows the fixed phase path while it travels between the
	// grip points. The blend returns it to the real wheel at both ends: the hand
	// starts on the rim and, once it has regripped, keeps moving with the wheel.
	Fmatrix PhaseWheel = WheelWorld;
	float PhaseRotAngle = 0.f;
	if (ActiveHand != HandNone && ActiveSign != 0)
	{
		constexpr float StartBlend = 0.1f;
		constexpr float EndBlend = 0.2f;
		const float Blend = std::min(
			std::clamp(Progress / StartBlend, 0.f, 1.f),
			std::clamp((1.f - Progress) / EndBlend, 0.f, 1.f));
		const float PhaseAngle = float(ActiveSign) * (TriggerRad + Progress * (EndRad - TriggerRad));
		PhaseRotAngle = (PhaseAngle - WheelAngle) * Blend;
		Fmatrix PhaseRot;
		PhaseRot.rotateZ(PhaseRotAngle);
		PhaseWheel.mulB_43(PhaseRot);
	}

	const Fmatrix& LeftWheel = (ActiveHand == HandLeft) ? PhaseWheel : WheelWorld;
	const Fmatrix& RightWheel = (ActiveHand == HandRight) ? PhaseWheel : WheelWorld;

	// The moving hand goes over the top of the wheel, not under it. At
	// progress 1 the wheel has turned by EndRad, so the hand's local angle
	// must change by travel + end: it cancels the wheel turn and adds its
	// own short arc over the top. Left hand moves clockwise (negative),
	// right hand counter-clockwise.
	const float PathLift = sinf(PI * Progress);
	const float OverTravel = deg2rad(RegripTravel) + EndRad;

	// Move the hand over the top of the wheel, which may not be at the
	// canonical 9/3 o'clock positions on a custom/tilted wheel.
	const auto ToTopDirection = [](float HomeAngle)
	{
		return (angle_normalize_signed(PI * 0.5f - HomeAngle) >= 0.f) ? 1.f : -1.f;
	};

	float LeftLocal = LeftState.HomeAngle;
	float RightLocal = RightState.HomeAngle;
	if (ActiveHand == HandLeft)
	{
		LeftLocal += ToTopDirection(LeftState.HomeAngle) * OverTravel * Progress;
	}
	else if (ActiveHand == HandRight)
	{
		RightLocal += ToTopDirection(RightState.HomeAngle) * OverTravel * Progress;
	}

	// The second regrip unwinds the passive hand against the wheel turn, back
	// over the top to its own side of the rim.
	const float SecondPhase = GetSecondRegripPhase();
	const float SecondLift = sinf(PI * SecondPhase);
	const float SecondTravel = -float(SecondSign) * (EndRad + SecondRegripDelay + SecondRegripLead) * SecondPhase;
	if (SecondHand == HandLeft)
	{
		LeftLocal += SecondTravel;
	}
	else if (SecondHand == HandRight)
	{
		RightLocal += SecondTravel;
	}

	// How far each hand has actually travelled from its home grip, measured in
	// the wheel's neutral frame. The regripping hand follows the phase wheel,
	// so its extra rotation is included; the other hand simply turns with the
	// real wheel. The elbow blend uses this instead of the steering angle, so
	// a hand that has come back to its home grip does not keep the elbow pose
	// meant for the opposite end of the wheel.
	const float LeftHandAngle = LeftLocal + WheelAngle + ((ActiveHand == HandLeft) ? PhaseRotAngle : 0.f);
	const float RightHandAngle = RightLocal + WheelAngle + ((ActiveHand == HandRight) ? PhaseRotAngle : 0.f);
	const float LeftTravel = LeftHandAngle - LeftState.HomeAngle;
	const float RightTravel = RightHandAngle - RightState.HomeAngle;

	// Small passive wrist twist for the hand that stays on the rim (the one
	// that is not regripping). It starts only after the configured wheel
	// angle and grows to the full value at full lock.
	const float TwistScale = GetSteerTwistScale(WheelAngle) * (1.f - SecondPhase);
	const float TwistAngle = -WheelSign * deg2rad(SteerTwist) * TwistScale;
	const u8 UpperHand = GetUpperHand(WheelAngle);
	const float LeftTwist = (UpperHand == HandLeft) ? TwistAngle : 0.f;
	const float RightTwist = (UpperHand == HandRight) ? TwistAngle : 0.f;

	const bool RollEnabled = UpperArmTwistShare > EPS_L && UpperArmTwistLimit > EPS_L;
	const auto Steering = [&](float HomeAngle, float Travel, float Twist, const Fvector& TwistAxis)
	{
		SteeringPose Pose;
		if (!RollEnabled)
		{
			return Pose;
		}

		// In wheel space the neutral wrist offset cancels. The rotation is the
		// rim travel plus the twist of the passive rotation about wheel Z.
		// Project its quaternion onto Z before adding the signed, unwrapped
		// travel so +/-180 degrees cannot swap sides at full lock.
		const float Sin = TwistAxis.z * sinf(0.5f * Twist);
		const float Cos = std::max(0.f, cosf(0.5f * Twist));
		const float Passive = fabsf(Sin) > EPS_L ? 2.f * atan2f(Sin, Cos) : 0.f;
		const float Sign = ToDriver.dotproduct(WheelNormal) > 0.f ? -1.f : 1.f;
		const float Roll = Sign * (Travel + Passive) * UpperArmTwistShare;
		Pose.Roll = std::clamp(Roll, -UpperArmTwistLimit, UpperArmTwistLimit);
		Pose.ElbowBlend = fabsf(Pose.Roll) / UpperArmTwistLimit;
		if (Travel * ToTopDirection(HomeAngle) < 0.f)
		{
			// Keep the existing elbow path, but do not roll against the bend on the lower arc.
			Pose.Roll = 0.f;
			constexpr float Ramp = 45.f * PI / 180.f;
			const float T = std::clamp((fabsf(Travel) - ElbowOutLowerDeadZone) / std::min(Ramp, PI - ElbowOutLowerDeadZone), 0.f, 1.f);
			Pose.ElbowBlend *= ElbowOut * T * T * (3.f - 2.f * T);
		}
		return Pose;
	};

	SteeringPose LeftPose = Steering(LeftState.HomeAngle, LeftTravel, LeftTwist, LeftSteerTwistAxis);
	SteeringPose RightPose = Steering(RightState.HomeAngle, RightTravel, RightTwist, RightSteerTwistAxis);

	const auto BuildTarget = [&](const Fmatrix& WheelXform, const SHandState& Hand, float LocalAngle, float HandTwist, const Fvector& TwistAxis, const Fmatrix& BaseOffset, const Fvector& WheelPositionAdd, float LiftScale, u8 HandIndex, Fmatrix& Result)
	{
		const float Radius = Hand.Radius + RegripOverRadial * LiftScale;
		Fvector Local = Fvector().set(cosf(LocalAngle) * Radius, sinf(LocalAngle) * Radius, Hand.Z);
		if (Profile.Active && WheelPositionAdd.magnitude() > EPS_L)
		{
			// Profile rim offsets are authored in the contact frame:
			// X radial (outward from the hub), Y tangent and Z wheel normal.
			const float CosAngle = cosf(LocalAngle);
			const float SinAngle = sinf(LocalAngle);
			Local.x += WheelPositionAdd.x * CosAngle - WheelPositionAdd.y * SinAngle;
			Local.y += WheelPositionAdd.x * SinAngle + WheelPositionAdd.y * CosAngle;
			Local.z += WheelPositionAdd.z;
		}
		Fvector World;
		WheelXform.transform_tiny(World, Local);

		Fmatrix AngleRot;
		AngleRot.rotateZ(LocalAngle - Hand.HomeAngle);

		if (fabsf(HandTwist) > EPS_L)
		{
			Fmatrix TwistRot;
			TwistRot.rotation(TwistAxis, HandTwist);
			Fmatrix Rotated;
			Rotated.mul_43(TwistRot, AngleRot); // standard AngleRot * TwistRot
			AngleRot = Rotated;
		}

		Fmatrix Offset;
		Offset.mul_43(AngleRot, BaseOffset);

		Fmatrix WheelRotation = WheelXform;
		WheelRotation.c.set(0.f, 0.f, 0.f);
		Fmatrix HandRotation;
		HandRotation.mul_43(WheelRotation, Offset);

		Result = HandRotation;
		Result.c = World;
		if (AnatomyPositionActive[HandIndex])
		{
			// The anatomical correction is authored in the hand-local target
			// axes and follows the current wrist orientation on the rim. Add it
			// before the regrip lift and before the gear blend.
			Fvector Shift;
			HandRotation.transform_dir(Shift, AnatomyPosition[HandIndex]);
			Result.c.add(Shift);
		}
		if (LiftScale > 0.f)
		{
			Result.c.mad(LiftDir, RegripLift * LiftScale);
		}
	};

	const auto HandLift = [&](u8 Hand)
	{
		return (ActiveHand == Hand) ? PathLift : ((SecondHand == Hand) ? SecondLift : 0.f);
	};

	Fmatrix LeftTarget;
	Fmatrix RightTarget;
	BuildTarget(LeftWheel, LeftState, LeftLocal, LeftTwist, LeftSteerTwistAxis, LeftHandOffset, Profile.LeftHandPositionAdd, HandLift(HandLeft), 0, LeftTarget);
	BuildTarget(RightWheel, RightState, RightLocal, RightTwist, RightSteerTwistAxis, RightHandOffset, Profile.RightHandPositionAdd, HandLift(HandRight), 1, RightTarget);

	if (GearActive && GearOffWheel)
	{
		// The selected hand keeps its authored local orientation on the lever.
		// The lever bone supplies only the grip position, so its local axes
		// cannot twist the palm; GearRotation is the wrist offset in the stock
		// hand's local frame.
		const u8 GearHandIndex = GearLeftHand ? 0 : 1;
		Fmatrix GearTargetLocal = GearLeftHand ? LeftNeutralLocalRot : RightNeutralLocalRot;
		Fmatrix WristRot;
		WristRot.setXYZ(deg2rad(GearRotation.x), deg2rad(GearRotation.y), deg2rad(GearRotation.z));
		if (GearRotationFrameValid[GearHandIndex])
		{
			// Move the stock-local lever rotation into the calibrated hand's
			// local axes: L = Q * W * Q^-1, then apply it to the neutral pose.
			const Fmatrix LocalWristRot = MultiplyRow(
				MultiplyRow(GearRotationFrame[GearHandIndex], WristRot),
				GearRotationFrameInverse[GearHandIndex]);
			GearTargetLocal = MultiplyRow(LocalWristRot, GearTargetLocal);
		}
		else
		{
			GearTargetLocal.mulB_43(WristRot);
		}

		Fvector GearWorldPos;
		GearWorld.transform_tiny(GearWorldPos, GearOffset);
		GripInverse.transform_tiny(GearTargetLocal.c, GearWorldPos);
		if (AnatomyPositionActive[GearHandIndex])
		{
			// Keep the anatomical wrist correction on the lever target in the
			// hand's current orientation. GearTargetLocal is in model units and
			// GripXform applies Scale on the way to the car, so convert the
			// physical metres to model units before the blend.
			Fvector Shift;
			GearTargetLocal.transform_dir(Shift, AnatomyPosition[GearHandIndex]);
			GearTargetLocal.c.mad(Shift, 1.f / std::max(Scale, EPS_L));
		}

		Fmatrix& GearWheelTarget = GearLeftHand ? LeftTarget : RightTarget;

		// Blend in the unturned hands frame: the whole path follows the car,
		// including the cached departure pose and the authored clearance arc.
		Fmatrix GearWheelTargetLocal;
		GearWheelTargetLocal.mul_43(GripInverse, GearWheelTarget);

		SteeringPose& GearPose = GearLeftHand ? LeftPose : RightPose;
		if (GearStartPending)
		{
			GearStartLocal = HasLastGearLocal ? LastGearLocal : GearWheelTargetLocal;
			GearStartPose = HasLastGearLocal ? LastGearPose : GearPose;
			GearStartPending = false;
		}

		const float T = std::clamp(GearBlend, 0.f, 1.f);
		// Match the cached departure grip even when its regrip phase was reset.
		if (!GearReturning)
		{
			GearPose = GearStartPose;
		}
		GearPose.Roll *= 1.f - T;
		GearPose.ElbowBlend *= 1.f - T;
		const Fmatrix& Source = GearReturning ? GearWheelTargetLocal : GearStartLocal;
		Fmatrix FinalGearLocal;
		BlendHandTargets(Source, GearTargetLocal, T, FinalGearLocal);

		// A straight blend from the rim to the lever cuts across the wheel and
		// the hand clips through the rim. Lift it off the wheel while it
		// travels: RegripLift along the driver side of the wheel plane, so the
		// hand leaves the rim and lands back on the lever. The clearance is
		// needed at the start, while the hand is still beside the wheel, so
		// the lift peaks in the first fifth of the path and then brings the
		// hand down. A raised cosine has a zero slope at the departure, at the
		// peak and at the landing, so the hand does not snap off the rim.
		constexpr float LiftPeak = 0.2f;
		const float LiftScale = (T <= LiftPeak)
			? 0.5f - 0.5f * cosf(PI * T / LiftPeak)
			: 0.5f + 0.5f * cosf(PI * (T - LiftPeak) / (1.f - LiftPeak));

		Fvector Arc;
		Arc.mul(GearPath, sinf(PI * T));
		FinalGearLocal.c.add(Arc);

		GearWheelTarget.mul_43(GripXform, FinalGearLocal);
		GearWheelTarget.c.mad(LiftDir, RegripLift * LiftScale);
	}

	// Reach the same cabin targets from the turned shoulders. When looking
	// straight ahead, the shoulders and grips already share a frame.
	Fmatrix HandsInverse = GripInverse;
	if (ShouldersTurned)
	{
		HandsInverse.invert(Xform);
	}
	const auto Solve = [this, &HandsInverse](const u16* Chain, u16 Clavicle, const Fmatrix& TargetWorld, const Fvector& PositionAdd, const Fvector& Elbow, const PlayerHudIK::UpperArmPose& Pose, float* ForearmTwistAngle)
	{
		Fmatrix Target;
		Target.mul_43(HandsInverse, TargetWorld);
		if (Profile.Active && PositionAdd.magnitude() > EPS_L)
		{
			// The profile offset is authored in metres along the hand's local
			// axes at the current target orientation (steering rim or gear
			// lever). Target already includes the inverse grip scale, so
			// transforming the offset yields the model-space shift directly.
			Fvector Shift;
			Target.transform_dir(Shift, PositionAdd);
			Target.c.add(Shift);
		}

		const Fvector Shoulder = Kinematics->LL_GetTransform(Chain[0]).c;
		const Fvector ElbowPos = Kinematics->LL_GetTransform(Chain[1]).c;
		const Fvector WristPos = Kinematics->LL_GetTransform(Chain[2]).c;
		const float UpperLength = Shoulder.distance_to(ElbowPos);
		const float LowerLength = ElbowPos.distance_to(WristPos);

		constexpr float ReachMargin = 0.005f; // Keep a slight bend at full extension.
		const float ArmLength = UpperLength + LowerLength;
		const float MaxReach = ArmLength - ReachMargin;
		Fvector ToTarget;
		ToTarget.sub(Target.c, Shoulder);
		const float Distance = ToTarget.magnitude();
		const float Shortfall = Distance - MaxReach;
		Fvector PoleOffset = Elbow;
		if (UpperLength > EPS_L && LowerLength > EPS_L && MaxReach > EPS_L && Shortfall > EPS_L)
		{
			if (StretchShare < 1.f)
			{
				Fmatrix Shift;
				Shift.translate(ToTarget.div(Distance).mul(Shortfall * (1.f - StretchShare)));
				PlayerHudIK::TransformBone(Kinematics, Clavicle != BI_NONE ? Clavicle : Chain[0], Shift);
			}

			if (StretchShare > 0.f)
			{
				const float ExtraRatio = Shortfall * StretchShare / ArmLength;
				StretchArmSegment(Kinematics, Chain[0], Chain[1], ExtraRatio);
				StretchArmSegment(Kinematics, Chain[1], Chain[2], ExtraRatio);
				// SolveLimb adds the pole offset to the shoulder-elbow vector; keep its direction.
				PoleOffset.mul(1.f + ExtraRatio);
			}
		}

		PlayerHudIK::SolveLimb(Kinematics, Chain, Target, 1.f, PoleOffset, ForearmTwistShare, ForearmTwistAngle, &Pose);
	};

	// Outward is the left/right shoulder direction, not the wheel axes: at
	// half lock the wheel has already turned, so its local X no longer points
	// sideways.
	Fvector LeftShoulder = Kinematics->LL_GetTransform(LeftIK[0]).c;
	Fvector RightShoulder = Kinematics->LL_GetTransform(RightIK[0]).c;
	Fvector LeftOutward;
	LeftOutward.sub(LeftShoulder, RightShoulder);
	if (LeftOutward.magnitude() <= EPS_L)
	{
		LeftOutward.set(-1.f, 0.f, 0.f);
	}
	else
	{
		LeftOutward.normalize();
	}
	Fvector RightOutward;
	RightOutward.mul(LeftOutward, -1.f);

	// Legacy steering only. The roll-driven mode swivels the solved pole instead.
	// The configured elbow direction is used at the home grip. As the hand
	// travels around the rim the pole moves to the shoulder side. The amount
	// follows the hand's actual travel, not the steering angle, so after a
	// regrip it reflects where the hand really is: at home it is the plain
	// pose, at the opposite end it is fully outward. A hand that goes under
	// the bottom of the rim has a configurable dead zone before the elbow starts
	// moving out; the upper arc keeps the full linear ramp.
	const float LeftElbowBlend = RollEnabled ? 0.f : ElbowOut * ElbowOutTravelScale(LeftState.HomeAngle, angle_normalize_signed(LeftTravel), ElbowOutLowerDeadZone);
	const float RightElbowBlend = RollEnabled ? 0.f : ElbowOut * ElbowOutTravelScale(RightState.HomeAngle, angle_normalize_signed(RightTravel), ElbowOutLowerDeadZone);

	// SolveLimb adds the offset to the current elbow vector, so build the
	// offset that turns that vector exactly to the requested outward direction.
	const auto BuildSteerPole = [this](const u16* Chain, const Fvector& BaseOffset, const Fvector& Outward, float ElbowBlend, Fvector& Result)
	{
		// Keep elbow_out = 0 exactly equivalent to the plain configured pole.
		if (ElbowBlend <= EPS_L)
		{
			Result = BaseOffset;
			return;
		}

		const Fvector Root = Kinematics->LL_GetTransform(Chain[0]).c;
		const Fvector Joint = Kinematics->LL_GetTransform(Chain[1]).c;
		Fvector JointOffset;
		JointOffset.sub(Joint, Root);
		Fvector BaseVec = JointOffset;
		BaseVec.add(BaseOffset);
		const float Length = BaseVec.magnitude();
		if (Length <= EPS_L)
		{
			Result = BaseOffset;
			return;
		}

		Fvector BaseDir;
		BaseDir.mul(BaseVec, 1.f / Length);
		Fvector DesiredDir = BaseDir;
		Fvector Out = Outward;
		// The callers pass an already unit outward axis, but keep the helper
		// safe against a degenerate one instead of dividing by zero.
		Out.normalize_safe();
		const float Dot = std::clamp(BaseDir.dotproduct(Out), -1.f, 1.f);
		Fvector Axis;
		Axis.crossproduct(BaseDir, Out);
		if (Axis.magnitude() > EPS_L)
		{
			Axis.normalize();
		}
		else if (Dot < 0.f)
		{
			// Opposite directions have no cross product; pick a stable
			// perpendicular axis so the 180-degree turn stays finite.
			Fvector Fallback = Fvector().set(0.f, 0.f, 1.f);
			if (fabsf(BaseDir.z) > 0.9f)
			{
				Fallback.set(0.f, 1.f, 0.f);
			}
			Axis.crossproduct(BaseDir, Fallback);
			Axis.normalize();
		}
		else
		{
			Axis.set(0.f, 0.f, 0.f);
		}

		if (Axis.magnitude() > EPS_L)
		{
			Fmatrix Rot;
			Rot.rotation(Axis, acosf(Dot) * ElbowBlend);
			Rot.transform_dir(DesiredDir, BaseDir);
		}

		Fvector DesiredVec;
		DesiredVec.mul(DesiredDir, Length);
		Result.sub(DesiredVec, JointOffset);
	};

	Fvector LeftSteerPole;
	Fvector RightSteerPole;
	BuildSteerPole(LeftIK, LeftElbow, LeftOutward, LeftElbowBlend, LeftSteerPole);
	BuildSteerPole(RightIK, RightElbow, RightOutward, RightElbowBlend, RightSteerPole);

	Fvector LeftPole = LeftSteerPole;
	Fvector RightPole = RightSteerPole;
	if (GearActive && GearOffWheel)
	{
		const float T = std::clamp(GearBlend, 0.f, 1.f);
		if (GearLeftHand)
		{
			LeftPole.lerp(LeftSteerPole, GearElbow, T);
		}
		else
		{
			RightPole.lerp(RightSteerPole, GearElbow, T);
		}
	}

	// The forearm share applies to every hand target: steering twist, regrip
	// and the gear lever all use the same distribution.
	//
	// On the first frame after entering the car the accumulators have no
	// history. SolveLimb unwraps the measured hand twist against them, so a
	// wheel that is already turned makes the first measurement land on a
	// wrapped side and the forearm is rolled the other way for the whole
	// drive. Seed them from the target twist of this frame: the steering
	// twist is a known, continuous function of the wheel angle, and the
	// nearest-side unwrap then picks the same side a slow turn would.
	if (!ForearmTwistSeeded)
	{
		LeftForearmTwistAngle = LeftTwist;
		RightForearmTwistAngle = RightTwist;
		ForearmTwistSeeded = true;
	}

	// Only the lever has a local-frame position offset now; the rim offset is
	// already applied in wheel-local space inside BuildTarget.
	Fvector LeftPositionAdd = {0.f, 0.f, 0.f};
	Fvector RightPositionAdd = {0.f, 0.f, 0.f};
	if (Profile.Active && GearActive && GearOffWheel && Profile.GearPositionAdd.magnitude() > EPS_L)
	{
		// The lever-only profile offset follows the selected hand's local axes
		// at the blended target orientation and fades with the gear blend.
		Fvector GearAdd;
		GearAdd.mul(Profile.GearPositionAdd, std::clamp(GearBlend, 0.f, 1.f));
		if (GearLeftHand)
		{
			LeftPositionAdd.add(GearAdd);
		}
		else
		{
			RightPositionAdd.add(GearAdd);
		}
	}
	Solve(LeftIK, LeftClavicle, LeftTarget, LeftPositionAdd, LeftPole, {LeftPose.Roll, LeftPose.ElbowBlend, LeftOutward}, &LeftForearmTwistAngle);
	Solve(RightIK, RightClavicle, RightTarget, RightPositionAdd, RightPole, {RightPose.Roll, RightPose.ElbowBlend, RightOutward}, &RightForearmTwistAngle);

	// Store the selected hand's actual solved transform, not only the requested
	// target: if the arm could not reach the target, the next gear blend must
	// start from where the hand really is. A car without a lever never reads
	// it, so skip the matrix work there.
	if (GearBone != BI_NONE)
	{
		LastGearPose = GearLeftHand ? LeftPose : RightPose;
		LastGearLocal = Kinematics->LL_GetTransform(GearLeftHand ? LeftIK[2] : RightIK[2]);
		if (ShouldersTurned)
		{
			Fmatrix ModelToGrip;
			ModelToGrip.mul_43(GripInverse, Xform);
			LastGearLocal.mulA_43(ModelToGrip);
		}
		HasLastGearLocal = true;
	}
}

void CCarDriverHands::Update(const SFrameParams& Params)
{
	if (Visual == nullptr || Kinematics == nullptr || !IKReady)
	{
		Ready = false;
		return;
	}

	Fmatrix Setup;
	Setup.scale(Scale, Scale, Scale);

	Fmatrix HandRot;
	HandRot.setXYZ(deg2rad(Rotation.x), deg2rad(Rotation.y), deg2rad(Rotation.z));
	if (HasRotationOffset)
	{
		Fmatrix Combined;
		Combined.mul_43(RotationOffsetMatrix, HandRot);
		HandRot = Combined;
	}
	Setup.mulB_43(HandRot);

	Setup.c.set(Position);

	// Calibrate and animate the grips relative to the seat before escape yaw,
	// even if the first update (or an outfit change) happens while looking aside.
	Fmatrix GripXform;
	GripXform.mul_43(Params.SeatXform, Setup);
	Xform = GripXform;
	const bool Turned = fabsf(Params.VisualRotation) > EPS_L;
	if (Turned)
	{
		Fmatrix EscapeRotation;
		EscapeRotation.rotateY(Params.VisualRotation);
		Fmatrix SeatXform = Params.SeatXform;
		SeatXform.mulB_43(EscapeRotation);
		Xform.mul_43(SeatXform, Setup);
	}

	IKinematics* CarKinematics = Params.CarKinematics;
	if (CarKinematics == nullptr || SteerBone >= CarKinematics->LL_BoneCount())
	{
		Ready = false;
		return;
	}

	ApplyBindPose();
	ApplyShoulderWidth();

	const float Dt = std::clamp(Device.fTimeDelta, 0.f, 0.1f);

	// The wheel and the gear lever are posed by bone callbacks, so the car
	// skeleton has to be calculated before the grips read it: the render batch
	// runs later in this frame. Do not invalidate here. The skeleton was last
	// calculated in the previous frame, so the exact calculation still runs,
	// and an invalidate would only force a bounding box rebuild every frame.
	if (CarBonesFrame != Device.dwFrame)
	{
		PROF_EVENT("Car.DriverCarBones");
		CarKinematics->CalculateBones(TRUE);
		CarBonesFrame = Device.dwFrame;
	}

	Fmatrix WheelWorld;
	CarKinematics->LL_GetBoneWorldTransform(SteerBone, Params.CarXform, WheelWorld);
	if (!Params.SteeringAnimation)
	{
		// A zero angle alone still follows the animated steering-wheel bone.
		// Keep the grips in the wheel's neutral frame instead.
		xr_vector<Fmatrix> CarBind;
		CarKinematics->LL_GetBindTransform(CarBind);
		if (SteerBone < CarBind.size())
		{
			WheelWorld.mul_43(Params.CarXform, CarBind[SteerBone]);
		}
	}

	Fmatrix GearWorld = WheelWorld;
	if (GearBone != BI_NONE && GearBone < CarKinematics->LL_BoneCount())
	{
		CarKinematics->LL_GetBoneWorldTransform(GearBone, Params.CarXform, GearWorld);
	}
	else if (GearBone != BI_NONE)
	{
		GearBone = BI_NONE;
	}

	if (!IKInitialized)
	{
		xr_vector<Fmatrix> CarBind;
		CarKinematics->LL_GetBindTransform(CarBind);
		Fmatrix WheelNeutralWorld;
		if (SteerBone < CarBind.size())
		{
			WheelNeutralWorld.mul_43(Params.CarXform, CarBind[SteerBone]);
		}
		else
		{
			WheelNeutralWorld = WheelWorld;
		}

		Fmatrix WheelNeutralInGrip;
		WheelNeutralInGrip.mul_43(Fmatrix().invert(GripXform), WheelNeutralWorld);
		CalibrateHandOffsets(WheelNeutralInGrip, Params.CarSection);
	}

	const float WheelAngle = Params.SteeringAnimation ? Params.SteerAngle * (SteerFactored ? SteerFactor * rs_car_steer_factor : 1.f) : 0.f;
	UpdateGearState(Params.CarSection, Params.TransmissionSwitching, Params.ReverseSwitching, Params.TransmissionSwitchEnd, WheelAngle, Dt);
	UpdateRegrip(WheelAngle, Params.CarSection);
	UpdateFingerStates(Dt, WheelAngle);
	ApplyFingerBend();
	SolveArms(WheelWorld, GearWorld, WheelAngle, GripXform, Turned);

	if (GearActive && GearReturning && GearBlend <= 0.f)
	{
		GearActive = false;
		GearReturning = false;
		GearStartPending = false;
		GearOffWheel = false;
		GearWaiting = false;
		GearTookActiveHand = false;
		if (GearDebug)
		{
			Msg("* [%s] driver hands gear: done", Params.CarSection);
		}
	}

	Ready = true;
}

void CCarDriverHands::Render() const
{
	if (!Ready || Visual == nullptr)
	{
		return;
	}

	if (::Render->phase != IRender_interface::PHASE_NORMAL)
	{
		return;
	}

	// set_Transform takes a non-const reference.
	Fmatrix Transform = Xform;
	::Render->set_Transform(Transform);
	::Render->add_Visual(Visual, true);
}
