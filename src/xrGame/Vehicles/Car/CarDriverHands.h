#pragma once
#include "../xrEngine/bone.h"

class IRenderVisual;
class IKinematics;
class CActor;

// First-person driver hands of a car. The visual is anchored to the driver seat and rendered in world space while the local actor drives in the first-person view.
// The steering-wheel bone only supplies the two IK grip targets. It deliberately bypasses player_hud/CHudItem.
class CCarDriverHands
{
public:
	struct SLoadParams
	{
		const char* CarSection = nullptr;
		IKinematics* CarKinematics = nullptr;
		u16 DefaultSteerBone = BI_NONE;
	};

	struct SFrameParams
	{
		const char* CarSection = nullptr;
		IKinematics* CarKinematics = nullptr;
		Fmatrix CarXform;
		Fmatrix SeatXform;
		// Seat-local escape yaw of the visible body and the hand model root.
		float VisualRotation = 0.f;
		float SteerAngle = 0.f;
		bool SteeringAnimation = true;
		// True while the car is inside transmission_switch_delay.
		bool TransmissionSwitching = false;
		// True when the switch is between a forward gear and reverse.
		bool ReverseSwitching = false;
		// Device.fTimeGlobal at which the switch ends, including nitro.
		float TransmissionSwitchEnd = 0.f;
	};

	CCarDriverHands();
	~CCarDriverHands();

	CCarDriverHands(const CCarDriverHands&) = delete;
	CCarDriverHands& operator=(const CCarDriverHands&) = delete;

	// HUD hands section of the actor: outfit, then the current player HUD, then actor.player_hud_default.
	static shared_str ResolveSection(CActor* Actor);

	void Load(const SLoadParams& Params, const shared_str& HandsSection);
	void Destroy();

	void Hide();
	void Update(const SFrameParams& Params);
	void Render() const;

	const shared_str& SourceSection() const
	{
		return SourceSectionName;
	}

private:
	// One hand's home grip on the rim. The regrip path is derived from the
	// steering wheel angle every frame; the configurable lag only smooths how
	// fast the hand follows it.
	struct SHandState
	{
		float HomeAngle = 0.f;
		float Radius = 0.f;
		float Z = 0.f;
	};

	struct SteeringPose
	{
		float Roll = 0.f;
		float ElbowBlend = 0.f;
	};

	// One finger group's bend state. All bones of the group use the same
	// angle; Axis is in the proximal (chain root) bone's local space. The
	// other segments rotate around the same model-space axis, otherwise the
	// mirrored finger bones bend in the opposite direction.
	struct SFingerBend
	{
		Fvector Axis = {0.f, 0.f, -1.f};
		float Angle = 0.f;
	};

	static constexpr u8 FingerGroupCount = 5;
	static constexpr u8 NoFingerGroup = 0xFF;

	enum : u8
	{
		HandNone = 0,
		HandLeft = 1,
		HandRight = 2,
	};

	// Typed profile of a hand model, selected from [driver_hands_profile_<id>]
	// in pSettings. A profile adjusts the authored driver_hands_* values for an
	// alternative hand model (different proportions, bind axes, finger range)
	// without replacing the per-car configuration.
	struct SHandProfile
	{
		bool Active = false;
		shared_str Id;
		shared_str Section;
		shared_str Skeleton;
		shared_str Visual;
		shared_str Addon;

		float ScaleFactor = 1.f;
		Fvector PositionOffset = {0.f, 0.f, 0.f};
		bool RotationOffsetEnabled = false;
		Fvector RotationOffset = {0.f, 0.f, 0.f};
		// Reference anatomical calibration: the constant model-space rotation
		// between the alternative hand bind orientation and the stock hand
		// anatomical frame. When anatomical_calibration is enabled, the angle
		// is computed automatically from the bind pose; the explicit keys add
		// a model-space rotation correction on top of the automatic value, or
		// relative to identity when the automatic calibration is disabled.
		bool AnatomicalCalibration = false;
		bool LeftHandAnatomyRotationEnabled = false;
		Fvector LeftHandAnatomyRotation = {0.f, 0.f, 0.f};
		bool RightHandAnatomyRotationEnabled = false;
		Fvector RightHandAnatomyRotation = {0.f, 0.f, 0.f};
		// Reference anatomical position calibration: the constant wrist
		// offset that aligns the alternative hand's finger-root anchor with
		// the stock hand at the car's original model scale. The explicit keys
		// add a constant wrist offset on top of the automatic calculation, or
		// relative to zero when the automatic calibration is disabled; a zero
		// correction has no effect.
		bool AnatomicalPositionCalibration = false;
		bool LeftHandAnatomyPositionEnabled = false;
		Fvector LeftHandAnatomyPosition = {0.f, 0.f, 0.f};
		bool RightHandAnatomyPositionEnabled = false;
		Fvector RightHandAnatomyPosition = {0.f, 0.f, 0.f};
		// Residual wrist rotation in degrees in the neutral wheel's local
		// frame. It is applied to the steering target after the base rotation
		// and anatomical calibration, follows the wheel tilt and does not
		// change the gear lever pose.
		bool LeftHandRotationAddEnabled = false;
		Fvector LeftHandRotationAdd = {0.f, 0.f, 0.f};
		bool RightHandRotationAddEnabled = false;
		Fvector RightHandRotationAdd = {0.f, 0.f, 0.f};
		// Offsets of the IK wrist target on the steering rim in metres, in the
		// contact frame radial/tangent/normal at the current grip angle. They
		// follow the wheel radius and tilt and blend with the rim target during
		// gear lever transitions; the lever itself keeps its own position.
		Fvector LeftHandPositionAdd = {0.f, 0.f, 0.f};
		Fvector RightHandPositionAdd = {0.f, 0.f, 0.f};
		// Additional wrist rotation in degrees on the gear lever, on top of
		// driver_hands_gear_rotation, in the stock gear hand's local frame.
		// The side-specific keys, when present, replace this shared value for
		// that hand so left-hand and right-hand gear cars can be tuned
		// independently.
		Fvector GearRotationAdd = {0.f, 0.f, 0.f};
		bool LeftGearRotationAddEnabled = false;
		Fvector LeftGearRotationAdd = {0.f, 0.f, 0.f};
		bool RightGearRotationAddEnabled = false;
		Fvector RightGearRotationAdd = {0.f, 0.f, 0.f};
		// Additional wrist target offset in metres on the gear lever only, in
		// the selected hand's local frame at its target orientation. The
		// side-specific keys replace the shared value for that hand.
		Fvector GearPositionAdd = {0.f, 0.f, 0.f};
		bool LeftGearPositionAddEnabled = false;
		Fvector LeftGearPositionAdd = {0.f, 0.f, 0.f};
		bool RightGearPositionAddEnabled = false;
		Fvector RightGearPositionAdd = {0.f, 0.f, 0.f};

		float FingerAngleMul[FingerGroupCount] = {1.f, 1.f, 1.f, 1.f, 1.f};
		float FingerAngleAdd[FingerGroupCount] = {0.f, 0.f, 0.f, 0.f, 0.f};
		// Thumb axes are authored in the common left thumb-root bind frame
		// and mirrored to the right hand during calibration; without explicit
		// keys they are derived from each thumb's bind chain plane.
		bool ThumbAxisExplicit[2] = {false, false};
		Fvector ThumbAxis[2] = {{0.f, 0.f, -1.f}, {0.f, 0.f, 1.f}};
		bool FingerAxisExplicit[2] = {false, false};
		Fvector FingerAxis[2] = {{0.f, 0.f, -1.f}, {0.f, 0.f, -1.f}};

		float ElbowMul = 1.f;
		float GearElbowMul = 1.f;
		float GearPathMul = 1.f;
		bool ShoulderWidthOverrideEnabled = false;
		float ShoulderWidthOverride = -1.f;
		float ShoulderWidthMul = 1.f;
		float ShoulderWidthAdd = 0.f;
		bool StretchOverrideEnabled = false;
		float StretchOverride = 0.f;
	};

	// Selectors of a profile section: skeleton signature, visual model path and
	// owner addon. Addon may list several comma-separated names. A profile
	// matches when at least one selector matches; profiles with all specified
	// selectors matching outrank partial matches.
	struct SProfileSelectors
	{
		xr_string Skeleton;
		xr_string Visual;
		xr_string Addon;
	};

	static s8 SignOf(float Value);
	u8 GetLowerHand(float WheelAngle) const;
	float GetSteerTwistScale(float WheelAngle) const;
	float GetRegripTarget(float WheelAngle) const;
	bool WheelHandInFlight() const;
	u8 GetUpperHand(float WheelAngle) const;
	float GetSecondRegripPhase() const;
	void ReadConfig(const char* Section);
	void SelectProfile(const char* CarSection, const char* VisualFile);
	bool ReadProfileSelectors(const char* Section, SProfileSelectors& Out, bool Validate) const;
	bool ReadProfileValues(const char* Section, SHandProfile& Out, bool ValidateSelectors) const;
	void ApplyProfile(const char* CarSection);
	u64 ComputeSkeletonSignature() const;
	void SetupFingers();
	void BuildAnatomicalCalibration(const char* Section);
	void BuildFingerAxes();
	void ResolveThumbAxes(const Fmatrix& Mirror);
	void ResetStates();
	void UpdateFingerStates(float Dt, float WheelAngle);
	void UpdateGearState(const char* CarSection, bool Switching, bool ReverseSwitching, float SwitchEnd, float WheelAngle, float Dt);
	void ApplyBindPose();
	void ApplyFingerBend();
	void ApplyShoulderWidth();
	void CalibrateHandOffsets(const Fmatrix& WheelNeutralInGrip, const char* CarSection);
	void UpdateRegrip(float WheelAngle, const char* CarSection);
	void UpdateSecondRegrip(float WheelAngle, float Dt);
	void SolveArms(const Fmatrix& WheelWorld, const Fmatrix& GearWorld, float WheelAngle, const Fmatrix& GripXform, bool ShouldersTurned);

	IRenderVisual* Visual = nullptr;
	IKinematics* Kinematics = nullptr;
	shared_str SourceSectionName;
	xr_vector<Fmatrix> BindPose;
	xr_vector<Fmatrix> BindRenderPose;
	Fmatrix Xform = Fidentity;
	Fmatrix LeftHandOffset = Fidentity;
	Fmatrix RightHandOffset = Fidentity;
	Fmatrix LeftNeutralLocalRot = Fidentity;
	Fmatrix RightNeutralLocalRot = Fidentity;
	// Convert a gear wrist rotation authored in the stock hand's local axes
	// into the calibrated hand's local axes: R_local = Q * R_stock * Q^-1,
	// where Q maps stock bone-local coordinates to the calibrated model
	// orientation. Disabled for uncalibrated hands that keep the legacy local
	// formula.
	Fmatrix GearRotationFrame[2] = {Fidentity, Fidentity};
	Fmatrix GearRotationFrameInverse[2] = {Fidentity, Fidentity};
	bool GearRotationFrameValid[2] = {false, false};

	// Config, see driver_hands_* in the car section.
	Fvector Position = {0.f, 0.f, 0.f};
	Fvector Rotation = {0.f, 0.f, 0.f};
	Fvector LeftGrip = {0.f, 0.f, 0.f};
	Fvector RightGrip = {0.f, 0.f, 0.f};
	Fvector LeftHandRotation = {0.f, 0.f, 0.f};
	Fvector RightHandRotation = {0.f, 0.f, 0.f};
	bool LeftHandRotationExplicit = false;
	bool RightHandRotationExplicit = false;
	Fvector LeftElbow = {0.f, 0.f, 0.f};
	Fvector RightElbow = {0.f, 0.f, 0.f};
	// Lower arc only when shoulder roll is enabled; both arcs in legacy mode.
	float ElbowOut = 0.f;
	float ElbowOutLowerDeadZone = 45.f * PI / 180.f;
	Fvector GearOffset = {0.f, 0.f, 0.f};
	// Wrist rotation on the gear lever, authored in the stock gear hand's local
	// frame; GearRotationFrame converts it for a calibrated hand.
	Fvector GearRotation = {0.f, 0.f, 0.f};
	// Elbow pole of the selected gear hand.
	Fvector GearElbow = {0.f, 0.f, 0.f};
	Fvector GearPath = {0.f, 0.05f, 0.f};
	float GearSpeed = 8.f;
	float GearHoldExtra = 0.f;
	shared_str GearBoneName;
	bool GearLeftHand = false;
	bool GearAuto = false;
	bool GearDebug = false;
	float Scale = 1.f;
	// driver_hands_scale before the profile scale_factor is applied. It is
	// the model scale the car's stock-hand grip points were authored for.
	float BaseScale = 1.f;
	float ShoulderWidth = -1.f;
	// Model-space X distance between the upper-arm roots in the bind pose.
	// Profile shoulder_width_mul/add use it when the car width is disabled.
	float BindShoulderWidth = -1.f;
	float StretchShare = 0.f;
	float RegripTrigger = 15.f;
	float RegripEnd = 165.f;
	float RegripTravel = 90.f;
	float RegripLag = 0.08f;
	float RegripLift = 0.07f;
	float RegripOverRadial = 0.04f;
	float SteerTwist = 0.f;
	float SteerTwistStart = 90.f;
	float UpperArmTwistShare = 0.f;
	float UpperArmTwistLimit = 0.f; // Radians.
	// Share of the remaining hand twist applied to the forearm.
	float ForearmTwistShare = 0.5f;
	// Raw steer twist axes are authored in the anatomical wrist frame:
	// X across the palm (index/pinky, bend up/down), Y along the palm normal
	// (side bend left/right), Z from the wrist to the finger roots (twist
	// around its own axis). CalibrateHandOffsets resolves them to normalized
	// wheel-local axes once the calibrated hand frames are known.
	Fvector LeftSteerTwistAxis = {0.f, 0.f, 1.f};
	Fvector RightSteerTwistAxis = {0.f, 0.f, 1.f};
	bool LeftSteerTwistAxisExplicit = false;
	bool RightSteerTwistAxisExplicit = false;
	float SteerFactor = 1.f;
	bool SteerFactored = false;
	bool RegripEnabled = false;
	bool RegripDebug = false;
	u16 LeftThumbRoot = BI_NONE;
	u16 RightThumbRoot = BI_NONE;
	// Finger bend angles: on the wheel, off the wheel during a regrip or at
	// full steering twist, and on the gear lever. The gear angle defaults to
	// the grip angle when omitted.
	float FingerAngles[FingerGroupCount] = {};
	float FingerAirAngles[FingerGroupCount] = {};
	float FingerGearAngles[FingerGroupCount] = {};
	float FingerSpeed = 12.f;

	// Selected hand model profile and its derived state.
	SHandProfile Profile;
	u64 SkeletonSignature = 0;
	bool HasRotationOffset = false;
	Fmatrix RotationOffsetMatrix = Fidentity;
	// Constant model-space rotations and hand-local wrist-to-finger-root
	// anchors measured from the loaded alternative bind pose and compared
	// with the stock hand reference.
	Fmatrix AutoAnatomyRotation[2] = {Fidentity, Fidentity};
	bool AutoAnatomyRotationValid[2] = {false, false};
	Fvector AutoAnatomyAnchor[2] = {{0.f, 0.f, 0.f}, {0.f, 0.f, 0.f}};
	bool AutoAnatomyAnchorValid[2] = {false, false};
	// Final physical wrist-target correction in metres in the hand-local
	// axes at the target orientation: the automatic anchor correction plus
	// the explicit anatomy_position correction. It follows the hand on the
	// rim and on the gear lever; the manual profile position offsets stay
	// residual.
	Fvector AnatomyPosition[2] = {{0.f, 0.f, 0.f}, {0.f, 0.f, 0.f}};
	bool AnatomyPositionActive[2] = {false, false};

	// Bones.
	u16 SteerBone = BI_NONE;
	u16 GearBone = BI_NONE;
	u16 LeftClavicle = BI_NONE;
	u16 RightClavicle = BI_NONE;
	u16 LeftIK[3] = {BI_NONE, BI_NONE, BI_NONE};
	u16 RightIK[3] = {BI_NONE, BI_NONE, BI_NONE};

	u8 ActiveHand = HandNone;
	s8 ActiveSign = 0;

	// The other hand changes its grip too when the wheel turns past half a turn.
	u8 SecondHand = HandNone;
	s8 SecondSign = 0;
	float SecondProgress = 0.f;
	u8 DebugHand = HandNone;
	bool GearActive = false;
	bool GearReturning = false;
	bool GearStartPending = false;
	bool GearOffWheel = false;
	bool GearWaiting = false;
	// One lever trip per continuous shift hold: after a trip finishes (or is
	// recalled) the still-held shift must not start it again.
	bool GearShiftActive = false;
	bool GearShiftWasHeld = false;
	// The gear hand was itself mid-regrip when it left the wheel. Its phase was
	// released, so the wheel hand's frozen-grip recall must not run this trip.
	bool GearTookActiveHand = false;
	float GearBlend = 0.f;
	// Both poses use the unturned hands frame, so looking around cannot drag a lever trip.
	Fmatrix GearStartLocal = Fidentity;
	Fmatrix LastGearLocal = Fidentity;
	SteeringPose GearStartPose;
	SteeringPose LastGearPose;
	bool HasLastGearLocal = false;
	bool IKReady = false;
	bool IKInitialized = false;
	bool Ready = false;
	xr_vector<u8> FingerBoneGroup;
	xr_vector<u16> FingerBoneRoot;
	xr_vector<Fvector> FingerBoneAxis;
	SHandState LeftState;
	SHandState RightState;
	// Unwrapped forearm twist angles. They keep the chosen rotation side
	// when the hand twist passes 180 degrees.
	float LeftForearmTwistAngle = 0.f;
	float RightForearmTwistAngle = 0.f;
	// The angles above are fed by frame-to-frame deltas, so the first frame
	// has no history to unwrap against. Seed them from the target twist once
	// per entry; otherwise a car entered with the wheel already turned picks
	// the opposite side of the +/-180 wrap.
	bool ForearmTwistSeeded = false;
	SFingerBend FingerState[2][FingerGroupCount];
	float Progress = 0.f;
	u32 CarBonesFrame = u32(-1);
};
