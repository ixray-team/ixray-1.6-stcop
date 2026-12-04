#pragma once
class CActor;
class CInventoryItem;
class CPickUpManager
{
	CActor* Owner;

	//расстояние подсветки предметов
	float PickupInfoRadius;

	//режим подбирания предметов
	bool PickupMode;
	collide::rq_results RQR;
public:
	CPickUpManager(CActor* Owner);
	
	void RenderInfo();
	Fvector GetPickupPoint(const Fvector& From, CObject& Item) const;
	bool HasPickupLineOfSight(const Fvector& From, const Fvector& To, const CObject* Item);

	IC void SetPickupRadius(float Radius) { PickupInfoRadius = Radius; }
	IC void SetPickupMode(bool State) { PickupMode = State; }
	IC bool GetPickupMode() const { return PickupMode; }

private:
	void PickupInfoDraw(CInventoryItem& Item);
};
