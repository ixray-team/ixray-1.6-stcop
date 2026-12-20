#pragma once

// A single game-owned window can be used without opening the developer dock.
class ENGINE_API IImGuiModal
{
public:
	bool Open(bool Capture = true);
	void Close();
	virtual void DrawModal() = 0;

protected:
	virtual ~IImGuiModal() = default;
};
