#pragma once

#include "../xrRender/r__dsgraph_structure.h"

class CRenderTarget;

class StaticGBufferRecorder
{
public:
	StaticGBufferRecorder();
	~StaticGBufferRecorder();
	void CaptureGraph(R_dsgraph::StaticGraphCapture& Graph);
	void PublishGraph(u32 Frame);
	void Queue(CRenderTarget& Target);
	void Discard();
	bool Submit(CRenderTarget& Target, const char*& FallbackReason);
	void FinishFrame();

private:
	struct State;
	const char* SubmissionError(CRenderTarget& Target);
	std::unique_ptr<State, xr_special_free<false, State>> Data;
};
