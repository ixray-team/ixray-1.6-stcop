#include "common.hlsli"

// Vertex: world-space UI_3D text. Pre-transformed font vertices use POSITIONT,
// so the vertex shader must match the FVF::F_TL input layout.
v2p_TL main(v_TL_positiont I)
{
	v2p_TL O;

	O.HPos = mul(m_WVP, I.P);
	O.Tex0 = I.Tex0;
	O.Color = I.Color.bgra;

	return O;
}
