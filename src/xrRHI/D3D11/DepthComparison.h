#pragma once
#include <d3d11.h>

namespace RHI
{
	constexpr D3D11_COMPARISON_FUNC ReverseDepthComparison(D3D11_COMPARISON_FUNC Func)
	{
		switch (Func)
		{
		case D3D11_COMPARISON_LESS:
			return D3D11_COMPARISON_GREATER;
		case D3D11_COMPARISON_LESS_EQUAL:
			return D3D11_COMPARISON_GREATER_EQUAL;
		case D3D11_COMPARISON_GREATER:
			return D3D11_COMPARISON_LESS;
		case D3D11_COMPARISON_GREATER_EQUAL:
			return D3D11_COMPARISON_LESS_EQUAL;
		default:
			return Func;
		}
	}
}
