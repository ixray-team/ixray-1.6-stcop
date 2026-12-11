#ifndef	dx10ConstantBuffer_impl_included
#define	dx10ConstantBuffer_impl_included
#pragma once

#include <cstring>

IC void dx10ConstantBuffer::Write(u32 Offset, const void* Data, u32 Size)
{
	VERIFY(Offset + Size <= m_uiBufferSize);
	auto* Destination = static_cast<u8*>(m_pBufferData) + Offset;
	if (!m_bChanged && std::memcmp(Destination, Data, Size) == 0)
	{
		return;
	}

	std::memcpy(Destination, Data, Size);
	m_bChanged = true;
}

IC void dx10ConstantBuffer::WriteMatrix(RHIShaderConstant* Constant, const RHIShaderConstant::Loader& Layout, u32 Element, const Fmatrix& Matrix)
{
	VERIFY(Constant->type == RC_float);
	u32 Rows;
	switch (Layout.cls)
	{
	case RC_2x4:
		Rows = 2;
		break;
	case RC_3x4:
		Rows = 3;
		break;
	case RC_4x4:
		Rows = 4;
		break;
	default:
#ifdef DEBUG
		Debug.fatal(DEBUG_INFO, "Invalid constant run-time-type for '%s'", *Constant->name);
#else
		NODEFAULT;
#endif
		return;
	}

	Fvector4 Packed[4];
	Packed[0].set(Matrix._11, Matrix._21, Matrix._31, Matrix._41);
	Packed[1].set(Matrix._12, Matrix._22, Matrix._32, Matrix._42);
	if (Rows >= 3)
	{
		Packed[2].set(Matrix._13, Matrix._23, Matrix._33, Matrix._43);
	}
	if (Rows == 4)
	{
		Packed[3].set(Matrix._14, Matrix._24, Matrix._34, Matrix._44);
	}

	const u32 Size = Rows * lineSize;
	Write(Layout.index + Element * Size, Packed, Size);
}

IC void dx10ConstantBuffer::set(RHIShaderConstant* Constant, RHIShaderConstant::Loader& Layout, const Fmatrix& Matrix)
{
	WriteMatrix(Constant, Layout, 0, Matrix);
}

IC void dx10ConstantBuffer::set(RHIShaderConstant* Constant, RHIShaderConstant::Loader& Layout, const Fvector4& Vector)
{
	VERIFY(Constant->type == RC_float);
	VERIFY(Layout.cls == RC_1x4 || Layout.cls == RC_1x3 || Layout.cls == RC_1x2);
	u32 Components = 4;
	switch (Layout.cls)
	{
	case RC_1x2:
		Components = 2;
		break;
	case RC_1x3:
		Components = 3;
		break;
	}
	Write(Layout.index, &Vector[0], Components * sizeof(float));
}

IC void dx10ConstantBuffer::set(RHIShaderConstant* Constant, RHIShaderConstant::Loader& Layout, float Value)
{
	VERIFY(Constant->type == RC_float && Layout.cls == RC_1x1);
	Write(Layout.index, &Value, sizeof(Value));
}

IC void dx10ConstantBuffer::set(RHIShaderConstant* Constant, RHIShaderConstant::Loader& Layout, int Value)
{
	VERIFY(Constant->type == RC_int && Layout.cls == RC_1x1);
	Write(Layout.index, &Value, sizeof(Value));
}

IC void dx10ConstantBuffer::seta(RHIShaderConstant* Constant, RHIShaderConstant::Loader& Layout, u32 Element, const Fmatrix& Matrix)
{
	WriteMatrix(Constant, Layout, Element, Matrix);
}

IC void dx10ConstantBuffer::seta(RHIShaderConstant* Constant, RHIShaderConstant::Loader& Layout, u32 Element, const Fvector4& Vector)
{
	VERIFY(Constant->type == RC_float);
	VERIFY(Layout.cls == RC_1x4 || Layout.cls == RC_1x3 || Layout.cls == RC_1x2);
	Write(Layout.index + Element * lineSize, &Vector[0], lineSize);
}

IC void* dx10ConstantBuffer::AccessDirect(RHIShaderConstant::Loader& Layout, u32 DataSize)
{
	VERIFY(Layout.index < m_uiBufferSize);
	if (Layout.index + DataSize <= m_uiBufferSize)
	{
		m_bChanged = true;
		return static_cast<u8*>(m_pBufferData) + Layout.index;
	}
	return nullptr;
}

#endif
