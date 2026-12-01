#include "stdafx.h"

#include "base_face.h"

base_Face::base_Face()
{
	dwMaterial = 0;
	dwMaterialGame = 0;
	flags = {};
	basis_tangent[0].set	(0,0,0);
	basis_tangent[1].set	(0,0,0);
	basis_tangent[2].set	(0,0,0);
	basis_binormal[0].set	(0,0,0);
	basis_binormal[1].set	(0,0,0);
	basis_binormal[2].set	(0,0,0);
}
base_Face::~base_Face()		{};

base_Vertex::~base_Vertex() {};