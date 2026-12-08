#ifndef R_BACKEND_LOD_H_INCLUDED
#define R_BACKEND_LOD_H_INCLUDED

class R_LOD
{
public:
	RHIShaderConstant*		c_LOD;

public:
	R_LOD		();

	void			unmap() {c_LOD = 0;}
	void			set_LOD(RHIShaderConstant* C) {c_LOD = C;}
	void			set_LOD(float LOD, float dist = -1.f, int MaxFactor = 7);
};

#endif // #ifndef R_BACKEND_LOD_H_INCLUDED