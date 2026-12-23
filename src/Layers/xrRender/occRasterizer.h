// occRasterizer.h: interface for the occRasterizer class.
//////////////////////////////////////////////////////////////////////
#pragma once

const int	occ_dim_0			= 64;
const int	occ_dim_1			= occ_dim_0/2;
const int	occ_dim_2			= occ_dim_1/2;
const int	occ_dim_3			= occ_dim_2/2;
const int	occ_dim				= occ_dim_0+4;	// 2 pixel border around frame

class occTri
{
public:	
	occTri*			adjacent	[3];
	Fvector			raster		[3];		
	Fplane			plane;
	float			area;
	u32				flags;
	u32				skip;
	Fvector			center;
};

const float			occQ_s32	= float(0x40000000);	// [-2..2]
const float			occQ_s16	= float(16384-1);		// [-2..2]
typedef	s32			occD;

class occRasterizer  
{
private:
	occTri* CurrentTriangle;
	u32 PixelCount;
	float CurrentA[3], CurrentB[3], CurrentC[3];
	void OrderVertices(float* A, float* B, float* C);
	void ScanLine(int Y, float LeftX, float LeftHalf, float RightX, float RightHalf, float StartZ, float EndZ);
	void RasterizeSection(int Section, bool Middle);

	occTri*			bufFrame	[occ_dim][occ_dim];
	float			bufDepth	[occ_dim][occ_dim];

	occD			bufDepth_0	[occ_dim_0][occ_dim_0];
	occD			bufDepth_1	[occ_dim_1][occ_dim_1];
	occD			bufDepth_2	[occ_dim_2][occ_dim_2];
	occD			bufDepth_3	[occ_dim_3][occ_dim_3];
public:
	ICF int			df_2_s32		(float d)	{ return iFloor	(d*occQ_s32);				}
	ICF s16			df_2_s16		(float d)	{ return s16(iFloor	(d*occQ_s16));			}
	ICF int			df_2_s32up		(float d)	{ return iCeil	(d*occQ_s32);				}
	ICF s16			df_2_s16up		(float d)	{ return s16(iCeil	(d*occQ_s16));			}
	ICF float		ds32_2_f		(s32 d)		{ return float(d)/occQ_s32;					}
	ICF float		ds16_2_f		(s16 d)		{ return float(d)/occQ_s16;					}

	void			clear		();
	void			propagade	();
	u32				rasterize	(occTri* T);

	static ICF bool test_Level(const occD* depth, int dim, float _x0, float _y0, float _x1, float _y1, occD z)
	{
		int x0 = iFloor(_x0 * dim + .5f);	clamp(x0, 0, dim - 1);
		int x1 = iFloor(_x1 * dim + .5f);	clamp(x1, x0, dim - 1);
		int y0 = iFloor(_y0 * dim + .5f);	clamp(y0, 0, dim - 1);
		int y1 = iFloor(_y1 * dim + .5f);	clamp(y1, y0, dim - 1);

		for (int y = y0; y <= y1; y++)
		{
			const occD* base = depth + y * dim;
			const occD* it = base + x0;
			const occD* end = base + x1;
			for (; it <= end; it++)
				if (z < *it)	return true;
		}
		return false;
	}

	ICF bool test(float _x0, float _y0, float _x1, float _y1, float _z)
	{
		return TestDepth(get_depth_level(0), _x0, _y0, _x1, _y1, _z);
	}

	static ICF bool TestDepth(const occD* Depth, float X0, float Y0, float X1, float Y1, float Z)
	{
		return test_Level(Depth, occ_dim_0, X0, Y0, X1, Y1, iCeil(Z * occQ_s32) + 1);
	}
	
	ICF occTri**	get_frame()			{ return &(bufFrame[0][0]);	}
	ICF float*		get_depth()			{ return &(bufDepth[0][0]);	}
	ICF occD*		get_depth_level	(int level)
	{
		switch (level)
		{
		case 0:		return &(bufDepth_0[0][0]);	
		case 1:		return &(bufDepth_1[0][0]);	
		case 2:		return &(bufDepth_2[0][0]);	
		case 3:		return &(bufDepth_3[0][0]);	
		default:	return NULL;
		}
	}

	void on_dbg_render();

	#if DEBUG 
	struct pixel_box
	{
		Fvector center;
		Fvector radius;
		float	z;
	}  dbg_pixel_boxes [occ_dim_0*occ_dim_0];
	bool dbg_HOM_draw_initialized;
	
	#endif
	
	occRasterizer	();
	~occRasterizer	();
};

extern occRasterizer	Raster;
