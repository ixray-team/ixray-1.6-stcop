#ifndef DOF_CONSTANTS_INCLUDED
#define DOF_CONSTANTS_INCLUDED

float4 dof_params; // x - focal length (mm), y - f-number, z - sensor height (m), w - output height
float4 dof_combine_params; // xy - output size, z - output pixels per blur pixel, w - maximum radius
float4 dof_focus_params; // x - frame blend, y - manual mode, z - manual/fallback distance (m), w - minimum focus (m)
float4 dof_focus_point; // xy - target UV, z - horizontal blur scale (1 / anamorphic squeeze), w - most fetches per blur tap
float4 dof_classic; // xyz - near, focus, far (m), w - sky distance (m)
float4 dof_rt_size; // xy - reduced size, zw - reduced texel size
float4 dof_blur_params; // xy - output texel size, z - output pixels per blur pixel, w - maximum output radius
float4 dof_downsample_params; // xy - source size, zw - reduced size
float4 dof_tile_params; // xy - tile count, zw - inverse tile count (8x8 reduced texels per tile)
float4 dof_kernel; // x - classic radius (output pixels), y - swirl (0-1), z - radius limit, w - reset CoC history

#endif

