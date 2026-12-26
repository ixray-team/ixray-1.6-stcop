#ifndef TIRE_DEFORMATION_H
#define TIRE_DEFORMATION_H

// CKinematics uploads the current and previous model-space footprint per bone.
// A zero compression also covers unrelated bones sharing the same draw.
cbuffer TireConstants
{
    float4 tire_rows[MAX_BONES_COUNT * 12];
};

struct TirePose
{
    float4 center_radius;
    float4 axis_rim;
    float4 plane;
    float4 profile; // compression, bulge factor, collision half-width, inverse sidewall height
    float4 second_plane;
    float4 second_profile; // compression, nonnegative normal dot product, inverse Gram determinant
};

TirePose load_tire(int row)
{
    TirePose tire;
    tire.center_radius = tire_rows[row];
    tire.axis_rim = tire_rows[row + 1];
    tire.plane = tire_rows[row + 2];
    tire.profile = tire_rows[row + 3];
    tire.second_plane = tire_rows[row + 4];
    tire.second_profile = tire_rows[row + 5];
    return tire;
}

float tire_lift(float distance_to_plane, float radius, float compression)
{
    // Round the edge of the footprint without flattening an unloaded tire.
    float band = max(0.00001f, min(0.025f * radius, 0.5f * compression));
    float edge = saturate(0.5f - 0.5f * distance_to_plane / band);
    return max(-distance_to_plane, 0.0f) + band * min(edge * edge, (1.0f - edge) * (1.0f - edge));
}

float3 tire_offset(float3 position, TirePose tire)
{
    float3 delta = position - tire.center_radius.xyz;
    float3 axis = tire.axis_rim.xyz;
    float3 normal = tire.plane.xyz;
    float axial = dot(delta, axis);
    float3 radial = delta - axis * axial;
    float radius = length(radial);
    float wall = saturate((radius - tire.axis_rim.w) * tire.profile.w);
    float rubber = smoothstep(0.0f, 0.3f, wall);

    float lift = tire_lift(dot(normal, delta) + tire.plane.w, tire.center_radius.w, tire.profile.x);

    // The sidewall bulges on both sides, strongest halfway between rim and
    // tread. Keep this offset tangent to the road even on a banked surface.
    float facing = -dot(radial, normal) / max(radius, 0.00001f);
    float side = clamp(axial / max(0.00001f, 0.7f * tire.profile.z), -1.0f, 1.0f);
    float bulge = tire.profile.x * tire.profile.y * side * smoothstep(0.65f, 0.98f, facing);
    bulge *= 4.0f * wall * (1.0f - wall);
    float3 offset = normal * lift + (axis - normal * dot(normal, axis)) * bulge;

    [branch]
    if (tire.second_profile.x > 0.0f)
    {
        float3 second = tire.second_plane.xyz;
        float distance_to_edge = dot(delta, second) + tire.second_plane.w;
        float edge_facing = -dot(radial, second) / max(radius, 0.00001f);
        // Keep the full flattening band even on a punctured tire. Only the
        // sidewall uses the narrower angular falloff.
        [branch]
        if (rubber > 0.0f && (edge_facing > 0.65f || distance_to_edge < 0.025f * tire.center_radius.w))
        {
            float other_bulge = tire.second_profile.x * tire.profile.y * side * smoothstep(0.65f, 0.98f, edge_facing);
            other_bulge *= 4.0f * wall * (1.0f - wall);
            // Overlapping patches share one sidewall. Use the stronger bulge,
            // tangent to the face which produced it.
            float3 side_offset = (axis - normal * dot(normal, axis)) * bulge;
            if (abs(other_bulge) > abs(bulge))
            {
                side_offset = (axis - second * dot(second, axis)) * other_bulge;
                lift = tire_lift(dot(normal, delta + side_offset) + tire.plane.w, tire.center_radius.w, tire.profile.x);
            }
            float other_lift = tire_lift(distance_to_edge + dot(second, side_offset), tire.center_radius.w, tire.second_profile.x);

            // Solve the two plane constraints together. Adding the two lifts
            // independently would double the displacement at a shallow corner.
            float cosine = tire.second_profile.y;
            float b = clamp((other_lift - cosine * lift) * tire.second_profile.z, 0.0f, other_lift);
            float a = max(lift - cosine * b, 0.0f);
            offset = normal * a + second * b + side_offset;

            // Both planes can reach the rim on a flat tire. Bound their
            // combined inward travel by the rubber remaining at this vertex.
            float inward = -dot(offset, radial) / max(radius, 0.00001f);
            offset *= saturate((radius - tire.axis_rim.w) / max(inward * rubber, 0.00001f));
        }
    }
    return rubber * offset;
}

void deform_tire(inout v_model vertex, int bone, float weight)
{
    int row = bone * 12;
    TirePose tire = load_tire(row);
    [branch]
    if (tire.profile.x > 0.0f)
    {
        float3 p = vertex.P.xyz;
        float3 offset = tire_offset(p, tire) * weight;
        vertex.P.xyz += offset;
        [branch]
        if (dot(offset, offset) > 0.0f)
        {
            // Differentiate the same deformation along the original tangent frame.
            // Shadow passes discard these calculations when only position is used.
            float step_size = max(0.0001f, 0.001f * tire.center_radius.w);
            float3 t = vertex.T + (tire_offset(p + step_size * vertex.T, tire) * weight - offset) / step_size;
            float3 b = vertex.B + (tire_offset(p + step_size * vertex.B, tire) * weight - offset) / step_size;
            float3 n = cross(t, b);
            if (dot(n, n) > 0.000001f)
            {
                float handedness = dot(cross(vertex.T, vertex.B), vertex.N) < 0.0f ? -1.0f : 1.0f;
                vertex.N = normalize(n) * handedness;
                vertex.T = normalize(t);
                vertex.B = cross(vertex.N, vertex.T) * handedness;
            }
        }
    }

#ifndef DISABLE_MOTION_VECTORS
    TirePose previous = load_tire(row + 6);
    [branch]
    if (previous.profile.x > 0.0f)
    {
        vertex.P_old.xyz += tire_offset(vertex.P_old.xyz, previous) * weight;
    }
#endif
}

#endif
