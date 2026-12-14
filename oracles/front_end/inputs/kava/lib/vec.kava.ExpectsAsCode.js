// kava/lib/vec.kava: points and turns in 3D, V3 and Quat and their math,
// as Roc's linalg/Vec3.roc and linalg/Quat.roc have them, with the axes and
// the zero vector. The scenes' programs put it first after
// kava/lib/math.kava (each program's manifest, canvas/*/*.program, lists
// its files in order).

                                              
                                                           

// ── Vec3 (linalg/Vec3.roc) ──

function vec3(x        , y        , z        )     { return { x: x, y: y, z: z }; }
function vec3_add(a    , b    )     { return { x: a.x + b.x, y: a.y + b.y, z: a.z + b.z }; }
function vec3_sub(a    , b    )     { return { x: a.x - b.x, y: a.y - b.y, z: a.z - b.z }; }
function vec3_scale(a    , k        )     { return { x: a.x * k, y: a.y * k, z: a.z * k }; }
function vec3_dot(a    , b    )         { return a.x * b.x + a.y * b.y + a.z * b.z; }
function vec3_cross(a    , b    )     {
	return { x: a.y * b.z - a.z * b.y, y: a.z * b.x - a.x * b.z, z: a.x * b.y - a.y * b.x };
}
function vec3_length(a    )         { return Math.sqrt(vec3_dot(a, a)); }
function vec3_normalize(a    )     {
	const n         = vec3_length(a);
	if (n === 0) return { x: 0, y: 0, z: 0 };
	return { x: a.x / n, y: a.y / n, z: a.z / n };
}
function vec3_lerp(a    , b    , s        )     {
	return { x: a.x + (b.x - a.x) * s, y: a.y + (b.y - a.y) * s, z: a.z + (b.z - a.z) * s };
}

// ── Quat (linalg/Quat.roc): unit quaternions, mul(a, b) applies b first ──

function quat_identity()       { return { x: 0, y: 0, z: 0, w: 1 }; }
function quat_from_axis_angle(axis    , angle        )       {
	const half         = angle / 2;
	const s         = math_sin(half);
	const n     = vec3_normalize(axis);
	return { x: n.x * s, y: n.y * s, z: n.z * s, w: math_cos(half) };
}
function quat_from_yaw(yaw        )       { return quat_from_axis_angle(vec3(0, 1, 0), yaw); }
function quat_mul(a      , b      )       {
	return {
		x: a.w * b.x + a.x * b.w + a.y * b.z - a.z * b.y,
		y: a.w * b.y - a.x * b.z + a.y * b.w + a.z * b.x,
		z: a.w * b.z + a.x * b.y - a.y * b.x + a.z * b.w,
		w: a.w * b.w - a.x * b.x - a.y * b.y - a.z * b.z,
	};
}
function quat_conjugate(q      )       { return { x: -q.x, y: -q.y, z: -q.z, w: q.w }; }
function quat_between(a    , b    )       {
	const w         = 1 + vec3_dot(a, b);
	if (w < 0.000001) {
		const side     = Math.abs(a.x) < 0.9 ? vec3(1, 0, 0) : vec3(0, 0, 1);
		const axis     = vec3_normalize(vec3_cross(a, side));
		return { x: axis.x, y: axis.y, z: axis.z, w: 0 };
	}
	const c     = vec3_cross(a, b);
	const n         = Math.sqrt(c.x * c.x + c.y * c.y + c.z * c.z + w * w);
	return { x: c.x / n, y: c.y / n, z: c.z / n, w: w / n };
}
function quat_rotate(v    , q      )     {
	const u     = { x: q.x, y: q.y, z: q.z };
	const t     = vec3_scale(vec3_cross(u, v), 2);
	return vec3_add(v, vec3_add(vec3_scale(t, q.w), vec3_cross(u, t)));
}

// ── Axes and the zero vector ──

const X_AXIS     = vec3(1, 0, 0);
const Z_AXIS     = vec3(0, 0, 1);
const UP_AXIS     = vec3(0, 1, 0);

// A point no list starts with (a walk's first), and a figure's nudge of
// nothing; declared here, above the meshes (kava/lib/mesh.kava), whose
// faces read it as they load.
const NO_NUDGE     = { x: 0, y: 0, z: 0 };
