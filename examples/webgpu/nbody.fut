import "../3d-vectors"

module vec3 = mk_vspace_3d f32

type mass = f32
type position = vec3.vector
type acceleration = vec3.vector
type velocity = vec3.vector

type pointmass =
  { position: position
  , mass: mass
  }

type body =
  { position: position
  , mass: mass
  , velocity: velocity
  }

def pointmass ({position, mass, velocity = _}: body) : pointmass =
  {position, mass}

def accel (epsilon: f32) (x: pointmass) (y: pointmass) : velocity =
  let r = vec3.(y.position - x.position)
  let rsqr = vec3.dot r r + epsilon * epsilon
  let invr = 1.0f32 / f32.sqrt rsqr
  let invr3 = invr * invr * invr
  let s = y.mass * invr3
  in vec3.scale s r

def advance_body (time_step: f32) (body: body) (acc: acceleration) : body =
  let position = vec3.(body.position + scale time_step body.velocity)
  let velocity = vec3.(body.velocity + scale time_step acc)
  in {position, mass = body.mass, velocity}

-- The inner sum is a sequential loop rather than a map-reduce, because the
-- WebGPU backend cannot yet handle the tiled kernel produced for the latter.
def calc_accels [n] (epsilon: f32) (bodies: [n]pointmass) : [n]acceleration =
  let move (body: pointmass) =
    loop acc = {x = 0f32, y = 0f32, z = 0f32}
    for b in bodies do
      vec3.(acc + accel epsilon body b)
  in map move bodies

def advance_bodies [n] (epsilon: f32) (time_step: f32) (bodies: [n]body) : [n]body =
  let accels = calc_accels epsilon (map pointmass bodies)
  in map2 (advance_body time_step) bodies accels

type rotation =
  ( (f32, f32, f32)
  , (f32, f32, f32)
  , (f32, f32, f32)
  )

def rotate_point (rotation: rotation) ({x, y, z}: position) : position =
  { x = x * rotation.0.0 + y * rotation.1.0 + z * rotation.2.0
  , y = x * rotation.0.1 + y * rotation.1.1 + z * rotation.2.1
  , z = x * rotation.0.2 + y * rotation.1.2 + z * rotation.2.2
  }

def rotate_points [n] (rotation: rotation) (ps: [n]position) : [n]position =
  map (rotate_point rotation) ps

def rotate_x_matrix (angle: f32) : rotation =
  ( (1f32, 0f32, 0f32)
  , (0f32, f32.cos angle, -f32.sin angle)
  , (0f32, f32.sin angle, f32.cos angle)
  )

def rotate_y_matrix (angle: f32) : rotation =
  ( (f32.cos angle, 0f32, f32.sin angle)
  , (0f32, 1f32, 0f32)
  , (-f32.sin angle, 0f32, f32.cos angle)
  )

def rotmult (x: rotation) (y: rotation) : rotation =
  let dot a b = a.0 * b.0 + a.1 * b.1 + a.2 * b.2
  in ( ( dot (x.0.0, x.1.0, x.2.0) y.0
       , dot (x.0.1, x.1.1, x.2.1) y.0
       , dot (x.0.2, x.1.2, x.2.2) y.0
       )
     , ( dot (x.0.0, x.1.0, x.2.0) y.1
       , dot (x.0.1, x.1.1, x.2.1) y.1
       , dot (x.0.2, x.1.2, x.2.2) y.1
       )
     , ( dot (x.0.0, x.1.0, x.2.0) y.2
       , dot (x.0.1, x.1.1, x.2.1) y.2
       , dot (x.0.2, x.1.2, x.2.2) y.2
       )
     )

def rotation (x_rotation: f32) (y_rotation: f32) : rotation =
  rotmult (rotate_x_matrix x_rotation) (rotate_y_matrix y_rotation)

def inverse_rotation (x_rotation: f32) (y_rotation: f32) : rotation =
  rotmult (rotate_y_matrix y_rotation) (rotate_x_matrix x_rotation)

-- Orthographic perspective.
def render_point (h: i64)
                 (w: i64)
                 {x = x_ul: f32, y = y_ul: f32}
                 {x = x_br: f32, y = y_br: f32}
                 (max_mass: f32)
                 ({x, y, z = _}: position)
                 (m: f32)
                 (shade: f32) : (i64, u32) =
  -- Draw nothing if the point is outside the viewport.
  if x < x_ul || x > x_br || y < y_ul || y > y_br
  then (-1, 0)
  else -- Normalise x,y to positions in interval (0,1) within the viewport.
       let x' = (x - x_ul) / (x_br - x_ul)
       let y' = (y - y_ul) / (y_br - y_ul)
       -- Convert x',y' to screen coordinate space.
       let x'' = i64.f32 (x' * f32.i64 (w))
       let y'' = i64.f32 (y' * f32.i64 (h))
       let intensity =
         if m >= max_mass
         then 255
         else 128 + u32.f32 ((m / max_mass) * 128)
       -- Dim the colour by the shade.
       let rg = u32.f32 (f32.u32 intensity * shade)
       let b = u32.f32 (255 * shade)
       -- Bytes in RGBA order, as expected by a HTML canvas.
       let colour =
         0xFF000000
         | (b << 16)
         | (rg << 8)
         | rg
       in (y'' * w + x'', colour)

def epsilon : f32 = 50

entry mk_bodies (data: [][7]f32) : []body =
  map (\p ->
         { position = {x = p[0], y = p[1], z = p[2]}
         , mass = p[3]
         , velocity = {x = p[4], y = p[5], z = p[6]}
         })
      data

entry step [n] (time_step: f32) (bodies: [n]body) : [n]body =
  advance_bodies epsilon time_step bodies

-- With x pointing right and y pointing down on the screen, z points into it, so
-- the larger z, the further away a body is. Bodies are shaded from full
-- brightness for the nearest to 'min_shade' for the furthest, by the square of
-- their relative depth, so that only the back of the cloud fades. Since the
-- blue byte is the most significant one that varies, and is proportional to
-- the shade, taking the maximum of overlapping colours shows the nearest body.
def min_shade : f32 = 0.5

entry render (bodies: []body) height width x_ul y_ul x_br y_br rot_x rot_y =
  let background = 0xFF000000u32
  let ul = {x = x_ul, y = y_ul}
  let br = {x = x_br, y = y_br}
  let ps = rotate_points (rotation rot_x rot_y) (map (.position) bodies)
  let z_near = f32.minimum (map (.z) ps)
  let z_far = f32.maximum (map (.z) ps)
  let shade (p: position) =
    if z_far > z_near
    then let d = (p.z - z_near) / (z_far - z_near)
         in 1 - (1 - min_shade) * d * d
    else 1
  let (is, vs) =
    unzip (map3 (render_point height width ul br 1)
                ps
                (map (.mass) bodies)
                (map shade ps))
  in unflatten (hist u32.max background (height * width) is vs)
