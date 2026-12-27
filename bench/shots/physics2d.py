"""physics2d - Box2D-like 2D physics encapsulated for the SVG 2D module.

Backend: pymunk (Chipmunk2D, Box2D-class rigid-body engine) when importable;
otherwise a minimal built-in 'box2d-lite' fallback (gravity, circle/box vs
static AABB + circle-circle, restitution, friction, spring joints).
Coordinates: pixels, y down (SVG space). Gravity default +900 px/s^2.
"""
import math
try:
    import pymunk
    BACKEND = "pymunk-" + pymunk.version + " (Chipmunk2D)"
except Exception:
    pymunk = None
    BACKEND = "box2d-lite (built-in fallback)"

class Body:
    def __init__(self, kind, x, y, w=0, h=0, r=0, color="#888", label=""):
        self.kind, self.x, self.y, self.w, self.h, self.r = kind, x, y, w, h, r
        self.color, self.label, self.angle = color, label, 0.0
        self.vx = self.vy = self.av = 0.0
        self._pm = None

class World:
    def __init__(self, gravity=900.0):
        self.gravity = gravity
        self.bodies, self.statics, self.springs = [], [], []
        self.space = None
        if pymunk:
            self.space = pymunk.Space()
            self.space.gravity = (0, gravity)
            self.space.damping = 0.999
    def add_ball(self, x, y, r, color="#e74c3c", label="", restitution=0.6, friction=0.5, density=1.0):
        b = Body("ball", x, y, r=r, color=color, label=label)
        if self.space:
            m = density * math.pi * r * r / 1000.0
            body = pymunk.Body(m, pymunk.moment_for_circle(m, 0, r))
            body.position = (x, y)
            shape = pymunk.Circle(body, r)
            shape.elasticity, shape.friction = restitution, friction
            self.space.add(body, shape); b._pm = body
        b.restitution, b.friction = restitution, friction
        self.bodies.append(b); return b
    def add_box(self, x, y, w, h, color="#3498db", label="", angle=0.0, restitution=0.3, friction=0.7, density=1.0):
        b = Body("box", x, y, w=w, h=h, color=color, label=label); b.angle = angle
        if self.space:
            m = density * w * h / 1000.0
            body = pymunk.Body(m, pymunk.moment_for_box(m, (w, h)))
            body.position = (x, y); body.angle = angle
            shape = pymunk.Poly.create_box(body, (w, h))
            shape.elasticity, shape.friction = restitution, friction
            self.space.add(body, shape); b._pm = body
        b.restitution, b.friction = restitution, friction
        self.bodies.append(b); return b
    def add_static_box(self, x, y, w, h, color="#2c3e50", label=""):
        s = Body("static", x, y, w=w, h=h, color=color, label=label)
        if self.space:
            shape = pymunk.Poly.create_box(self.space.static_body, (w, h), radius=1)
            shape.body.position = (0, 0)
            # create_box centred at origin of static body: use transform via Poly vertices
            vs = [(x-w/2, y-h/2), (x+w/2, y-h/2), (x+w/2, y+h/2), (x-w/2, y+h/2)]
            shape = pymunk.Poly(self.space.static_body, vs)
            shape.elasticity, shape.friction = 0.4, 0.9
            self.space.add(shape)
        self.statics.append(s); return s
    def add_spring(self, a, b, rest=None, stiffness=200.0, damping=5.0):
        if rest is None: rest = math.hypot(a.x-b.x, a.y-b.y)
        if self.space and a._pm is not None and b._pm is not None:
            j = pymunk.DampedSpring(a._pm, b._pm, (0,0), (0,0), rest, stiffness, damping)
            self.space.add(j)
        self.springs.append((a, b, rest, stiffness, damping))
    def step(self, dt=1/60.0, substeps=2):
        if self.space:
            for _ in range(substeps): self.space.step(dt/substeps)
            for b in self.bodies:
                b.x, b.y = b._pm.position; b.angle = b._pm.angle
                b.vx, b.vy = b._pm.velocity
            return
        # box2d-lite fallback
        for _ in range(substeps):
            h = dt/substeps
            for a, b, rest, k, c in self.springs:
                dx, dy = b.x-a.x, b.y-a.y; d = math.hypot(dx, dy) or 1
                f = k*(d-rest)/d
                a.vx += f*dx*h; a.vy += f*dy*h; b.vx -= f*dx*h; b.vy -= f*dy*h
            for b in self.bodies:
                b.vy += self.gravity*h; b.x += b.vx*h; b.y += b.vy*h; b.angle += b.av*h
                hw = b.r if b.kind == "ball" else b.w/2
                hh = b.r if b.kind == "ball" else b.h/2
                for s in self.statics:
                    if abs(b.x-s.x) < hw+s.w/2 and abs(b.y-s.y) < hh+s.h/2:
                        oy = hh+s.h/2-abs(b.y-s.y); ox = hw+s.w/2-abs(b.x-s.x)
                        if oy < ox:
                            b.y += -oy if b.y < s.y else oy
                            b.vy = -b.vy*b.restitution; b.vx *= (1-b.friction*0.3)
                            if abs(b.vy) < 30: b.vy = 0
                        else:
                            b.x += -ox if b.x < s.x else ox; b.vx = -b.vx*b.restitution
            for i, a in enumerate(self.bodies):
                for b in self.bodies[i+1:]:
                    ra = a.r if a.kind=="ball" else max(a.w,a.h)/2
                    rb = b.r if b.kind=="ball" else max(b.w,b.h)/2
                    dx, dy = b.x-a.x, b.y-a.y; d = math.hypot(dx,dy)
                    if 0 < d < ra+rb:
                        push = (ra+rb-d)/2; ux, uy = dx/d, dy/d
                        a.x -= ux*push; a.y -= uy*push; b.x += ux*push; b.y += uy*push
                        a.vx, b.vx = b.vx*0.8, a.vx*0.8; a.vy, b.vy = b.vy*0.8, a.vy*0.8
