-- | Where Venus and the Earth are.  Distances are in astronomical units, and
-- angles in degrees unless a name says otherwise.
--
-- The orbits are Kepler ellipses that change slowly, with the elements JPL
-- fitted for 3000 BC to 3000 AD (https://ssd.jpl.nasa.gov/planets/approx_pos.html,
-- table 2a).  They are good to about an arcminute, seen from the Sun.
module Orbit
  ( V3 (..), Ellipse (..), Planet, venus, earth, ellipse, position, onEllipse, ascending
  , Sight (..), sight, sunRadius, venusRadius, sind, cosd
  ) where

import Calendar (Days)

data V3 = V3 !Double !Double !Double deriving (Show, Eq)

-- | An orbit at some moment, and where the planet is on it.
data Ellipse = Ellipse
  { axis :: !Double         -- ^ semi-major axis
  , ecc :: !Double
  , incl :: !Double
  , meanLong :: !Double
  , periLong :: !Double     -- ^ longitude of the perihelion
  , nodeLong :: !Double     -- ^ longitude of the ascending node
  }

-- | The orbit at J2000, and its change per century.
data Planet = Planet Ellipse Ellipse

venus, earth :: Planet
venus = Planet
  (Ellipse 0.72332102 0.00676399 3.39777545 181.97970850 131.76755713 76.67261496)
  (Ellipse (-0.00000026) (-0.00005107) 0.00043494 58517.81560260 0.05679648 (-0.27274174))
earth = Planet
  (Ellipse 1.00000018 0.01673163 (-0.00054346) 100.46691572 102.93005885 (-5.11260389))
  (Ellipse (-0.00000003) (-0.00003661) (-0.01337178) 35999.37306329 0.31795260 (-0.24123856))

ellipse :: Planet -> Days -> Ellipse
ellipse (Planet p q) t = Ellipse (f axis) (f ecc) (f incl) (f meanLong) (f periLong) (f nodeLong)
  where
    f g = g p + g q * c
    c = t / 36525

-- | The position relative to the Sun.  The x and y axes are in the plane of
-- the Earth's orbit in 2000, z is north.
position :: Planet -> Days -> V3
position planet t = fromOrbit e (axis e * (cos u - ecc e)) (axis e * sqrt (1 - ecc e * ecc e) * sin u)
  where
    e = ellipse planet t
    m = rad (wrap (meanLong e - periLong e))
    -- Kepler's equation: the ellipses are almost circles, so this converges at once
    u = newton (newton (m + ecc e * sin m))
    newton x = x - (x - ecc e * sin x - m) / (1 - ecc e * cos x)

-- | The point of an orbit in a direction from the Sun, given as a longitude.
onEllipse :: Ellipse -> Double -> V3
onEllipse e long = fromOrbit e (r * cosd v) (r * sind v)
  where
    v = long - periLong e
    r = axis e * (1 - ecc e * ecc e) / (1 + ecc e * cosd v)

-- | From coordinates in the plane of the orbit, x towards the perihelion.
fromOrbit :: Ellipse -> Double -> Double -> V3
fromOrbit e x y = V3 (co * p - so * ci * q) (so * p + co * ci * q) (si * q)
  where
    w = periLong e - nodeLong e
    p = cosd w * x - sind w * y    -- towards the node
    q = sind w * x + cosd w * y
    (so, co) = (sind (nodeLong e), cosd (nodeLong e))
    (si, ci) = (sind (incl e), cosd (incl e))

-- | The longitude at which Venus comes up through the plane of the Earth's orbit.
ascending :: Days -> Double
ascending t = deg (atan2 (vx * ez - vz * ex) (vz * ey - vy * ez))
  where
    -- the line where the planes meet is the cross product of their normals
    V3 vx vy vz = normal (ellipse venus t)
    V3 ex ey ez = normal (ellipse earth t)
    normal e = V3 (sind (nodeLong e) * sind (incl e)) (negate (cosd (nodeLong e) * sind (incl e))) (cosd (incl e))

-- | Venus as seen from the centre of the Earth, relative to the Sun.
data Sight = Sight
  { east :: !Double         -- ^ to the left, when north is up
  , north :: !Double
  , venusDist :: !Double
  , sunDist :: !Double
  } deriving (Show, Eq)

sight :: Days -> Sight
sight t = Sight
  { east = deg (atan2 (sx * wy - sy * wx) (sx * wx + sy * wy))
  , north = deg (asin (wz / dv) - asin (sz / ds))
  , venusDist = dv
  , sunDist = ds
  }
  where
    V3 vx vy vz = position venus t
    V3 ex ey ez = position earth t
    (sx, sy, sz) = (negate ex, negate ey, negate ez)
    (wx, wy, wz) = (vx - ex, vy - ey, vz - ez)
    dv = sqrt (wx * wx + wy * wy + wz * wz)
    ds = sqrt (sx * sx + sy * sy + sz * sz)

-- | Apparent radii.
sunRadius, venusRadius :: Sight -> Double
sunRadius s = deg (asin (0.0046505 / sunDist s))
venusRadius s = deg (asin (0.000040454 / venusDist s))

-- | To between -180 and 180.
wrap :: Double -> Double
wrap x = x - 360 * fromIntegral (floor (x / 360 + 0.5) :: Int)

rad, deg, sind, cosd :: Double -> Double
rad x = x * pi / 180
deg x = x * 180 / pi
sind = sin . rad
cosd = cos . rad
