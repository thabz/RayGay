
#include "cameras/pinhole.h"
#include "math/functions.h"
#include "ray.h"

Ray Orthographic::_getRay(double x, double y) {
  const Vector direction = getDirection();
  const Vector vertical = Vector::xProduct(right, direction);
  const Vector offset =
      right * (x - 0.5) + vertical * ((y - 0.5) * aspectRatio());
  return Ray(position + offset * width, direction, 1.0);
}

Pinhole::Pinhole() : Camera() {}

Ray Pinhole::_getRay(const double x, const double y) {
  double du = -au + (2.0 * au * x);
  double dv = -av + (2.0 * av * y);
  Vector dir = basis * Vector(du, dv, -1);
  Vector pos = position;
  dir.normalize();
  return Ray(pos, dir, 1.0);
}
