
#ifndef CAMERAS_PINHOLE_H
#define CAMERAS_PINHOLE_H

#include "cameras/camera.h"

/**
 * A pinhole camera.
 */
class Pinhole : public Camera {

public:
  Pinhole();

protected:
  Ray _getRay(const double x, const double y);
};

// Parallel rays, with the horizontal film width in scene units.
class Orthographic : public Camera {
public:
  explicit Orthographic(double width) : width(width) { setFieldOfView(90); }

protected:
  Ray _getRay(double x, double y) override;

private:
  double width;
};

#endif
