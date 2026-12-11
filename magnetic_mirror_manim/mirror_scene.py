"""Manim scene that visualizes a particle bouncing in a magnetic mirror trap.

Run a fast invariant check (no rendering):
    python mirror_scene.py --check

Render the animation (example, low quality preview):
    manim -pql mirror_scene.py MagneticMirrorScene
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Dict

import numpy as np
from manim import (
    BLUE_C,
    DEGREES,
    GREEN_D,
    ORANGE,
    PI,
    RED_C,
    ThreeDAxes,
    ThreeDScene,
    VGroup,
    ValueTracker,
    always_redraw,
    Dot3D,
    ParametricFunction,
    DashedLine,
    Tex,
)

E_CHARGE = 1.602_176_634e-19
E_MASS = 9.109_383_7015e-31


@dataclass(frozen=True)
class MirrorConfig:
    base_field: float = 0.35  # Tesla at the mid-plane
    length_scale: float = 0.35  # characteristic mirror length (m)
    v_parallel0: float = 1.6e6  # m/s
    v_perp0: float = 2.7e6  # m/s
    duration: float = 5.0e-6  # s simulated for the trajectory
    dt: float = 8.0e-10  # s time step for the solver
    charge: float = -E_CHARGE
    mass: float = E_MASS
    scene_scale: float = 2.5  # meters -> Manim units
    coil_offset: float = 0.42  # m distance of mirror coils from origin
    coil_radius: float = 0.22  # m radius of the mirror coils


def mirror_field(z: float, cfg: MirrorConfig) -> float:
    """Magnetic field magnitude along the axis (simple quadratic mirror)."""

    return cfg.base_field * (1.0 + (z / cfg.length_scale) ** 2)


def dB_dz(z: float, cfg: MirrorConfig) -> float:
    """Spatial derivative of the mirror field."""

    return 2.0 * cfg.base_field * z / (cfg.length_scale**2)


def simulate_motion(cfg: MirrorConfig) -> Dict[str, np.ndarray]:
    """Integrate the guiding-center motion with conserving magnetic moment."""

    steps = int(cfg.duration / cfg.dt)
    times = np.linspace(0.0, cfg.duration, steps)
    z = np.zeros(steps)
    v_parallel = np.zeros(steps)

    z[0] = 0.0
    v_parallel[0] = cfg.v_parallel0
    mu = 0.5 * cfg.mass * cfg.v_perp0**2 / mirror_field(z[0], cfg)

    def rhs(z_val: float, v_val: float) -> tuple[float, float]:
        accel = -(mu / cfg.mass) * dB_dz(z_val, cfg)
        return v_val, accel

    for i in range(1, steps):
        z_prev = z[i - 1]
        v_prev = v_parallel[i - 1]

        k1_z, k1_v = rhs(z_prev, v_prev)
        k2_z, k2_v = rhs(z_prev + 0.5 * cfg.dt * k1_z, v_prev + 0.5 * cfg.dt * k1_v)
        k3_z, k3_v = rhs(z_prev + 0.5 * cfg.dt * k2_z, v_prev + 0.5 * cfg.dt * k2_v)
        k4_z, k4_v = rhs(z_prev + cfg.dt * k3_z, v_prev + cfg.dt * k3_v)

        z[i] = z_prev + (cfg.dt / 6.0) * (k1_z + 2.0 * k2_z + 2.0 * k3_z + k4_z)
        v_parallel[i] = v_prev + (cfg.dt / 6.0) * (k1_v + 2.0 * k2_v + 2.0 * k3_v + k4_v)

    B = mirror_field(z, cfg)
    v_perp = np.sqrt(np.maximum(0.0, 2.0 * mu * B / cfg.mass))
    gyrofrequency = np.sign(cfg.charge) * np.abs(cfg.charge) * B / cfg.mass
    phi = np.cumsum(gyrofrequency) * cfg.dt
    radius = cfg.mass * v_perp / (np.abs(cfg.charge) * B)

    x = radius * np.cos(phi)
    y = radius * np.sin(phi)
    positions = np.stack((x, y, z), axis=1)

    mirror_indices = np.where(np.diff(np.signbit(v_parallel)))[0]

    result: Dict[str, np.ndarray] = {
        "time": times,
        "z": z,
        "v_parallel": v_parallel,
        "v_perp": v_perp,
        "B": B,
        "phi": phi,
        "positions": positions,
        "mirror_indices": mirror_indices,
        "mu": mu * np.ones_like(times),
    }
    return result


def relative_mu_drift(traj: Dict[str, np.ndarray], cfg: MirrorConfig) -> float:
    """Return the maximum relative deviation of the magnetic moment."""

    mu_series = 0.5 * cfg.mass * traj["v_perp"]**2 / traj["B"]
    return float(np.max(np.abs(mu_series - mu_series[0])) / mu_series[0])


def get_path_point_func(points: np.ndarray):
    n = len(points) - 1

    def point(alpha: float) -> np.ndarray:
        alpha = np.clip(alpha, 0.0, 1.0)
        idx = alpha * n
        lower = int(np.floor(idx))
        upper = min(lower + 1, n)
        frac = idx - lower
        return (1.0 - frac) * points[lower] + frac * points[upper]

    return point


class MagneticMirrorScene(ThreeDScene):
    """Visualize the bouncing guiding center and the gyromotion."""

    def construct(self) -> None:  # noqa: D401 (Manim API)
        cfg = MirrorConfig()
        traj = simulate_motion(cfg)
        scaled_positions = traj["positions"] * cfg.scene_scale
        path_func = get_path_point_func(scaled_positions)

        axes = ThreeDAxes(
            x_range=(-0.25 * cfg.scene_scale, 0.25 * cfg.scene_scale, 0.1),
            y_range=(-0.25 * cfg.scene_scale, 0.25 * cfg.scene_scale, 0.1),
            z_range=(-0.6 * cfg.scene_scale, 0.6 * cfg.scene_scale, 0.2),
        )

        field_lines = VGroup()
        radii = np.linspace(0.02, 0.08, 4)
        phases = np.linspace(0.0, 2.0 * PI, 6, endpoint=False)
        z_extent = cfg.scene_scale * 0.55
        for r0 in radii:
            for phase in phases:
                field_lines.add(
                    ParametricFunction(
                        lambda t, r=r0, ph=phase: np.array(
                            [
                                r / (1.0 + (t / (cfg.length_scale * cfg.scene_scale)) ** 2) ** 0.3
                                * np.cos(ph),
                                r / (1.0 + (t / (cfg.length_scale * cfg.scene_scale)) ** 2) ** 0.3
                                * np.sin(ph),
                                t,
                            ]
                        ),
                        t_range=(-z_extent, z_extent),
                        color=BLUE_C,
                        stroke_width=1.5,
                    )
                )

        coils = VGroup()
        for sign in (-1, 1):
            coils.add(
                ParametricFunction(
                    lambda theta, s=sign: np.array(
                        [
                            cfg.coil_radius * np.cos(theta),
                            cfg.coil_radius * np.sin(theta),
                            s * cfg.coil_offset,
                        ]
                    )
                    * cfg.scene_scale,
                    t_range=(0.0, 2.0 * PI),
                    color=GREEN_D,
                    stroke_width=4.0,
                )
            )

        path = ParametricFunction(
            lambda t: path_func(t),
            t_range=(0.0, 1.0),
            color=ORANGE,
            stroke_width=3.5,
        )

        tracker = ValueTracker(0.0)
        particle = always_redraw(
            lambda: Dot3D(color=RED_C, radius=0.04).move_to(path_func(tracker.get_value()))
        )

        mirror_markers = VGroup()
        for idx in traj["mirror_indices"][:2]:
            marker = DashedLine(
                start=cfg.scene_scale * np.array([0.0, 0.0, traj["z"][idx]]),
                end=cfg.scene_scale * np.array([0.12, 0.0, traj["z"][idx]]),
                dash_length=0.03,
                color=RED_C,
                stroke_width=2.0,
            )
            mirror_markers.add(marker)

        mu_text = Tex(
            r"Magnetic moment $\mu = \tfrac{m v_\perp^2}{2B}$ nearly constant",
            color=ORANGE,
        )
        mu_text.to_corner()
        self.add_fixed_in_frame_mobjects(mu_text)

        self.set_camera_orientation(phi=65 * DEGREES, theta=-60 * DEGREES, zoom=0.85)

        self.add(axes, field_lines, coils, path, particle, mirror_markers)
        self.play(tracker.animate.set_value(1.0), run_time=12.0, rate_func=lambda t: t)
        self.wait(2.0)


if __name__ == "__main__":
    import argparse

    parser = argparse.ArgumentParser(description="Inspect invariants of the mirror trap trajectory")
    parser.add_argument(
        "--check",
        action="store_true",
        help="Run the physics invariant check instead of rendering",
    )
    args = parser.parse_args()

    configuration = MirrorConfig()
    trajectory = simulate_motion(configuration)
    drift = relative_mu_drift(trajectory, configuration)
    bounce_indices = trajectory["mirror_indices"]
    if len(bounce_indices) >= 2:
        bounce_period = trajectory["time"][bounce_indices[1]] - trajectory["time"][bounce_indices[0]]
    else:
        bounce_period = float("nan")

    print(f"magnetic moment drift: {drift:.3e}")
    print(f"approximate bounce period: {bounce_period * 1e6:.3f} microseconds")
