"""3D illustration of the orthogonal projection onto the model space J(X)."""

import matplotlib.pyplot as plt
import numpy as np


def create_plot():
    """Create and return a 3D illustration of an orthogonal projection."""
    fig = plt.figure(figsize=(9, 7))
    ax = fig.add_subplot(111, projection="3d")
    fig.subplots_adjust(left=0.02, right=0.96, top=0.98, bottom=0.04)

    origin = np.array([0.0, 0.0, 0.0])
    y_hat = np.array([1.35, 1.05, 0.0])
    y = np.array([1.35, 1.05, 1.8])
    j0_direction = np.array([1.0, 0.3, 0.0])
    y_hat_0 = (
        np.dot(y_hat, j0_direction)
        / np.dot(j0_direction, j0_direction)
        * j0_direction
    )
    # Model space J(X), shown as a translucent plane.
    plane_x, plane_y = np.meshgrid(
        np.linspace(-0.45, 2.5, 2),
        np.linspace(-0.25, 2.45, 2),
    )
    plane_z = np.zeros_like(plane_x)
    ax.plot_surface(
        plane_x,
        plane_y,
        plane_z,
        color="#5279a8",
        alpha=0.28,
        shade=False,
        edgecolor="#8c9aaa",
        linewidth=0.5,
    )

    def vector(start, end, color, linewidth=2.5, linestyle="-"):
        direction = end - start
        ax.quiver(
            *start,
            *direction,
            color=color,
            linewidth=linewidth,
            linestyle=linestyle,
            arrow_length_ratio=0.09,
        )

    blue = "#356b9a"
    green = "#4b9b70"
    red = "#c65359"
    purple = "#8170b5"
    orange = "#d79543"

    vector(origin, y_hat, green, 3.0)
    vector(origin, y, red, 3.0)

    # J_0 is a subspace of J(X); project Y onto both spaces.
    j0_end = j0_direction * 2.35
    ax.plot(
        [0.0, j0_end[0]],
        [0.0, j0_end[1]],
        [0.0, 0.0],
        color=blue,
        linewidth=1.8,
        linestyle="-.",
    )
    ax.plot(
        [y_hat_0[0], y[0]],
        [y_hat_0[1], y[1]],
        [y_hat_0[2], y[2]],
        color=orange,
        linewidth=2.5,
        linestyle="--",
    )

    # The residual is perpendicular to J(X), since it points along the z-axis.
    ax.plot(
        [y_hat[0], y[0]],
        [y_hat[1], y[1]],
        [y_hat[2], y[2]],
        color=purple,
        linewidth=2.7,
        linestyle="--",
    )

    ax.scatter(*origin, color="#26384a", s=24, depthshade=False)
    ax.scatter(*y_hat, color=green, s=48, depthshade=False)
    ax.scatter(*y_hat_0, color=orange, s=48, depthshade=False)
    ax.scatter(*y, color=red, s=48, depthshade=False)

    # Right-angle marker between the residual and the model space.
    corner = y_hat + np.array([-0.13, 0.0, 0.0])
    upper_corner = corner + np.array([0.0, 0.0, 0.13])
    upper_projection = y_hat + np.array([0.0, 0.0, 0.13])
    marker = np.vstack((corner, upper_corner, upper_projection))
    ax.plot(
        marker[:, 0],
        marker[:, 1],
        marker[:, 2],
        color="black",
        linewidth=1.5,
    )

    # A second right-angle marker shows the projection onto J_0.
    u = j0_direction / np.linalg.norm(j0_direction)
    epsilon_0_direction = y - y_hat_0
    v = epsilon_0_direction / np.linalg.norm(epsilon_0_direction)
    marker_size = 0.11
    marker_0 = np.vstack(
        (
            y_hat_0 + marker_size * u,
            y_hat_0 + marker_size * (u + v),
            y_hat_0 + marker_size * v,
        )
    )
    ax.plot(
        marker_0[:, 0],
        marker_0[:, 1],
        marker_0[:, 2],
        color="black",
        linewidth=1.3,
    )

    ax.text(*(y + [0.08, 0.0, 0.08]), r"$Y$", color=red, fontsize=15, weight="bold")
    ax.text(
        *(y_hat + [0.08, 0.02, 0.05]),
        r"$\hat{Y}$",
        color=green,
        fontsize=14,
        weight="bold",
    )
    ax.text(
        *(y_hat_0 + [-0.28, -0.17, 0.08]),
        r"$\hat{Y}_0$",
        color=orange,
        fontsize=13,
        weight="bold",
    )
    ax.text(
        *(np.array([y[0], y[1], 0.9]) + [0.08, 0.0, 0.0]),
        r"$\hat{\epsilon}$",
        color=purple,
        fontsize=13,
        weight="bold",
    )
    ax.text(
        *((y_hat_0 + y) / 2 + [-0.3, 0.08, 0.02]),
        r"$\hat{\epsilon}_0$",
        color=orange,
        fontsize=13,
        weight="bold",
    )
    ax.text(1.75, 1.75, 0.02, r"$J(X)$", color=blue, fontsize=12)
    ax.text(1.9, 0.52, 0.02, r"$J_0$", color=blue, fontsize=12)

    ax.set_xlim(-0.35, 2.5)
    ax.set_ylim(-0.25, 2.5)
    ax.set_zlim(-0.05, 2.3)
    ax.set_box_aspect((1, 1, 0.85))
    ax.view_init(elev=25, azim=-58)
    ax.set_xlabel("")
    ax.set_ylabel("")
    ax.set_zlabel("")
    ax.set_title("")
    ax.grid(True, color="#b8b8b8", linewidth=0.7, alpha=0.8)
    for axis in (ax.xaxis, ax.yaxis, ax.zaxis):
        axis.pane.fill = False
        axis.pane.set_edgecolor("#d9d9d9")
        axis._axinfo["grid"]["color"] = (0.72, 0.72, 0.72, 0.75)
        axis._axinfo["grid"]["linewidth"] = 0.7

    return fig, ax


if __name__ == "__main__":
    create_plot()
    plt.show()
