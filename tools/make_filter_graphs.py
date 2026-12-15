#!/usr/bin/env python3
"""Generate before/after filter diagrams for xmldoc (PNG for PDF, animated GIF for HTML).

Requires only Python 3 stdlib + rsvg-convert + magick (ImageMagick) when regenerating.
Pre-rendered PNG/GIF outputs are checked into xmldoc/images/ so doc builds need no extra tools.
"""

from pathlib import Path
import subprocess
import tempfile

OUT_DIR = Path(__file__).resolve().parent.parent / "xmldoc" / "images"


def render_svg_to_png(svg_text: str, out_png: Path, width: int = 900) -> None:
    with tempfile.NamedTemporaryFile("w", suffix=".svg", delete=False, encoding="utf-8") as tmp:
        tmp.write(svg_text)
        tmp_path = Path(tmp.name)
    try:
        subprocess.run(
            ["rsvg-convert", "-w", str(width), "-o", str(out_png), str(tmp_path)],
            check=True,
        )
    finally:
        tmp_path.unlink(missing_ok=True)


def render_frames_to_gif(frames: list[str], out_gif: Path, delay_cs: int = 90, width: int = 900) -> None:
    with tempfile.TemporaryDirectory() as td:
        pngs = []
        for idx, svg in enumerate(frames):
            p = Path(td) / f"frame_{idx:02d}.png"
            render_svg_to_png(svg, p, width=width)
            pngs.append(str(p))
        subprocess.run(
            ["magick", "-delay", str(delay_cs), "-loop", "0", *pngs, str(out_gif)],
            check=True,
        )


def simplify_svg(step: int) -> str:
    # Dense straightaway -> curved bend -> straightaway (20 original points)
    orig = [
        (65, 300), (115, 300), (165, 299), (215, 300), (265, 301), (315, 300),
        (365, 295), (410, 278), (448, 248), (475, 205), (495, 160), (520, 128),
        (560, 114), (610, 112), (660, 113), (710, 112), (760, 112), (810, 113), (845, 112),
    ]
    # Kept subset: endpoints + key turn points (cutting/thinning the curve)
    kept_idx = [0, 6, 9, 12, 18]
    kept = [orig[i] for i in kept_idx]

    orig_pts = " ".join(f"{x},{y}" for x, y in orig)
    kept_pts = " ".join(f"{x},{y}" for x, y in kept)

    all_orig_circles = "\n".join(
        f'<circle cx="{x}" cy="{y}" r="5.5" fill="#9ca3af" stroke="#475569" stroke-width="1.5"/>'
        for x, y in orig
    )
    kept_circles = "\n".join(
        f'<circle cx="{x}" cy="{y}" r="8.5" fill="none" stroke="#0077e6" stroke-width="3"/>'
        f'<circle cx="{x}" cy="{y}" r="4.5" fill="#0077e6"/>'
        for x, y in kept
    )

    show_simplified = step >= 1
    show_dropped_x = step >= 2

    dropped_x = ""
    if show_dropped_x:
        dropped_x = "\n".join(
            f'<g stroke="#ef4444" stroke-width="2" opacity="0.85">'
            f'<line x1="{x-4}" y1="{y-4}" x2="{x+4}" y2="{y+4}"/>'
            f'<line x1="{x-4}" y1="{y+4}" x2="{x+4}" y2="{y-4}"/>'
            f'</g>'
            for i, (x, y) in enumerate(orig)
            if i not in kept_idx
        )

    simp_layer = ""
    if show_simplified:
        simp_layer = f"""
        <polyline points="{kept_pts}" fill="none" stroke="#0077e6" stroke-width="3.5" stroke-linejoin="round"/>
        {kept_circles}
        """

    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 420" font-family="system-ui, -apple-system, sans-serif">
  <rect width="900" height="420" fill="#ffffff"/>
  <rect x="24" y="20" width="852" height="380" rx="10" fill="#f8fafc" stroke="#cbd5e1" stroke-width="1.5"/>
  <text x="450" y="54" text-anchor="middle" font-size="22" font-weight="700" fill="#0f172a">Effect of the Simplify Filter ({len(orig)} points &#8594; {len(kept)} kept points)</text>

  <!-- Subtle grid -->
  <g stroke="#e2e8f0" stroke-width="1">
    <line x1="50" y1="100" x2="850" y2="100"/>
    <line x1="50" y1="180" x2="850" y2="180"/>
    <line x1="50" y1="260" x2="850" y2="260"/>
    <line x1="50" y1="340" x2="850" y2="340"/>
  </g>

  <!-- Original dense track -->
  <polyline points="{orig_pts}" fill="none" stroke="#94a3b8" stroke-width="2.5" stroke-dasharray="6,5"/>
  {all_orig_circles}
  {dropped_x}
  {simp_layer}

  <!-- Legend -->
  <g transform="translate(56, 355)">
    <line x1="0" y1="12" x2="28" y2="12" stroke="#94a3b8" stroke-width="2.5" stroke-dasharray="6,5"/>
    <circle cx="14" cy="12" r="5" fill="#9ca3af" stroke="#475569" stroke-width="1.5"/>
    <text x="38" y="17" font-size="15" fill="#334155">Original track ({len(orig)} points)</text>

    <line x1="255" y1="12" x2="283" y2="12" stroke="#0077e6" stroke-width="3.5"/>
    <circle cx="269" cy="12" r="7" fill="none" stroke="#0077e6" stroke-width="2.5"/>
    <circle cx="269" cy="12" r="3.5" fill="#0077e6"/>
    <text x="293" y="17" font-size="15" fill="#0f172a" font-weight="600">Kept subset ({len(kept)} points)</text>

    <text x="530" y="17" font-size="14" fill="#dc2626" font-weight="600">&#215; Dropped straight/low-error points</text>
  </g>
</svg>"""


def interpolate_svg(step: int) -> str:
    # Recorded points with a big gap in the middle
    recorded = [
        (75, 290), (140, 268), (205, 246),
        (695, 140), (760, 126), (825, 112),
    ]
    # Linearly interpolated points across the gap (205,246) -> (695,140)
    x0, y0 = recorded[2]
    x1, y1 = recorded[3]
    n_interp = 6
    interp = [
        (round(x0 + (x1 - x0) * i / (n_interp + 1)), round(y0 + (y1 - y0) * i / (n_interp + 1)))
        for i in range(1, n_interp + 1)
    ]

    all_pts = recorded[:3] + interp + recorded[3:]
    line_pts = " ".join(f"{x},{y}" for x, y in all_pts)

    rec_circles = "\n".join(
        f'<circle cx="{x}" cy="{y}" r="7" fill="#0077e6" stroke="#ffffff" stroke-width="2"/>'
        for x, y in recorded
    )

    visible_interp = interp if step >= 2 else (interp[:3] if step == 1 else [])
    interp_circles = "\n".join(
        f'<circle cx="{x}" cy="{y}" r="6.5" fill="#f97316" stroke="#ffffff" stroke-width="2"/>'
        for x, y in visible_interp
    )

    gap_label = ""
    if step == 0:
        gap_label = '<text x="450" y="175" text-anchor="middle" font-size="16" font-weight="600" fill="#dc2626">Sparse gap (large time/distance jump)</text>'

    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 420" font-family="system-ui, -apple-system, sans-serif">
  <rect width="900" height="420" fill="#ffffff"/>
  <rect x="24" y="20" width="852" height="380" rx="10" fill="#f8fafc" stroke="#cbd5e1" stroke-width="1.5"/>
  <text x="450" y="54" text-anchor="middle" font-size="22" font-weight="700" fill="#0f172a">Effect of the Interpolate Filter (Filling Sparse Track Gaps)</text>

  <g stroke="#e2e8f0" stroke-width="1">
    <line x1="50" y1="100" x2="850" y2="100"/>
    <line x1="50" y1="180" x2="850" y2="180"/>
    <line x1="50" y1="260" x2="850" y2="260"/>
    <line x1="50" y1="340" x2="850" y2="340"/>
  </g>

  <polyline points="{line_pts}" fill="none" stroke="#94a3b8" stroke-width="3" stroke-dasharray="6,5"/>
  {gap_label}
  {rec_circles}
  {interp_circles}

  <g transform="translate(115, 355)">
    <circle cx="12" cy="12" r="7" fill="#0077e6" stroke="#ffffff" stroke-width="2"/>
    <text x="28" y="17" font-size="15" fill="#0f172a" font-weight="600">Original recorded trackpoints</text>

    <circle cx="340" cy="12" r="6.5" fill="#f97316" stroke="#ffffff" stroke-width="2"/>
    <text x="356" y="17" font-size="15" fill="#c2410c" font-weight="600">Interpolated points (uniform distance/time interval)</text>
  </g>
</svg>"""


def resample_svg(step: int) -> str:
    # Noisy 1x track vs 2x interpolated + smoothed track
    orig = [
        (70, 270), (145, 210), (220, 255), (295, 160), (370, 215),
        (445, 130), (520, 185), (595, 115), (670, 175), (745, 120), (820, 155),
    ]
    # Resampled: twice as dense and smoothed
    resamp = []
    for i in range(len(orig) - 1):
        x0, y0 = orig[i]
        x1, y1 = orig[i + 1]
        # smooth y toward local average
        y_mid = round(0.5 * (y0 + y1))
        if i == 0:
            resamp.append((x0, round(0.75 * y0 + 0.25 * y1)))
        resamp.append((round(0.5 * (x0 + x1)), y_mid))
        if i < len(orig) - 2:
            x2, y2 = orig[i + 2]
            resamp.append((x1, round(0.25 * y0 + 0.5 * y1 + 0.25 * y2)))
        else:
            resamp.append((x1, round(0.25 * y0 + 0.75 * y1)))

    orig_pts = " ".join(f"{x},{y}" for x, y in orig)
    res_pts = " ".join(f"{x},{y}" for x, y in resamp)

    orig_dots = "\n".join(
        f'<circle cx="{x}" cy="{y}" r="5.5" fill="#9ca3af" stroke="#64748b" stroke-width="1.5"/>'
        for x, y in orig
    )
    res_layer = ""
    if step >= 1:
        res_dots = "\n".join(
            f'<circle cx="{x}" cy="{y}" r="5" fill="#0077e6" stroke="#ffffff" stroke-width="1.5"/>'
            for x, y in resamp
        )
        res_layer = f'<polyline points="{res_pts}" fill="none" stroke="#0077e6" stroke-width="3.5"/>\n{res_dots}'

    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 420" font-family="system-ui, -apple-system, sans-serif">
  <rect width="900" height="420" fill="#ffffff"/>
  <rect x="24" y="20" width="852" height="380" rx="10" fill="#f8fafc" stroke="#cbd5e1" stroke-width="1.5"/>
  <text x="450" y="54" text-anchor="middle" font-size="22" font-weight="700" fill="#0f172a">Effect of the Resample Filter (2&#215; Interpolation + Averaging)</text>
  <g stroke="#e2e8f0" stroke-width="1">
    <line x1="50" y1="100" x2="850" y2="100"/><line x1="50" y1="180" x2="850" y2="180"/>
    <line x1="50" y1="260" x2="850" y2="260"/><line x1="50" y1="340" x2="850" y2="340"/>
  </g>
  <polyline points="{orig_pts}" fill="none" stroke="#94a3b8" stroke-width="2.5" stroke-dasharray="6,5"/>
  {orig_dots}
  {res_layer}
  <g transform="translate(135, 355)">
    <line x1="0" y1="12" x2="28" y2="12" stroke="#94a3b8" stroke-width="2.5" stroke-dasharray="6,5"/>
    <circle cx="14" cy="12" r="5" fill="#9ca3af"/>
    <text x="38" y="17" font-size="15" fill="#334155">Original track (1&#215; jittery)</text>
    <line x1="290" y1="12" x2="318" y2="12" stroke="#0077e6" stroke-width="3.5"/>
    <circle cx="304" cy="12" r="5" fill="#0077e6"/>
    <text x="328" y="17" font-size="15" fill="#0f172a" font-weight="600">Resampled track (2&#215; smoothed)</text>
  </g>
</svg>"""


def bend_svg(step: int) -> str:
    # Sharp corner at (450, 110) replaced by two points before/after
    p_start = (140, 290)
    p_corner = (450, 110)
    p_end = (760, 290)
    b1 = (340, 174)
    b2 = (560, 174)

    orig_pts = f"{p_start[0]},{p_start[1]} {p_corner[0]},{p_corner[1]} {p_end[0]},{p_end[1]}"
    bent_pts = f"{p_start[0]},{p_start[1]} {b1[0]},{b1[1]} {b2[0]},{b2[1]} {p_end[0]},{p_end[1]}"

    bent_layer = ""
    if step >= 1:
        bent_layer = f"""
        <polyline points="{bent_pts}" fill="none" stroke="#0077e6" stroke-width="4" stroke-linejoin="round"/>
        <circle cx="{b1[0]}" cy="{b1[1]}" r="7.5" fill="#f97316" stroke="#ffffff" stroke-width="2"/>
        <circle cx="{b2[0]}" cy="{b2[1]}" r="7.5" fill="#f97316" stroke="#ffffff" stroke-width="2"/>
        <text x="{b1[0]-18}" y="{b1[1]-14}" text-anchor="end" font-size="14" font-weight="600" fill="#c2410c">distance before</text>
        <text x="{b2[0]+18}" y="{b2[1]-14}" text-anchor="start" font-size="14" font-weight="600" fill="#c2410c">distance after</text>
        """

    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 420" font-family="system-ui, -apple-system, sans-serif">
  <rect width="900" height="420" fill="#ffffff"/>
  <rect x="24" y="20" width="852" height="380" rx="10" fill="#f8fafc" stroke="#cbd5e1" stroke-width="1.5"/>
  <text x="450" y="54" text-anchor="middle" font-size="22" font-weight="700" fill="#0f172a">Effect of the Bend Filter (Advance Turn Waypoints)</text>
  <polyline points="{orig_pts}" fill="none" stroke="#94a3b8" stroke-width="3" stroke-dasharray="7,5"/>
  <circle cx="{p_start[0]}" cy="{p_start[1]}" r="7" fill="#0077e6" stroke="#ffffff" stroke-width="2"/>
  <circle cx="{p_corner[0]}" cy="{p_corner[1]}" r="7" fill="#9ca3af" stroke="#64748b" stroke-width="2"/>
  <circle cx="{p_end[0]}" cy="{p_end[1]}" r="7" fill="#0077e6" stroke="#ffffff" stroke-width="2"/>
  <text x="450" y="92" text-anchor="middle" font-size="14" fill="#475569">Original corner point (replaced)</text>
  {bent_layer}
  <g transform="translate(155, 355)">
    <line x1="0" y1="12" x2="28" y2="12" stroke="#94a3b8" stroke-width="2.5" stroke-dasharray="6,5"/>
    <text x="38" y="17" font-size="15" fill="#334155">Original sharp route</text>
    <circle cx="250" cy="12" r="6.5" fill="#f97316"/>
    <text x="266" y="17" font-size="15" fill="#c2410c" font-weight="600">Inserted pre/post-turn waypoints</text>
  </g>
</svg>"""


def arc_svg(step: int) -> str:
    arc_pts = "100,290 280,220 470,245 640,150 800,125"
    inside = [(185, 250), (345, 215), (490, 222), (665, 165), (750, 120)]
    outside = [(135, 130), (310, 320), (540, 110), (775, 285)]

    out_opacity = "0.22" if step >= 1 else "1.0"
    in_circles = "\n".join(
        f'<circle cx="{x}" cy="{y}" r="7.5" fill="#16a34a" stroke="#ffffff" stroke-width="2"/>'
        for x, y in inside
    )
    out_circles = "\n".join(
        f'<g opacity="{out_opacity}"><circle cx="{x}" cy="{y}" r="7" fill="#dc2626" stroke="#ffffff" stroke-width="2"/></g>'
        for x, y in outside
    )

    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 420" font-family="system-ui, -apple-system, sans-serif">
  <rect width="900" height="420" fill="#ffffff"/>
  <rect x="24" y="20" width="852" height="380" rx="10" fill="#f8fafc" stroke="#cbd5e1" stroke-width="1.5"/>
  <text x="450" y="54" text-anchor="middle" font-size="22" font-weight="700" fill="#0f172a">Effect of the Arc Filter (Corridor Proximity Selection)</text>
  <polyline points="{arc_pts}" fill="none" stroke="#93c5fd" stroke-width="64" stroke-linecap="round" stroke-linejoin="round" opacity="0.45"/>
  <polyline points="{arc_pts}" fill="none" stroke="#0077e6" stroke-width="3.5" stroke-linecap="round" stroke-linejoin="round"/>
  {in_circles}
  {out_circles}
  <g transform="translate(115, 355)">
    <line x1="0" y1="12" x2="28" y2="12" stroke="#0077e6" stroke-width="4"/>
    <text x="38" y="17" font-size="15" fill="#0f172a">Arc + distance corridor</text>
    <circle cx="265" cy="12" r="7" fill="#16a34a"/>
    <text x="281" y="17" font-size="15" fill="#15803d" font-weight="600">Kept (within distance)</text>
    <circle cx="495" cy="12" r="7" fill="#dc2626"/>
    <text x="511" y="17" font-size="15" fill="#b91c1c">Excluded (outside corridor)</text>
  </g>
</svg>"""


def polygon_svg(step: int) -> str:
    outer = "210,100 690,100 690,315 210,315"
    hole = "390,175 515,175 452,265"
    inside = [(275, 150), (335, 255), (585, 160), (620, 265)]
    outside = [(115, 155), (452, 210), (775, 235)]  # (452, 210) is inside the hole!

    out_opacity = "0.22" if step >= 1 else "1.0"
    in_circles = "\n".join(
        f'<circle cx="{x}" cy="{y}" r="7.5" fill="#16a34a" stroke="#ffffff" stroke-width="2"/>'
        for x, y in inside
    )
    out_circles = "\n".join(
        f'<g opacity="{out_opacity}"><circle cx="{x}" cy="{y}" r="7" fill="#dc2626" stroke="#ffffff" stroke-width="2"/></g>'
        for x, y in outside
    )

    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 420" font-family="system-ui, -apple-system, sans-serif">
  <rect width="900" height="420" fill="#ffffff"/>
  <rect x="24" y="20" width="852" height="380" rx="10" fill="#f8fafc" stroke="#cbd5e1" stroke-width="1.5"/>
  <text x="450" y="54" text-anchor="middle" font-size="22" font-weight="700" fill="#0f172a">Effect of the Polygon Filter (Including Holes)</text>
  <polygon points="{outer}" fill="#bfdbfe" fill-opacity="0.55" stroke="#0077e6" stroke-width="3.5"/>
  <polygon points="{hole}" fill="#f8fafc" stroke="#0077e6" stroke-width="2.5" stroke-dasharray="5,4"/>
  <text x="452" y="155" text-anchor="middle" font-size="13.5" fill="#1e3a8a" font-weight="600">Hole (excluded)</text>
  {in_circles}
  {out_circles}
  <g transform="translate(150, 355)">
    <circle cx="12" cy="12" r="7" fill="#16a34a"/>
    <text x="28" y="17" font-size="15" fill="#15803d" font-weight="600">Kept (inside polygon)</text>
    <circle cx="270" cy="12" r="7" fill="#dc2626"/>
    <text x="286" y="17" font-size="15" fill="#b91c1c">Excluded (outside or inside hole)</text>
  </g>
</svg>"""


def radius_svg(step: int) -> str:
    cx, cy, r = 450, 210, 115
    inside = [(405, 165), (495, 185), (430, 275), (520, 245)]
    outside = [(185, 145), (275, 290), (635, 130), (725, 270)]

    out_opacity = "0.22" if step >= 1 else "1.0"
    in_circles = "\n".join(
        f'<circle cx="{x}" cy="{y}" r="7.5" fill="#16a34a" stroke="#ffffff" stroke-width="2"/>'
        for x, y in inside
    )
    out_circles = "\n".join(
        f'<g opacity="{out_opacity}"><circle cx="{x}" cy="{y}" r="7" fill="#dc2626" stroke="#ffffff" stroke-width="2"/></g>'
        for x, y in outside
    )

    return f"""<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 900 420" font-family="system-ui, -apple-system, sans-serif">
  <rect width="900" height="420" fill="#ffffff"/>
  <rect x="24" y="20" width="852" height="380" rx="10" fill="#f8fafc" stroke="#cbd5e1" stroke-width="1.5"/>
  <text x="450" y="54" text-anchor="middle" font-size="22" font-weight="700" fill="#0f172a">Effect of the Radius Filter (Distance From Center Point)</text>
  <circle cx="{cx}" cy="{cy}" r="{r}" fill="#bfdbfe" fill-opacity="0.55" stroke="#0077e6" stroke-width="3"/>
  <line x1="{cx}" y1="{cy}" x2="{cx+r}" y2="{cy}" stroke="#1e40af" stroke-width="2" stroke-dasharray="5,4"/>
  <text x="{cx+58}" y="{cy-8}" text-anchor="middle" font-size="14" font-weight="600" fill="#1e40af">distance</text>
  <circle cx="{cx}" cy="{cy}" r="6.5" fill="#1e3a8a"/>
  <text x="{cx}" y="{cy+22}" text-anchor="middle" font-size="13.5" font-weight="600" fill="#1e3a8a">(lat, lon)</text>
  {in_circles}
  {out_circles}
  <g transform="translate(175, 355)">
    <circle cx="12" cy="12" r="7" fill="#16a34a"/>
    <text x="28" y="17" font-size="15" fill="#15803d" font-weight="600">Kept (within radius, sorted)</text>
    <circle cx="315" cy="12" r="7" fill="#dc2626"/>
    <text x="331" y="17" font-size="15" fill="#b91c1c">Excluded (beyond radius)</text>
  </g>
</svg>"""


def main() -> None:
    OUT_DIR.mkdir(parents=True, exist_ok=True)
    specs = [
        ("simplify_crosstrack", simplify_svg, [0, 1, 2, 2]),
        ("interpolate_gap", interpolate_svg, [0, 1, 2, 2]),
        ("resample_track", resample_svg, [0, 1, 1]),
        ("bend_corner", bend_svg, [0, 1, 1]),
        ("arc_corridor", arc_svg, [0, 1, 1]),
        ("polygon_hole", polygon_svg, [0, 1, 1]),
        ("radius_circle", radius_svg, [0, 1, 1]),
    ]
    for name, fn, steps in specs:
        render_svg_to_png(fn(steps[-1]), OUT_DIR / f"{name}.png")
        render_frames_to_gif([fn(s) for s in steps], OUT_DIR / f"{name}.gif")
        print(f"Generated {name}.{{png,gif}}")


if __name__ == "__main__":
    main()
