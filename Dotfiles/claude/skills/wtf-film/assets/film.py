"""A working film to replace: a small robot jumps on a big red switch. The shot table is at the bottom."""
import os
import sys
from math import pi, sin

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import kit
from kit import (Cloud, acts, ball, box, flat, joint, keys, loft, look, panel, settle, show, sky, sound, strike, toon, tube,
                 turn, watch, words)

kit.start(look="toon", fps=24)

# ---------------------------------------------------------------- palette: every colour in the film is here
INK, PAPER = flat("#1d2433"), flat("#f6ead2")
BODY = toon("#1f6f78", "#39a6a3", "#8fe0cf")
DARK = toon("#151a26", "#2b3347", "#4a5570")
RED = toon("#8e1f2b", "#e0403f", "#ff8f73")
HILL = toon("#c9705f", "#d9806a", "#e58f74")
FLOOR = toon("#d08a4e", "#e9a860", "#e9a860")
DUST = toon("#c98d5e", "#f3cf9c", "#fde6bf")
EYE = flat("#fff3b0", strength=2.5)
sky((0, "#ffd9a0"), (0.35, "#f79a6b"), (1, "#8a4a78"))
BOLD = "/System/Library/Fonts/Supplemental/Arial Black.ttf"
BOLD = BOLD if os.path.exists(BOLD) else None

# ---------------------------------------------------------------- set
box((200, 200, 1), FLOOR, loc=(0, 0, -0.5))
hills = [loft([(0, 5 + k % 3, 4), (5 + 4 * (k * 7 % 4), 1.5, 1.5)], HILL, loc=(-44 + 11 * k, 46 + 5 * (k % 2), 0))
         for k in range(9)]   # close to the sky's colour, so the robot is what stands out
box((4, 4, 0.8), DARK, bevel=0.15, loc=(6, 0, 0.4), line=0.06)
switch = loft([(0, 1.5, 1.5), (0.7, 1.5, 1.5), (0.9, 1.3, 1.3)], RED, power=2, seg=40, loc=(6, 0, 0.8), line=0.06)

# ---------------------------------------------------------------- the robot: hips at the root, feet at z 0
robot = joint()
hips = joint(robot, (0, 0, 1.3))
body = loft([(0, 0.55, 0.5), (0.3, 0.8, 0.7), (1.3, 0.9, 0.75), (1.6, 0.6, 0.5)], BODY, parent=hips, line=0.05)
head = joint(hips, (0, 0, 1.75))
loft([(0, 0.55, 0.5), (0.15, 0.75, 0.65), (0.8, 0.7, 0.6), (0.95, 0.45, 0.4)], BODY, power=4, parent=head, line=0.05)
for y in (-0.28, 0.28):
    ball(0.13, EYE, parent=head, loc=(0.7, y, 0.5))
tube([(0, 0, 0.9), (-0.1, 0, 1.3), (-0.4, 0, 1.6)], 0.04, DARK, parent=head)
legs, arms = [], []
for y in (-0.4, 0.4):
    leg = joint(hips, (0, y, 0.1))
    loft([(-1.35, 0.35, 0.22, 0, 0.1), (-1.1, 0.24, 0.2), (0, 0.2, 0.2)], DARK, parent=leg, line=0.04)
    legs.append(leg)
    arm = joint(hips, (0, y * 2.3, 1.3))
    loft([(-1.1, 0.2, 0.2), (-0.8, 0.15, 0.15), (0, 0.14, 0.14)], DARK, parent=arm, line=0.04)
    arms.append(arm)
dust = Cloud(DUST)

# ---------------------------------------------------------------- words: 0, 0 is the middle, the frame is 9 high
card = panel(-12, -5, 12, 5, PAPER)
title = [words("ONE", -6.6, 0.6, 2.6, INK, BOLD), words("BUTTON", -6.6, -2.0, 2.6, INK, BOLD)]
click = words("CLICK", -7.2, 0.4, 2.6, INK, BOLD)


# ---------------------------------------------------------------- acting
def walk(x, i, beat=12):
    """Steps of `beat` frames. The hips drop as the legs open, so the feet stay on the floor."""
    swing = sin(i / beat * pi)
    robot.location.x = x
    hips.location.z = 1.3 - 0.12 * abs(swing)
    for k, side in enumerate((1, -1)):
        turn(legs[k], y=28 * side * swing)
        turn(arms[k], y=-24 * side * swing)


def jump(i):
    """Crouch, spring, stretch, tuck, land. A jump that holds one pose reads as sliding."""
    lean, leg, arm, squash = keys(i, (0, (0, 0, 0, 1)), (9, (14, -4, 60, 0.66)), (13, (10, 24, -150, 1.2), strike),
                                  (19, (-6, -55, -165, 1.0)), (25, (14, -20, -120, 1.1)), (28, (10, 0, -20, 0.7), settle))
    robot.location = (keys(i, (9, 1.5), (28, 6, lambda t: t)), 0, keys(i, (9, 0), (18, 4.2, settle), (27, 1.7, strike)))
    robot.scale = (2 - squash, 2 - squash, squash)
    turn(hips, y=lean)
    for k in (0, 1):
        turn(legs[k], y=leg + 12 * k)
        turn(arms[k], y=arm - 10 * k)


# ---------------------------------------------------------------- shots
def s_title(i, n):
    show(card, title[0])
    show(title[1], on=i >= 8)
    look((0, -10, 2), (0, 0, 2))


def s_walk(i, n):
    walk(-9 + 10.5 * i / n, i)
    look((-1.5, -15, 1.4), (-1.2, 0, 2.6), lens=32)
    watch(robot=head)
    if i % 12 == 0:   # the legs pass, and a foot comes down
        sound("step", robot, db=-14)


def s_jump(i, n):
    jump(i)
    if i >= 9:
        t = (i - 9) / 20
        dust.set([((1.5 + (k - 3) * 0.75 * settle(t), -0.3, 0.2 + 0.5 * t), (0.75 - 0.08 * abs(k - 3)) * (1 - t * t)) for k in range(7)] if t < 0.75 else [])
    look((3.4, -13, 0.9), (3.6, 0, keys(i, (9, 2.4), (18, 4.5), (28, 2.6))), lens=26, roll=-4)
    watch(robot=head, switch=switch)
    acts(robot=robot)
    if i == 13:
        sound("whoosh", db=-10, length=0.6, pan=-0.4, panTo=0.3)


def s_hit(i, n):
    jump(28)
    switch.location.z = 0.4
    robot.location.z = 1.3
    kit.hide(*hills)
    kit.impact(INK, "#e0403f")
    look((8.5, -8, 1.2), (6, 0, 2.4), lens=24, roll=8, shake=0.1)
    if i == 0:
        sound("impact", db=-3, weight=0.8)
        sound("click", switch, db=-8)


def s_end(i, n):
    jump(28)
    switch.location.z = 0.4
    robot.scale = (1, 1, 1)
    robot.location = (6, 0, 1.3)
    turn(hips)
    for k in (0, 1):
        turn(legs[k])
        turn(arms[k], y=keys(i, (0, -20), (8, 0)))
    turn(head, z=keys(i, (14, 0), (22, -80)))
    show(click, on=i >= 4)
    look((3, -15, 2.4), (3, 0, 3.0), lens=38)


kit.run([("title", 30, s_title), ("walk", 42, s_walk), ("jump", 29, s_jump), ("hit", 4, s_hit), ("end", 39, s_end)])
