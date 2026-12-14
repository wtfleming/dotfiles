"""The cue for film.py. Times come from the shot table: render.sh prints it."""
from music import *

note("pizz", 0.0, 0.3, ["D3", "A3"], 80)           # ONE
note("pizz", 8 / 24, 0.3, ["D3", "D4"], 95)        # BUTTON
for j in range(7):                                 # a note a step: the robot walks 12 frames to the step
    note("pizz", 1.25 + j * 0.25, 0.2, ["D3", "F3", "A3", "F3"][j % 4], 84)
    note("marimba", 1.25 + j * 0.25, 0.2, ["D5", "F5", "A5", "C6"][j % 4], 70)
run("drums", 3.0, 3.375, SNARE, 30, 90, step=0.0625)   # the crouch
run("strings", 3.375, 101 / 24, ["D4", "E4", "F4", "G4", "A4", "Bb4", "C5", "C#5"], 70, 115, step=0.1)
hit(101 / 24, 120, length=0.4)                     # the switch
note("strings", 4.75, 1.2, ["D3", "A3", "F#4"], 70)
note("bells", 5.2, 0.8, "D6", 70)                  # it turns to look at us
save()
