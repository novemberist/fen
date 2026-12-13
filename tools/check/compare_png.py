"""Bildproben der Prüfgruppen (Klasse Prüfung).

  compare_png.py same BILD REFERENZ          scheitert, wenn mehr als 0,1 % der Bildpunkte in einem Kanal um mehr als 8
                                             von der Referenz abweichen oder die Größe abweicht
  compare_png.py solid BILD x,y,b,h r,g,b    scheitert, wenn ein Bildpunkt des Ausschnitts um mehr als 8 von der Farbe
                                             abweicht
  compare_png.py mixed BILD x,y,b,h r,g,b    scheitert, wenn der Ausschnitt ganz diese Farbe trägt (Gegenprobe)

Mit UPDATE_REFERENCES=1 schreibt `same` das Bild als neue Referenz (danach ansehen)."""
import os
import shutil
import sys

import numpy
from PIL import Image


def pixels(path):
    return numpy.asarray(Image.open(path).convert("RGB"), dtype=numpy.int16)


def region(image, box):
    x, y, w, h = (int(v) for v in box.split(","))
    return image[y:y + h, x:x + w]


def main(args):
    mode, path = args[0], args[1]
    if mode == "same":
        reference = args[2]
        if os.environ.get("UPDATE_REFERENCES") == "1":
            shutil.copyfile(path, reference)
            print(f"AKTUALISIERT: {reference}")
            return 0
        if not os.path.exists(reference):
            print(f"FEHLER: Referenz {reference} fehlt (UPDATE_REFERENCES=1 legt sie an)")
            return 1
        a, b = pixels(path), pixels(reference)
        if a.shape != b.shape:
            print(f"FEHLER: {path} hat {a.shape[1]}x{a.shape[0]}, die Referenz {b.shape[1]}x{b.shape[0]}")
            return 1
        off = (numpy.abs(a - b).max(axis=2) > 8).mean()
        if off > 0.001:
            print(f"FEHLER: {path} weicht in {off * 100:.2f} % der Bildpunkte von {reference} ab")
            return 1
        return 0
    color = numpy.array([int(v) for v in args[3].split(",")])
    uniform = bool((numpy.abs(region(pixels(path), args[2]) - color).max(axis=2) <= 8).all())
    if mode == "solid" and not uniform:
        print(f"FEHLER: Ausschnitt {args[2]} von {path} trägt nicht nur die Farbe {args[3]}")
        return 1
    if mode == "mixed" and uniform:
        print(f"FEHLER: Ausschnitt {args[2]} von {path} trägt nur die Farbe {args[3]}")
        return 1
    return 0


sys.exit(main(sys.argv[1:]))
