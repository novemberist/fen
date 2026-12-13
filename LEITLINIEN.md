# Leitlinien

Wohin Fen will und wohin nicht. Maßstab für Entwurfsentscheidungen: Was hier als Ziel steht, darf Aufwand kosten;
was als Nicht-Ziel steht, bekommt weder Code noch Vorkehrungen.

## 1. Fokus

Fen ist eine moderne, leichtgewichtige 3D-Engine, keine Allzweck-Engine.

- 3D mit physikalisch basiertem Rendering (PBR).
- Ego- und Verfolgerkamera, direkte Steuerung; fertige Steuerungen kommen mit.
- Größere 3D-Welten sind machbar (Nachladen, Detailstufen, Gelände).
- Linux, verträglich mit dem Mesa-Treiberstack.
- Kein 2D als eigenes Ziel: keine Sprites, Kachelkarten oder 2D-Physik. Oberflächen (Menüs, Anzeigen) sind Teil der
  GUI.

## 2. Umfang: Grundausstattung, nicht Vorrat

- **Maßstab für Fähigkeiten** ist, was moderne Engines in ihrer leichtgewichtigen Fassung eingebaut haben: Godot 4,
  Unity URP, Unreal 5 mit Standard-Plugins. Was mindestens zwei davon eingebaut haben und zu diesen Leitlinien passt,
  gehört zur Grundausstattung.
- Anderes kommt nur, wenn ein Projekt in Arbeit es wirklich aufruft. Was nur ein Projekt braucht, bleibt im Projekt,
  bis ein zweites dasselbe braucht.
- **Ein Weg** für jede Aufgabe: kein Rückfall, keine zweite Fassung daneben.
- Jede Fähigkeit wird in einem Beispiel unter `examples/` eingeschaltet. Was kein Beispiel zeigt, kennt kein Nutzer.
- Die Kosten von Prüfungen, Doku und Werkzeugen sind begrenzt (`tools/budgets.txt`); eine neue Fähigkeit nennt sie
  vorab.

## 3. Editor und Text

- Ein eigener Editor ist Ziel. Er besteht aus denselben Oberflächenelementen, die Spiele benutzen, und arbeitet auf
  flachen Daten (Entities mit Komponenten). Er stellt Szenen auf und verwaltet Projekte.
- Modelle und Bewegungsabläufe kommen aus Blender. Der Editor bessert Abläufe punktuell nach (Ausschnitt, Tempo,
  Schleife, Wurzelbewegung) als lesbare Textschicht neben der Datei, nie in der glTF-Datei.
- **Text bleibt die Quelle.** Was der Editor bearbeitet, steht als lesbarer Text im Projekt und lässt sich von Hand und
  von einem LLM bearbeiten. Grafische Ansichten (Materialgraph, Animationsgraph, Zeitleiste) schreiben in Text zurück.
- **Ein Materialsystem**: Alles, was das Aussehen einer Fläche bestimmt, steht im `.material` (Graph, Shading-Modell,
  Domäne, Instanzen). Kein Shadertext durch den Autor; neue Beleuchtungsarten bringt die Engine als Shading-Modell.
- Projekte (Spiele, Werkzeuge) liegen außerhalb des Engine-Repos, wo der Nutzer sie anlegt. Die Engine trägt keinen
  Code, den nur ein Projekt braucht.
- Wenige äußere Abhängigkeiten: kompakte eigene Lösungen, solange kein konkreter Bedarf entsteht.

## 4. Kein Wettlauf um die neuesten Effekte

- Ein Kompromiss aus Bildqualität und Geschwindigkeit; im Zweifel gewinnt die Geschwindigkeit.
- Kein TAA und kein zeitliches Hochskalieren: Kanten werden je Bild geglättet (SMAA, MSAA als Option). Zeitliches
  Mitteln ist nur im Welt- oder Messpunktraum erlaubt, wenn das Nachziehen klein bleibt und Prüfbilder wiederholbar
  sind.
- Maßstab ist eine Grafikkarte der Mittelklasse (Bezug: Intel Arc B580). Ziel: 2560 × 1440 bei 60 Bildern pro
  Sekunde mit allen Standardeffekten; Optionen wie globale Beleuchtung zur Laufzeit dürfen das auf 1920 × 1080
  drücken, nicht unter 60 Bilder pro Sekunde.
- Globale Beleuchtung als abschaltbare Option, in einer Variante für diesen Maßstab (Messpunkte, vorberechnet oder auf
  der GPU).
- Erprobtes übernehmen, das Rad nicht neu erfinden.
- Die Stärken der Technik ausspielen: Fortran für Rechenkerne über Arrays, LuaJIT mit direktem Zugriff auf diese
  Arrays, SDL3 für Fenster, Eingabe, Ton und Grafik.

## 5. Für Mensch und LLM

- Die Engine soll für beide gut zu bedienen und weiterzuentwickeln sein.
- Keine technischen Schulden. Die Prüf-Infrastruktur bleibt schlank – durchgesetzt über Budgets, nicht über Prosa.

## Ausstiegsregel für Eigenbau

- Eigenbau, solange der Umfang überschaubar und klar begrenzt ist; zu jedem größeren Eigenbau gehört ein benannter
  Auslöser, ab dem eine Bibliothek ihn ersetzt.
- **Physik**: Eigenbau nach erprobten Verfahren (aufeinanderfolgende Impulse), mit Modultests an ausrechenbaren
  Fällen. Eine Bibliothek (etwa Jolt über ihre C-Schnittstelle) nur, wenn ein Eigenbau trotz ernsthafter Arbeit nicht
  stabil wird.
- **Ton**: Mischen und Ogg Vorbis als Eigenbau. Auslöser für `libvorbisfile`: Dateien, die der Eigenbau nicht oder
  falsch spielt und die sich nicht mit vertretbarem Aufwand nachrüsten lassen. Weitere Formate bekämen eine
  Bibliothek.

## Nicht-Ziele

| Bereich | Nicht-Ziel |
|---|---|
| Spiele | VR; 2D als eigenes Ziel |
| Plattformen | Konsolen, Mobilgeräte, Browser, Grafikkarten ohne Vulkan |
| Werkzeuge | Visuelles Skripten als Quelle von Spiellogik; weitere Skriptsprachen neben Fennel und Lua |
| Werkzeuge | Shadertext durch den Autor eines Materials |
| Werkzeuge | Weitere Asset-Formate zur Laufzeit (FBX, USD, Collada): zur Laufzeit glTF und eigene Formate; Fremdes über Blender oder den Umwandler |
| Technik | Echtzeit-Raytracing (Strahlen, deren Zahl mit den Bildpunkten wächst); erlaubt sind Strahlen für Vorberechnen, Spiellogik, Ton und feste Messpunkte |
| Technik | Fotorealistische Figuren (Gesichtsanimation, Haar-Shader, Hautstreuung im Bildraum) |

## Bewusst offen gelassen

- **Windows und macOS**: nicht getestet; SDL3 ließe es zu.
- **Netzwerk**: Ziel nach den Werkzeugen für Fehlersuche und Messung. Die feste Schrittweite der Spiellogik und der
  Zustand als Daten bleiben so, dass sich Zustand übertragen und Eingaben wiederholen lassen.
- **Ausbau der Physik** (Stoff, Zerstörung, Flüssigkeiten) und **NPC-Verhalten** über Navigation hinaus: wenn ein
  Projekt es braucht.
