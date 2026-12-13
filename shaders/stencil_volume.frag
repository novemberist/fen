#version 450
// Fragment-Shader des Schablonenvolumens. Er schreibt nichts: Löschen, Erhöhen und Verringern des
// Schablonenzählers geschieht im Tiefen-/Schablonenzustand der Pipeline (create_stencil_pipeline), die Farbschreibmaske
// beider Ziele ist null, und die Tiefe wird nicht geschrieben. Der Eckpunkt-Shader ist der der Modelle, damit Pose und
// Haut wie bei jedem Modell ankommen; seine Ausgaben bleiben hier ungenutzt.
void main() {
}
