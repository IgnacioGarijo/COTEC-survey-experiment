# Revisión de Paper A para Economic Analysis and Policy

Versión separada preparada el 27 de noviembre de 2026.

- `paper_A_EAP_comparison.pdf`: copia para revisar, con una página inicial de cambios. Negro: conservado; rojo tachado: eliminado; naranja: editado; verde: añadido. Los elementos complejos retirados se muestran en rojo.
- `paper_A_EAP_content.tex`: texto vigente editable, sin las eliminaciones de la comparación.
- `paper_A_EAP_comparison.tex`: comparación generada; regenerarla después de editar el texto vigente.
- `baseline_snapshot.tex`: copia exacta del manuscrito de trabajo al comenzar esta revisión, incluidas las modificaciones del autor que aún no estaban en Git. Es la referencia de los colores.
- `preamble_eap.tex`, `references_eap.tex` y `tables/`: fuentes de esta versión. Las figuras se toman del proyecto existente.

El manuscrito y el PDF originales de `../paper_A/` se han preservado. Se utilizan resultados ya calculados; esta revisión no ejecuta estimaciones nuevas.

## Reproducción

Desde la raíz del repositorio, con Python y las dependencias del proyecto, Perl/latexdiff y pdflatex disponibles:

1. `python "2. Code/paper_A_eap_revision/compare.py"`
2. `python "2. Code/paper_A_eap_revision/compile.py"`
3. `python "2. Code/paper_A_eap_revision/audit.py"`

`revise.py` documenta y reconstruye la revisión editorial inicial desde la referencia congelada; vuelve a escribir el texto vigente. Tras futuras ediciones manuales, utilizar directamente los tres pasos anteriores. La compilación limpia queda en `tmp/`; el PDF de comparación se publica en esta carpeta.

Los registros, la revisión independiente y la auditoría están en `3. Output/paper_A_eap_revision_2026_11_27/`.
