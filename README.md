# Registro de Proyectos de Investigación (DEMO, versión 4)

Versión de demostración de la herramienta de registro de proyectos de la XVIII Convocatoria de Investigación para la Excelencia y la Cooperación Global. Corresponde a las bases v6 (25-11-2026) y al acta del 26-11-2026, y está preparada para Posit Connect Cloud.

## Usuarios de ejemplo (ficticios, solo para la demo)

| Usuario | Contraseña | Rol |
|---|---|---|
| `direccion.demo` | `Demo-Direccion-2026` | Dirección de Investigación |
| `postulante1.demo` | `Demo-Postulante1-2026` | Postulante (DEMO A y DEMO B) |
| `postulante2.demo` | `Demo-Postulante2-2026` | Postulante (DEMO C) |
| `pdatos.demo` | `Demo-Datos-2026` | Protección de Datos |

En los datos solo se guarda el hash de cada contraseña.

- Los proyectos que trae son **ficticios** (DEMO A, DEMO B y DEMO C).
- No aplica el plazo de postulación.
- El reporte del proyecto se entrega en HTML y se imprime a PDF desde el navegador (Ctrl+P). El perfil en Word, con espacios para firmas, se descarga directamente.
- Lo que se registra en la demo es compartido entre usuarios y temporal. No ingrese datos reales.

Archivo principal: `app.R`. Las dependencias de R están en `manifest.json`.
