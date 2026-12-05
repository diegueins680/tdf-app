# Publicación editorial por ficha

Reconstrucción para revisión sobre main 064cfd15. El SQL queda fuera del manifiesto automático. Las pruebas usan eventos y personas desechables.

Desde la ficha autenticada en `/social/eventos/:id`, un administrador con concesión vigente ve **Publicar en la agenda**, revisa el aviso sobre el vendedor y confirma. La API comprueba dentro de la transacción la sesión, el rol estricto, el mandato del emisor, la concesión del revisor, la versión de la ficha y la referencia externa. La aprobación se limita a una importación futura de Quito en planificación con una sola referencia de proveedor vigente. El estado editorial tiene la capacidad `public-listable`. La venta TDF sigue deshabilitada y el vendedor externo y el afiche permanecen en la ficha original.

Las rutas autenticadas comparten el prefijo `/social-events/event-research/editorial/:id`:

- `POST grant/:reviewer` y `POST revoke/:reviewer` reciben una cadena JSON con la referencia de aprobación. El mandato previo debe nombrar a un emisor distinto del revisor para esa ficha y tener caducidad. La aplicación no crea mandatos.
- `GET preview` consulta la concesión de la sesión. `POST publish` registra la decisión y comprueba que el original figura en la vista pública dentro de la misma transacción. La repetición conserva una sola decisión.
- La revocación detiene una aprobación pendiente. La reconciliación puede ocultar una ficha ya publicada si la fuente desaparece, se suprime, cambia de vendedor o pierde cobertura.

## Verificación

Desde la raíz del repositorio:

    npm run test --workspace=tdf-hq-ui -- --runInBand SocialEventDetailPage.test.tsx EventPublishControl.test.tsx
    npm run typecheck --workspace=tdf-hq-ui
    python3 scripts/test-event-memories-http.py --binary /ruta/tdf-hq-exe --output /ruta/nueva --editorial-review

El runner HTTP requiere el entorno local desechable descrito en su cabecera. Para las aserciones adicionales de SQL, cargar el esquema de prueba completo, el manifiesto canónico, publication.sql y transaction.test.sql en una base desechable. El último archivo revierte sus datos.

Antes de integrar hay que revisar el catálogo y el procedimiento para emitir y retirar mandatos. Para las fichas 252, 253 y 255 quedan por verificar en el sitio el organizador, la referencia del proveedor, la visibilidad y la elegibilidad actuales. Este parche no concede permisos ni incluye modificaciones a esas fichas.
