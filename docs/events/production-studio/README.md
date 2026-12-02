# Producción de eventos de TDF

Expediente técnico y traspaso. El responsable de la siguiente revisión puede continuar desde un clon con submódulos. La edición real debe mantenerse en borrador hasta que Diego apruebe bases, cobros y ganadores. La entrega técnica incluye despliegue con la convocatoria cerrada.

## Línea de integración

- [Web, API y PostgreSQL, PR 890](https://github.com/diegueins680/tdf-app/pull/890). El checkout y las órdenes pertenecen a boletería, los seguidores a clubes, el contenido a almacenamiento TDF y los estrenos al catálogo Records. La interfaz del concurso está en `/spacetrip`, con ruta canónica `/concursos/spacetrip-2027`.
- [Contrato generado, TDF-mobile PR 249](https://github.com/diegueins680/TDF-mobile/pull/249). El gitlink debe ser alcanzable desde main móvil. Al integrar con squash, actualizar el pin a la revisión integrada y comprobar que los dos clientes siguen coincidiendo.
- [Integración protegida](../../main-integration-admission.md). Cada revisión debe referenciar el requisito cubierto, indicar el comando reproducible y registrar los resultados sobre su commit. Publicar en el expediente solo datos de ensayo. La importación de material histórico se hace con acceso autorizado. La fuente histórica es la carpeta compartida Dome en los Drives de SpaceTrip y TDF, además de ST001 y ST002 en TDF. Contratos, contactos, grabaciones y fuentes comerciales se conservan en almacenamiento privado.

## Contrato de aceptación y trazabilidad

| ID | Comportamiento exigido y evidencia que hay que conservar |
|---|---|
| PROD-EDITION | Crear evento desde plantilla, con o sin concurso. Copiar solo ajustes elegidos y tareas relativas. Una nueva edición carece de pagos, candidatos, derechos, adjudicaciones y contratos heredados. Fechas tentativas requieren confirmación independiente. |
| PROD-CAPACITY | Cupo vendible = aforo menos personal y cortesías. La suma de ventas y reservas vigentes nunca excede cupo. Dos reservas concurrentes sobre la última plaza dejan un solo éxito. Cambio de aforo recalcula escenarios y rechaza violaciones de compromisos vigentes. |
| PROD-MONEY | Presupuesto editable por rubro, precio y cantidad. Separar previsto, firmado, acreditado y aportado en especie. Calcular equilibrio, margen, caja y anticipos en centavos. Repetir un cobro o una conciliación no altera un segundo saldo. |
| PROD-SPONSOR | Marca, propuesta, contrato adjunto, abonos y entregables con responsable, fecha y evidencia. Finanzas concilia y producción comprueba cumplimiento. |
| PROD-CONTEST | Una candidatura por artista y edición, material original, versión de bases aceptada y orden dedicada. Ranking de 3 puntos por fan nuevo activo y 1 por cuenta con reacción. Excluir el propio proyecto y documentar actividad artificial. Al corte congelar la clasificación. Retener los resultados previos y la motivación de toda corrección. |
| PROD-ROLES | Producción gestiona solo sus ediciones. Finanzas concilia, jurados evalúan asignaciones, artistas consultan su ficha y fans sus apoyos. Comprobar denegaciones por rol y edición. Vincular aprobación final de bases, apertura de cobros y adjudicación a la identidad verificada de Diego. |
| PROD-SHOW | Plan relativo de hitos, parrilla día y noche, riders, riesgos y responsables. Cinco categorías propuestas con un ganador por género, cuatro o cinco temas de cada ganador en vivo. Julio 2027 y 500 personas son parámetros de planificación. |
| PROD-RIGHTS | Créditos, repertorio, versiones, procedencia, consentimientos y derechos por grabación. Retener prueba y autorizante. Un ensayo sin autorización debe fallar al publicar aunque el actor sea administrador. |
| PROD-METRICS | Seguidores adquiridos al cierre, retención al día 30 y regreso autenticado al estreno. Distinguir cohorte vacía y medición inmadura. Persona y relación fan–artista son agregados distintos. |
| PROD-IMPORT | Convertir filas del presupuesto y plan en entidades editables. Importación con vista previa, identificación de origen y reintento sin duplicar. Cargar archivos mediante almacenamiento TDF, consulta por rol, versión y edición. |
| PROD-RELEASE | Ensayo por interfaces con cuentas separadas, navegador móvil y escritorio, órdenes sintéticas y reloj de ensayo. Desplegar la revisión verificada y comprobar salud, migraciones, datos previos, autenticación, SpaceTrip en borrador y ventas cerradas. Documentar revisión, URL, resultados y procedimiento de reversión. |

## Ensayo y publicación

1. En un clon de la rama del PR, inicializar el submódulo con `git submodule update --init tdf-mobile`. Ejecutar `npm ci --workspace=tdf-hq-ui`, `npm --prefix tdf-hq-ui run build` y `stack --stack-yaml tdf-hq/stack.yaml build --fast --no-run-tests`.
2. En una base PostgreSQL desechable, ejecutar `psql -X -v ON_ERROR_STOP=1 -f tdf-hq/test/integration/music_contest.sql`. La prueba termina con ROLLBACK. Para la API usar el esquema de prueba completo del repositorio, el lote generado por `node scripts/render-production-migration-batch.mjs` y la API compilada. La edición en borrador debe devolver cinco géneros y el escritorio privado debe exigir sesión.
3. Recorrer por la UI edición, plantilla, aforo, presupuesto, auspicio, abono, dos artistas, inscripción de prueba, fans, empate, reclamo, jurado, adjudicación, autorizaciones y estreno. Adjuntar resultados por rol y trazas de rechazos. Simular el día 30 solo en la instancia de prueba. Los ensayos SQL de concurso y la navegación pública no bastan para certificar esta secuencia.
4. Usar el coordinador de producción vigente y guardar su recibo. En la base del PR, `ops/hetzner/guarded-release.py plan` rechaza toda operación mutante antes de construir el host porque falta calificar recuperación de callbacks UUID/heredados y conciliación posterior a la instantánea. Volver a comprobar el coordinador en la revisión integrada. La reversión debe usar su procedimiento cualificado, con resguardo de pagos posteriores a la instantánea. Mantener separados recibos de ensayo, revisión en Git y recibos de despliegue.

## Estado de la entrega

El primer PR implementó la postulación, vinculación de órdenes, puntuación, observaciones, adjudicación y medición del concurso. Existe ensayo SQL y comprobación móvil pública en entorno local. En la revisión df29e2c71 se identificaron fallos en registro de navegación, lint, catálogo del manifiesto, verificación de funciones SQL y ascendencia móvil. El ensayo integral por roles y el despliegue siguen abiertos. Registrar aquí cada nueva evidencia antes de declarar una etapa completa.

La implementación operativa y sus pruebas continúan en [PR 892](https://github.com/diegueins680/tdf-app/pull/892). Su contrato móvil depende de [PR 250](https://github.com/diegueins680/TDF-mobile/pull/250). El PR móvil 249 ya está integrado.

## Recibos de ensayo y reproducción

La mesa está en [PR 892](https://github.com/diegueins680/tdf-app/pull/892), sobre el [concurso 890](https://github.com/diegueins680/tdf-app/pull/890). Las admisiones móviles son [249](https://github.com/diegueins680/TDF-mobile/pull/249) y [250](https://github.com/diegueins680/TDF-mobile/pull/250). Al actualizar la base, regenerar el manifiesto y las referencias formales conservando los predecesores protegidos.

El ensayo local del 2 de diciembre aplicó el manifiesto completo en una base desechable. El modelo financiero exploró siete estados y 70 transiciones, de las cuales rechazó 51. En cada transición se comparó el resultado de aceptación, el estado del contrato y el mapa íntegro de referencias e importes con PostgreSQL. El límite fue un contrato de dos unidades, dos referencias, dos importes y dos niveles de acceso. Un caso fuera de estos límites necesita evidencia propia.

En Chrome, dirección asignó producción, finanzas y jurado. Producción redujo el aforo a 480 con 410 plazas vendibles y creó un rubro por cantidad y precio. Finanzas registró una propuesta, cargó y descargó el contrato privado, contabilizó el abono y repitió la referencia. Jurado y fan tuvieron vistas diferentes. Dirección previsualizó e importó 160 registros del kit privado y creó un concierto sin concurso que heredó sus rubros y no heredó el auspicio firmado. Todos esos datos pertenecían al ensayo.

Para repetir, compilar web y API como se indica arriba. Preparar un PostgreSQL local de prueba con PostgreSQL 16, `psql`, `createdb` y `dropdb` en el PATH y un rol de prueba con permiso para crear bases. Instalar Playwright desde las dependencias del repositorio y su Chromium. Exportar PGHOST, PGPORT y PGUSER para ese clúster. El ejecutor crea y elimina exclusivamente una base con nombre aleatorio. Se puede usar `TDF_BROWSER_CHANNEL=chrome` con Chrome instalado.

```sh
python3 formal/event-production/finance_model.py
python3 scripts/test-event-production-browser.py --binary /ruta/al/tdf-hq-exe --output /directorio/nuevo
```

La opción `--kit /ruta/al/kit.zip` añade el ensayo de importación desde la interfaz. El recibo `browser.json` enumera solo recorridos completados. Internamente se conservan en la carpeta de ensayo los archivos privados cargados. Mantener esa carpeta fuera del repositorio público. Configurar en cada entorno la identidad numérica verificada de Diego mediante `TDF_EVENT_APPROVER_PARTY_ID`. Sin ese enlace, las decisiones finales se rechazan.

Quedan por demostrar en un único ensayo web la inscripción y pago de ambos artistas, empate y reclamo, adjudicación, autorización y estreno con audio y video y retención al día 30. El ensayo de SQL del concurso cubre parte de esos comportamientos por separado. La revisión integrada, el recibo del despliegue, comprobación pública y reversión cualificada siguen pendientes.
