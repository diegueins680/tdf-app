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

## Repetir la entrega desde un clon

El PR de entrega es [TDF #892](https://github.com/diegueins680/tdf-app/pull/892), que incorpora el concurso de [TDF #890](https://github.com/diegueins680/tdf-app/pull/890). Los contratos de los clientes ya se integraron en [móvil #249](https://github.com/diegueins680/TDF-mobile/pull/249) y [móvil #250](https://github.com/diegueins680/TDF-mobile/pull/250). El [PR móvil #252](https://github.com/diegueins680/TDF-mobile/pull/252) registra las revisiones que conservan también el destino de las notificaciones de cursos. Se integró en móvil como `68b60f2`. Para empezar desde un clon, obtener el código del PR de entrega e inicializar su submódulo.

```sh
gh pr checkout 892
git submodule update --init tdf-mobile
npm ci
./node_modules/.bin/playwright install chromium
npm --prefix tdf-hq-ui run build
(cd tdf-hq && stack build tdf-hq:exe:tdf-hq-exe --copy-bins --local-bin-path "$PWD/../.stack-work/production-browser-bin")
```

El ejecutor necesita PostgreSQL 16 o 17 con las extensiones vector y pgcrypto disponibles, permiso para crear bases, sus clientes de línea de comandos, Python 3.10 o superior, FFmpeg y Chromium. Apuntar PGHOST a 127.0.0.1 o al socket temporal del clúster de pruebas, y exportar PGPORT y PGUSER. PGPASSWORD se usa si el clúster lo requiere. El ejecutor crea una base nueva, aplica el esquema completo y las migraciones, arranca la API, sirve la compilación web y elimina esa base al terminar.

```sh
python3 scripts/test-event-production-browser.py --binary .stack-work/production-browser-bin/tdf-hq-exe --output .stack-work/ensayo-spacetrip-01
```

Usar un directorio nuevo por ejecución. El flujo de GitHub Actions **Event RACI real browser integration** también ejecuta este recorrido con un kit sintético generado desde el repositorio. El artefacto **event-production-rehearsal** contiene el resultado por rol y la revisión. Una corrida fallida puede producir un recibo parcial. Se exige proceso con salida cero, `passed: true` y `originalEdition: private-draft-sales-closed`. La carpeta local contiene copias de los adjuntos cargados durante el ensayo. Al usar el kit interno mediante `--kit /ruta/privada/kit.zip`, conservar esa carpeta en almacenamiento privado.

## Qué se verifica

- **Producción, finanzas y dirección.** En Chrome, dirección asigna tres roles, producción comprueba el aforo vendible y registra un rubro unitario. Finanzas registra la propuesta, carga y descarga el contrato y reintenta el mismo abono. La edición clonada hereda el presupuesto y las tareas seleccionadas y empieza sin el contrato firmado. El jurado carece de panel financiero y la persona fan ve únicamente el borrador público. La importación del kit interno del 2 de diciembre creó 160 registros en la base de ensayo.
- **Dos artistas y dos transferencias de prueba.** Cada artista sube su canción, acepta la versión aprobada de las bases y obtiene un folio. Usa la boletería normal, reporta la transferencia ficticia y espera la conciliación desde la cuenta organizadora. El concurso verifica la orden pagada antes de admitir al proyecto.
- **Público, jurado y estreno.** Una cuenta fan sigue y reacciona a ambos artistas desde una pantalla móvil. El ranking muestra dos primeros puestos con cuatro puntos cada uno. Se registra un reclamo, se comprueba el rechazo de la adjudicación prematura, un jurado asignado documenta el desempate y dirección confirma un único ganador. Tras registrar el permiso, producción publica repertorio, créditos, audio y video en el catálogo Records. La prueba reproduce audio durante 30 segundos y comprueba retorno, escucha y retención con el reloj de la edición de ensayo.
- **Métodos formales.** El modelo financiero reproduce siete estados alcanzables y 70 transiciones en PostgreSQL, incluidas 51 rechazadas. La prueba de ranking compara 1.024 combinaciones de dos proyectos con sus vistas SQL. El modelo, sus hipótesis y sus límites están en [la especificación](../../../formal/event-production/README.md). La cobertura se registra en [el inventario de requisitos](../../../formal/system/requirements.json).
- **Alcance físico.** El ensayo usa dos archivos audiovisuales generados, una autorización ficticia y un banco de prueba. La carga web TDF acepta hasta 50 MiB por archivo. Para publicar una sesión por esta vía, preparar copias de distribución con ese límite y conservar los másteres de producción según el acuerdo del artista. El ensayo del festival en el recinto y la titularidad efectiva de derechos requieren evidencia de campo y contractual.

## Despliegue y continuidad

**Entorno actual.** La rama principal del repositorio y el coordinador local rechazan la operación `plan` con salida 2. La publicación requiere que Operaciones acredite la recuperación de callbacks de pago UUID y heredados y la conciliación de movimientos posteriores a la instantánea. La integración a main requiere revisión independiente y los controles del repositorio. Las previsualizaciones web y un merge móvil tienen recibos distintos al despliegue de la API y de PostgreSQL.

1. **Operaciones de pagos.** Adjuntar al PR de entrega el cambio de calificación operativa y su recibo de restauración y conciliación sobre una copia que admita pagos posteriores a la captura. La [guía del entorno Hetzner](../../../ops/hetzner/README.md) y el [procedimiento de custodia independiente](../../../ops/hetzner/recovery-custody-setup.md) identifican las evidencias que debe aportar el operador. Volver a verificar el [coordinador vigente](../../../ops/hetzner/guarded-release.py) y [la admisión de integraciones](../../main-integration-admission.md).
2. **Revisión técnica.** Sobre la revisión candidata exacta, conservar el recibo del ensayo, los controles de migración y API y la aprobación independiente. Integrar el concurso junto con las restricciones de dirección de #892 antes de exponerlo.
3. **Operador de despliegue.** Provisionar la identidad numérica verificada de Diego en `TDF_EVENT_APPROVER_PARTY_ID`. Ejecutar el procedimiento cualificado para la API, migraciones y web. Adjuntar revisión, fecha, responsable, estado de la migración y recibos del coordinador. Verificar salud y versión, acceso por cuentas, evento privado, convocatoria en borrador, ventas cerradas y datos previos. Usar el procedimiento cualificado de reversión si los controles fallan.
4. **Organización del festival.** Desde la mesa privada importar el kit histórico, verificar conteo, calendario y escenarios. El sábado 17 de julio de 2027 es una fecha de planificación. El aforo inicial es 500, con 50 plazas previstas para equipo y artistas y 20 cortesías. La confirmación del recinto, condiciones comerciales, bases, convocatoria y apertura de ventas requieren decisiones registradas de la organización.

El recibo de producción queda pendiente hasta que el coordinador admita la revisión y se verifique el entorno público.
