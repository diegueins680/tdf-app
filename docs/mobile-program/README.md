# TDF Mobile: adquisición y programa de testers

Registro de implementación y distribución. La actualización de analytics siguiente sustituye las observaciones anteriores de PostHog; se conserva el historial con sus horas para trazabilidad.

## Invitación hacia App Store y vigencia hasta el 6 de enero — 24 de diciembre de 2026

En iPhone la invitación de las páginas públicas deja de pedir que se pruebe la app y abre directamente la ficha de App Store, que respondía en público el 24 de diciembre. En Android y en escritorio se mantiene la invitación a la prueba. Las dos plataformas pasan a ser válidas hasta el 7 de enero a las 01:25 UTC (6 de enero, 20:25 en Quito), más que los siete días habituales, para que la solicitud de acceso siga abierta mientras corren los 14 días de prueba cerrada. Play Console **no se volvió a leer** el 24 de diciembre: la fila de Android conserva la observación del 22 de diciembre (hora de Quito), y conviene confirmar allí que la prueba sigue activa antes de fusionar. Es decisión del propietario al aprobar el PR. [Registro del 24 de diciembre](distribution-2026-12-24.json)

## Prueba cerrada de Android con 12 participantes — 22 de diciembre de 2026

El 22 de diciembre se verificaron las dos plataformas. La ficha pública de App Store sigue respondiendo con la versión 1.0.1. En Play Console la versión 1.0.1 (24) está en dos pistas de prueba cerrada (Alpha y una segunda pista publicada el 21 de diciembre), y Play da por cumplido el requisito de al menos 12 participantes; quedan los 14 días de prueba antes de poder pedir acceso a producción. Ambas verificaciones valen hasta el 30 de diciembre. [Registro del 22 de diciembre](distribution-2026-12-22.json)

## iOS publicada en App Store — 17 de diciembre de 2026

Apple aprobó la versión 1.0.1 (35) y se publicó el 17 de diciembre hacia las 15:25 UTC en 174 países o regiones (sin China continental). La ficha pública responde en [App Store](https://apps.apple.com/app/tdf-records-mobile/id6779786470); la búsqueda de Apple aún no la indexaba al comprobarla. `/app` pasa a enlazar la ficha de App Store en lugar de TestFlight. En Play Console la prueba cerrada sigue con 1.0.1 (24) y 10 de los 12 participantes necesarios. Ambas verificaciones valen hasta el 24 de diciembre. [Registro del 17 de diciembre](distribution-2026-12-17.json)

## Invitación de iOS verificada el 11 de diciembre de 2026

El 13 de diciembre se verificaron las dos plataformas. Apple ofrece la beta de TDF Records Mobile desde su invitación pública; la versión y la compilación siguen sin confirmar porque App Store Connect no tenía sesión. En Play Console la prueba cerrada está activa con la versión 1.0.1 (24) y 5 de los 12 participantes necesarios. Ambas verificaciones valen hasta el 20 de diciembre (16:30 UTC en iOS, 16:20 UTC en Android). [Registro del 13 de diciembre](distribution-2026-12-13.json) · [registro del 11 de diciembre](distribution-2026-12-11.json)

## Reverificación — 2 de diciembre de 2026, ~04:50 UTC

Renovación rutinaria antes del vencimiento del 4 de diciembre. Evidencia: [2 de diciembre](distribution-2026-12-02.json).

- **Android (Play Console, sesión del operador, solo lectura):** Closed testing «Alpha» activo con 1.0.1 (24), 178 países; Production inactivo; **4 de 12 opt-ins**. Tres listas de correo (69, 1 y 17 direcciones; la tercera creció de 11 a 17 el 1 de diciembre con aprobación del propietario), sin Google Groups: la admisión sigue siendo `approval_required`.
- **iOS (invitación pública, sin cuenta):** el enlace de TestFlight sigue abierto («Join the TDF Records Mobile beta», sin aviso de cupo lleno). App Store Connect no se reabrió; el 27 de noviembre el grupo «Todos» servía el build 34, que vence hacia el 24 de febrero de 2027.
- El manifiesto se renueva hasta el **9 de diciembre** sin cambiar builds. Es decisión del propietario al aprobar el PR.

## Reverificación — 27 de noviembre de 2026, ~22:55 UTC

El manifiesto caducó el 22 de noviembre y `/app` dejó de ofrecer los enlaces de tienda durante cinco días, incluido el anuncio de Android del 24. Evidencia: [27 de noviembre](distribution-2026-11-27.json).

- **Android (Play Console, sesión del operador, solo lectura):** Closed testing «Alpha» activo con 1.0.1 (24), 178 países; Production inactivo; **4 de 12 opt-ins**. Los probadores se admiten por tres listas de correo (69, 1 y 11 direcciones), sin Google Groups, de modo que la admisión sigue siendo `approval_required`.
- **iOS (App Store Connect, sesión del operador en Safari, solo lectura):** el enlace público pertenece al grupo externo «Todos», que ya sirve el **build 34**: dos instalaciones por enlace público el 26 de noviembre. El 34 está en Testing y vence en 89 días. La versión 1.0.1 de App Store sigue rechazada desde el 28 de septiembre (2.1.0 y 4.8.0), con el build 34 adjunto y sin reenvío.
- El manifiesto pasa a iOS build 34 y se renueva hasta el **4 de diciembre**. Durante la campaña de probadores debe reverificarse antes de esa fecha. Es decisión del propietario al aprobar el PR.

## Reverificación — 15 de noviembre de 2026, ~20:00 UTC

El manifiesto caducó el 20 de octubre y `/app` dejó de ofrecer los enlaces de tienda durante casi cuatro semanas. Evidencia: [15 de noviembre](distribution-2026-11-15.json).

- **Android (Play Console, sesión del operador, solo lectura):** cuenta personal; Closed testing «Alpha» 1.0.1 (24) «Available to testers on Google Play», 178 países, sin cambios desde el 5 de octubre; Production inactivo; **5 de 12 opt-ins**; «Apply for production» deshabilitado. El código de versión más alto subido es 24. La consola pide declarar el estado de comerciante antes de febrero de 2027 (acción del propietario).
- **iOS:** la invitación pública de TestFlight responde 200 con «View in TestFlight» y sin aviso de cupo; `itunes.apple.com/lookup` devuelve 0 resultados y la ficha pública 404. App Store Connect sigue sin sesión; no se verificó qué build sirve el enlace, el estado del 32 ni el de App Review.
- **Builds:** los últimos firmados siguen siendo los del 5 de octubre (`6ebe6c5f`); `TDF-mobile/main` lleva 241 commits más. [TDF-mobile #199](https://github.com/diegueins680/TDF-mobile/pull/199) activa Sign in with Apple en el build firmado de iOS (rechazo 4.8); el perfil de aprovisionamiento guardado es del 18 de septiembre y debe regenerarse con esa capacidad antes de compilar.
- El manifiesto se renueva hasta el **22 de noviembre** con el mismo estándar aceptado el 11–13 de octubre (iOS solo por la página pública). Es decisión del propietario al aprobar el PR.

## Estado verificado — 13 de octubre de 2026, ~15:05 UTC

Auditoría del 12 de octubre sobre `tdf-app/main` `86b6611fc` y `TDF-mobile/main` `ece5245e`, **repetida el 13 de octubre** sobre `tdf-app/main` `c0420c9e2` (mismo `TDF-mobile/main` `ece5245e`). Nada de lo descrito aquí se infiere de documentación anterior; cada punto indica cómo se observó. Evidencia agregada sin datos personales: [13 de octubre](distribution-2026-10-13.json), [12 de octubre](distribution-2026-10-12.json).

**Reverificación del 13 de octubre (~14:55–15:05 UTC).** Play Console (sesión del operador, solo lectura; la primera cuenta de Google de Chrome ya no es la de desarrollador, la segunda sí): Closed testing «Alpha» 1.0.1 (24) del 5 de octubre, Production inactivo, **5 de 12 opt-ins**, «Apply for production» deshabilitado: sin cambios. TestFlight público 200 con «View in TestFlight» y sin aviso de cupo; `itunes.apple.com/lookup?id=6779786470` devuelve 0 resultados y la ficha pública 404. App Store Connect abierto en el mismo Chrome: página de inicio de sesión (`authResult=FAILED`); el agente no inicia sesión. `eas build:list` sigue parado en el 18 de septiembre; `TDF-mobile/main` lleva 96 commits desde el último build firmado (`6ebe6c5f`). `tdf-app.pages.dev/` ya responde 301 a `www.tdfrecords.net/` (#508 desplegado). El manifiesto se renueva hasta el **20 de octubre** con esta observación.

**Android — `com.tdf.records`, 1.0.1 (24), Closed testing (Alpha).** Observado en Play Console con la sesión del operador, solo lectura: track cerrado "Alpha" con release 1.0.1 (24) publicada el 5 de octubre; Production **inactivo**. La lista de requisitos para solicitar acceso a producción marca cumplida la publicación cerrada y muestra **5 testers con opt-in de los 12 requeridos durante 14 días continuos**; el botón "Apply for production" está deshabilitado. Open Testing exige ese acceso, así que el canal comunitario sigue siendo Closed testing con admisión por listas de correo (`approval_required`). La ficha pública de Play devuelve 404 (no hay publicación pública). El AAB 24 procede de `TDF-mobile` `6ebe6c5f`, [run 37325943662](https://github.com/diegueins680/TDF-mobile/actions/runs/37325943662).

**iOS — `com.tdfrecords.app`, 1.0.1 (31) en TestFlight externo.** La página pública de invitación (`testflight.apple.com/join/7k3VE2JJ`) responde 200 con "View in TestFlight" y sin aviso de cupo lleno. App Store Connect estaba **sin sesión** en el navegador del operador y el agente no inicia sesión ni dispone de clave API local, de modo que no se verificaron: estado del build 32 (el registro del 6 de octubre lo dejó `READY_FOR_BETA_SUBMISSION`, a la espera del backend de eliminación de cuenta, que **ya está desplegado**: producción `7ab34440` contiene #486), conteo del grupo externo ni estado de App Review (rechazado el 28 de septiembre por 2.1 y 4.8: error de inicio de sesión y falta de Sign in with Apple). `apps.apple.com/app/id6779786470` devuelve 404. El IPA 31 procede de `7a1fca36`, [run 37261008115](https://github.com/diegueins680/TDF-mobile/actions/runs/37261008115); el 32 de `6ebe6c5f`, [run 37325937942](https://github.com/diegueins680/TDF-mobile/actions/runs/37325937942).

**EAS.** `eas build:list` solo contiene builds del 18 de septiembre (producción Android 15, iOS 22): los artefactos de tienda vigentes salen de los pipelines firmados de GitHub, no de EAS Build. No hay OTA publicado (sin update groups). `eas submit:list` no devolvió JSON.

**Web.** `www.tdfrecords.net/app` 200; `/.well-known/apple-app-site-association` y `assetlinks.json` 200 con team `83J23NPXG7`, bundle `com.tdfrecords.app`, package `com.tdf.records` y dos huellas. En el momento de la auditoría `tdf-app.pages.dev` servía `/app` y `/eventos/*` sin redirigir; el redirect del host antiguo llegó después con [PR #508](https://github.com/diegueins680/tdf-app/pull/508) (fusionado el 13 de octubre, `a52d7eab5`); `TDF-mobile` #150 sigue abierto. Este incremento no lo duplica.

**Pin de Mobile.** El 12 de octubre `tdf-app/main` fijaba `tdf-mobile` en `e1dada9b` (cabeza de `TDF-mobile` #155). Desde la fusión de #532 (13 de octubre, `c0420c9e2`) fija `67ee1afa`, cabeza de `TDF-mobile` #154 (`fix/terms-consent-gaps`, sin aprobación), que contiene a su vez #153 y #155. Ninguno de esos commits es alcanzable desde `TDF-mobile/main` `ece5245e`. Orden pendiente en Mobile: #153 → #155 → #154 → #156 → #150 → #157; después `tdf-app` #542.

### Qué añade este incremento

- **Alias del smart link:** `/descargar` y `/download` redirigen en el edge (Pages Functions) a `/app` conservando únicamente etiquetas de campaña, `surface`, `feedback` y `lang` con forma de etiqueta; cualquier otro parámetro se descarta. Sin caché. La SPA conserva una sola ruta y el registro de funcionalidades no cambia.
- **Compartir:** la landing muestra el enlace canónico con botón "Copiar enlace" (evento `mobile_share_link_copied`) y, solo en escritorio, un código QR generado en el cliente que abre `/app?surface=qr` con las etiquetas de campaña de la visita (`utm_source/medium/campaign/content/term` con forma de etiqueta). Si la visita no trae etiquetas, el enlace hereda la campaña guardada first-party. En teléfonos no se muestra el QR. `?lang=es|en` fija el idioma inicial también en `/app`.
- **Exposición medida:** `mobile_landing_viewed` se envía una vez por visita, tras responder el manifiesto, con `platform`, `distribution_status` real (o `unknown`) y `detected_platform`. El enlace "TDF Mobile" de la navegación y el del menú de sesión ahora llevan `surface=nav` / `surface=settings` y emiten `mobile_testing_interest_clicked`.
- **Atribución:** al entrar en `/app` se guardan primero las etiquetas UTM (solo valores con forma de etiqueta; un correo, URL o token en un `utm_*` se descarta) en el almacenamiento first-party ya existente (`tdf:growth-attribution:v1`), y cada evento lee ese almacenamiento al emitirse. `mobile_landing_viewed` informa `distribution_status` (manifiesto) y `effective_status`/`channel_available` (lo que se mostró), de modo que el clic a TestFlight/Play o el feedback posterior sigue atribuido tras navegar por TDF. `entry_surface` solo acepta la lista cerrada (`nav`, `qr`, `share`, `ticket_confirmation` añadidos). Sigue sin existir Install Referrer ni atribución diferida: un clic no es una instalación.
- `?feedback=1` (enlace de feedback registrado en Play) abre el formulario también al cambiar la URL dentro de la SPA.
- Manifiesto renovado hasta el **20 de octubre** con la evidencia de arriba (reverificación del 13 de octubre). El estándar iOS (solo página pública) es el que el propietario aceptó el 11 de octubre; vuelve a ser su decisión al aprobar el PR. [PR #547](https://github.com/diegueins680/tdf-app/pull/547) añade el aviso 48 h antes de caducar.

### Gates reales (12 de octubre, vigentes el 13)

1. **Android → Open/Production:** faltan 7 opt-ins (5/12) y 14 días continuos. Acción del operador: admitir en Play Console los correos consentidos recibidos por `/app` → "Solicitar acceso" (bandeja de feedback) y, cuando el contador llegue a 12, esperar los 14 días y pulsar "Apply for production". Hasta entonces la web sigue mostrando Closed testing con solicitud.
2. **iOS build 32 → TestFlight externo:** requiere sesión en App Store Connect (o clave API) para enviar a Beta App Review y asignarlo al grupo del enlace público. El gate previo (backend de eliminación) ya se cumplió. Acción del propietario.
3. **iOS App Store:** resolver el rechazo (2.1 login en iPhone 17 Pro Max/iOS 27 y 4.8 Sign in with Apple) y aportar prueba física de Google OAuth. Trabajo de producto nativo, fuera de este incremento.
4. **Dominio canónico:** #508 se fusionó el 13 de octubre (`a52d7eab5`, con `functions/_middleware.js` que redirige `tdf-app.pages.dev` a `www.tdfrecords.net`). Redirect comprobado en producción el 13 de octubre (~01:05 UTC): `tdf-app.pages.dev/eventos/141?utm_source=tdf_mobile` → 301 a `www.tdfrecords.net` con la query intacta; `/.well-known/assetlinks.json` sigue respondiendo 200 en el host antiguo. Mobile #150 ya está en `TDF-mobile/main` (consolidado en #158). Queda actualizar en Datadog el test sintético «TDF production web entry contract» (etiqueta `e2e-tests`, id `rv2-x2n-epx`), que hace GET a `https://tdf-app.pages.dev/` y desde el despliegue de #508 falla por el 301; debe apuntar a `https://www.tdfrecords.net/`. Mientras tanto, el PR #568 hace que el workflow siga el redirect. No es un check requerido, pero marca en rojo cada push del repositorio.
5. **Pin de Mobile:** resuelto el 13 de octubre. Mobile #158 consolidó #149, #150, #153, #154, #155, #156 y #157 y se fusionó en `TDF-mobile/main` (22:50 UTC); el pin de este PR es `4c84c60a`, alcanzable desde `TDF-mobile/main`. No queda ninguna fusión de Mobile pendiente para este cambio. Lo que sigue pendiente es el siguiente build firmado (Android e iOS) a partir de ese commit, que es el que incluirá `device_class` en el feedback nativo; generarlo y distribuirlo es acción del propietario.
6. **Cola de admisión web:** este cambio (PR #553, integrado en #542) espera detrás de los PR abiertos de menor número; cada fusión por delante mueve `main` y obliga a re-sincronizar, lo que descarta la aprobación (`dismiss_stale_reviews`). El propietario debe volver a aprobar tras cada re-sincronización.

## Analytics y privacidad — 5 de octubre, actualización posterior a las 17:00 UTC

El propietario autorizó crear la organización TDF Records y el proyecto **TDF Production EU 294698** con `info@tdfrecords.net`. El proyecto existe y sus cinco consultas de dashboard funcionan. **La recepción web en producción está comprobada:** el despliegue Cloudflare `c255006c`, sobre `main` `c0a154cd4`, sirve la configuración EU correcta en `www.tdfrecords.net/app`; PostHog confirma exposición, interés, selección de plataforma, apertura de feedback y clic a TestFlight con la campaña de QA. Esto no acredita una instalación ni recepción nativa: Android24 está disponible para testers admitidos del canal cerrado; iOS32 continúa pendiente de distribución externa. [Informe canónico de configuración, fuentes de artefactos y límites de medición](analytics-2026-10-05.md).

La web añade `/cuenta/eliminar`, una solicitud autenticada y específica de eliminación completa, enlazada desde la página legal que abre la app. La confirmación exige un recibo autenticado del nuevo endpoint de backend, y la cola administrativa filtra antes de paginar. Debe desplegarse ese backend antes de considerar operativo el formulario; una API antigua no acredita recepción. El formulario y la cola quedan desactivados por defecto mediante controles independientes: `VITE_ACCOUNT_DELETION_FORM_ENABLED` para nuevas solicitudes y `VITE_ACCOUNT_DELETION_QUEUE_ENABLED` para la cola administrativa; cada uno requiere exactamente `true`. Mientras tanto, la página ofrece el correo confirmado. Tras verificar el despliegue del backend, primero se activa y verifica la cola; después se habilita el formulario mediante una nueva compilación web. Al pausar nuevas solicitudes, la cola debe seguir disponible para tramitar las pendientes. El formulario habilitado permite solicitar sin redactar un email; nunca afirma eliminación inmediata. [Orden de despliegue y comprobaciones](account-deletion-rollout.md). [Procedimiento de verificación de identidad, tramitación manual y confirmación](account-deletion-operations.md). El propietario confirmó que gestionará estas solicitudes en `info@tdfrecords.net`. La publicación pública en App Store sigue bloqueada por el rechazo vigente y la evidencia física pendiente; este cambio no la autoriza ni afirma aprobación de Apple.

## Admisión Android comprobada en Console — 5 de octubre, 12:37 UTC

La consola autenticada confirma, tras revalidar el 5 de octubre a las21:13UTC, **1.0.1 (24), “Available to selected testers”**, publicada el 5 de octubre, en **178 países/regiones**, con publicación gestionada desactivada. Esto amplía la observación API de las 05:27: el release cerrado está disponible, pero no es distribución pública ni acredita una instalación física.

El acceso usa tres listas de correo seleccionadas (68, 1 y 11 entradas); los conteos pueden solaparse y no equivalen a testers inscritos. La observación histórica de las12:37UTC mostró **4 testers con opt-in**; no se volvió a medir ese conteo al verificar el build24 y no se presenta como un total actual. Open Testing está bloqueado hasta obtener acceso a producción; esta cuenta debe mantener **al menos 12 testers inscritos continuamente durante 14 días** antes de solicitarlo. No se alteraron listas ni se cambió a Google Groups, porque eso podría retirar accesos existentes. No se exportaron identidades. El enlace de opt-in, consultado con la sesión existente, muestra “You are a tester”; su enlace de descarga abre la ficha de TDF con opción de instalación y fecha de actualización 5 de octubre. No se alteró esa inscripción ni se solicitó instalación remota.

La landing conserva la solicitud consentida y añade **“Ya tengo acceso: abrir Google Play”**, visible solo con estado, capacidad y vigencia comprobados. Quien ya recibió admisión usa su misma cuenta de Google; los nuevos interesados solicitan acceso. La capacidad disponible significa que el canal admite testers autorizados, no admisión automática para todos. El enlace revalida vigencia al pulsar y su evento mide un clic, no opt-in ni instalación.

Se guardó y envió a revisión el canal de feedback de Play: `https://www.tdfrecords.net/app?feedback=1&utm_source=google_play&utm_medium=closed_testing`. Fue el único cambio pendiente en Publishing overview; no se envió una release de producción. El backend existente recibe solicitudes y feedback; el operador admite solo los correos consentidos en la lista seleccionada, sin reemplazar miembros ni cargar CSV que sobrescriba la lista. La aprobación de una solicitud y la inscripción efectiva en Play son pasos distintos.

En la observación de las 12:37 UTC, PostHog todavía no mostraba una organización accesible. Ese estado histórico quedó sustituido por la creación autorizada y la evidencia descritas en la actualización de analytics anterior; la recepción en producción se verifica por separado.

Fuentes oficiales: [admisión por correo, límites y feedback de Google Play](https://support.google.com/googleplay/android-developer/answer/9845334), [requisitos de producción y Open Testing](https://support.google.com/googleplay/android-developer/answer/14151465). Evidencia agregada: [distribution-2026-10-05.json](distribution-2026-10-05.json). Los apartados siguientes conservan las observaciones históricas, sustituidas por esta actualización donde difieran.

## Actualización verificada — 5 de octubre de 2026

La web de [TDF Mobile](https://www.tdfrecords.net/app) está desplegada desde [PR #479](https://github.com/diegueins680/tdf-app/pull/479), merge `5efd7ff31d55c1eb5b66b2f7710ea4ef87328727`; CI y deployment Cloudflare pasaron. La matriz específica de navegación/accesibilidad pasó 20/20 y la comprobación de producción pasó en Chromium, Firefox y WebKit. Los resultados completos y artefactos están en el informe de ese PR.

**iOS 1.0.1 (31):** firmado desde `TDF-mobile/main` `7a1fca3696dada4263c70716c70b763e492807cc`, que incluye los cambios de feedback y la corrección de categorías de #131. [Pipeline firmado](https://github.com/diegueins680/TDF-mobile/actions/runs/37261008115) y [EAS Submit](https://expo.dev/accounts/cuco.saa/projects/tdf-mobile/submissions/0b8442e5-cc27-44f7-a511-a73afca0035a) finalizaron correctamente. Apple confirmó `VALID`; se verificó el acceso de la cuenta demo existente a la API actual (HTTP 200, sin registrar credenciales), se envió a Beta App Review y Apple devolvió `APPROVED`. Build 31 está asignado al grupo externo del [enlace TestFlight existente](https://testflight.apple.com/join/7k3VE2JJ), junto al 19 vigente. La página pública muestra la invitación, pero no el número de build: la asignación del 31 se comprobó por API. No equivale a una instalación física comprobada.

Las instrucciones de prueba de build 31 están en español e inglés. La privacidad de TestFlight apunta ahora a `https://www.tdfrecords.net/mobile-app/privacy.html`: HTTP 200 y contenido idéntico al dominio antiguo antes del cambio. App Store permanece `REJECTED` con release `MANUAL`; no se envió una nueva versión a App Review ni se publicó en App Store. Google OAuth, Universal/App Links y lectores de pantalla siguen pendientes de prueba física; `devicectl` y `adb` no detectaron dispositivos conectados.

**Android:** la credencial de envío ya vinculada a EAS permitió consultar Play. Tras ejecutar y verificar el [pipeline firmado 23](https://github.com/diegueins680/TDF-mobile/actions/runs/37265560883) sobre `7a1fca3696dada4263c70716c70b763e492807cc` (560 tests), se subió el AAB con hash coincidente, se validó el canal cerrado y Google aceptó el commit solicitando revisión. Una lectura independiente a las 05:27 UTC confirma `alpha` 1.0.1 (23), `completed`; `internal`, code 12, `completed`. `completed` en la API no demuestra aprobación de revisión, publicación gestionada ni instalación: esos extremos siguen sin verificar. Los tracks `production` y `beta` no contienen releases. El hash de 22 coincide con el recibo del pipeline de `12a472ecb68e9a9c0bcba81baf0fafa551d59253`. Ecuador está habilitado en closed testing. Una validación de Open Testing en un edit temporal devolvió `FAILED_PRECONDITION`; el edit se eliminó sin commit. No se deduce el motivo preciso ni se eluden los requisitos de Google. La API de testers solo permite grupos Google, no las listas de correos de Console: admisión y capacidad siguen sin verificar. El manifiesto registra `closed_testing` / `approval_required` / `unknown` y conserva el formulario de solicitud sin exponer un botón de instalación que prometa acceso.

El certificado de firma real de los APK generados por Play para code 23 (`08:76:…:8E:B0`) coincide con `assetlinks.json` desplegado, comprobado mediante `generatedApks`. Esto valida la asociación declarada; no sustituye abrir un enlace en un dispositivo real.

**Analytics, observación histórica previa a la creación autorizada:** entonces solo se había verificado transporte interceptado y no se había encontrado una clave productiva. Ese bloqueo de acceso quedó resuelto; el [informe de activación posterior](analytics-2026-10-05.md) distingue el proyecto y los eventos de preview comprobados de la activación productiva y las instalaciones aún no acreditadas.

[Evidencia resumida sin datos personales](distribution-2026-10-05.json). [Renovación del 2026-10-11](distribution-2026-10-11.json): Android se comprobó en Play Console y como tester; iOS solo desde la página pública de invitación de TestFlight, sin App Store Connect, y el archivo enumera lo que no se verificó. Los siete días de vigencia del manifiesto se cuentan desde cada observación real; al vencer, la UI deriva al formulario. No existe una sincronización automática con cuentas privadas de tiendas. La siguiente actualización exige repetir la comprobación de estado, grupo/capacidad y destino.

Fuentes: [Apple, testers externos](https://developer.apple.com/help/app-store-connect/test-a-beta-version/invite-external-testers/); [Google, representación de tracks](https://developers.google.com/android-publisher/api-ref/rest/v3/edits.tracks); [Google, limitación de listas de testers](https://developers.google.com/android-publisher/api-ref/rest/v3/edits.testers); [Google, acceso a producción y Open Testing](https://support.google.com/googleplay/android-developer/answer/14151465).

## Evidencia de distribución

Auditoría iniciada sobre `tdf-app/main` `fa30e358de631e4773d142ec83ca6d75d42047f0` y `TDF-mobile/main` `d2fd9399126e3b456c310497fb7d9edba09f981d`, obtenidos de GitHub, en worktrees aislados. Los checkouts originales tienen trabajo ajeno y se conservaron.

### iOS

App Store Connect API, 2026-10-04 16:30–16:41 UTC: app **6779786470**, bundle **com.tdfrecords.app**, versión **1.0.1**. La versión de App Store está **REJECTED**, con liberación manual. No se comprobó disponibilidad pública de App Store. El ID 6754828747 presente en documentación histórica no es el configurado/observado actualmente.

- Build **29**: `VALID`, no expirado; `IN_BETA_TESTING` interno; `READY_FOR_BETA_SUBMISSION` externo, sin Beta App Review submission. Artefacto firmado GitHub [36519965499](https://github.com/diegueins680/TDF-mobile/actions/runs/36519965499), commit `12a472ecb68e9a9c0bcba81baf0fafa551d59253`. No confundir con el `main` actual.
- Grupo interno: un tester agregado, acceso a todos los builds. No se exportaron identidades.
- Grupo externo: enlace público habilitado, sin límite particular habilitado, cero testers agregados. Contiene builds **19** (vigente) y **17** (expirado).
- Build **19**: `BETA_APPROVED`, Beta App Review **APPROVED**. EAS production `1fc2fc0b-f93a-4d11-8eb6-2b7f97dc0207`, commit `1ec9160ebcec19fff406c11b09ad0dc39bf76203`, runtime `1.0.1`, channel `production`. No confundir los varios simuladores con número 19 con este build de tienda.
- [Invitación TestFlight vigente](https://testflight.apple.com/join/7k3VE2JJ): la página pública muestra TDF Records Mobile e instrucciones para aceptar/instalar. La integración dirige a esta beta existente, no publica ni cambia el build 29.
- Capacidad contractual: hasta 10.000 externos; hasta 100 internos con rol autorizado. El cupo observado es una instantánea, no una reserva.
- Diego confirmó en esta sesión que **no hay evidencia física reciente de Google OAuth**. Nueva publicación/release mantiene ese gate. Motivo detallado del rechazo de App Review no comprobado; requiere Resolution Center. El requisito de cuenta demo para Beta Review está activo; no se extrajeron credenciales.

Los JSON de `observations/` preservan estados, timestamps, IDs de build y conteos. No contienen tokens, claves privadas ni listas de personas.

### Android

Package confirmado en source: **com.tdf.records**. El build firmado más reciente observado en GitHub es [36519962875](https://github.com/diegueins680/TDF-mobile/actions/runs/36519962875), commit `12a472ecb68e9a9c0bcba81baf0fafa551d59253`. Version code y artefactos de ese run deben contrastarse con la evidencia de GitHub retenida; su presencia no demuestra publicación en Play.

La URL `https://play.google.com/apps/testing/com.tdf.records` dirige al login de Google cuando se consulta anónimamente; no confirma elegibilidad. La herramienta del navegador conectado devuelve `Browser is already in use`. No se tomó control de otra sesión. EAS confirma una credencial Play vinculada y submissions Android finalizadas; eso **no verifica** tracks activos, aprobación, testers, países ni acceso de producción. Android permanece `unavailable` en la integración pública, con solicitud de acceso; aquí significa **no hay acceso comunitario verificado**, no que no exista ningún build.

El historial indica Alpha/22 en revisión el 30 de septiembre, pero no se usa como estado vigente. El operador debe verificar Play Console, aprobar el acceso de un tester real y capturar track, release status, version codes, países y enlace de opt-in antes de cambiar la configuración. Open Testing se prefiere cuando la cuenta/app sea elegible; de lo contrario Closed con grupo explícito o admisión manual. No asumir que las condiciones de cuentas personales nuevas aplican a esta cuenta sin comprobar su tipo.

### Expo / EAS

Proyecto consultado: `218aca4d-c096-4892-a353-c1dd7df23448`, `@cuco.saa/tdf-mobile`. Profiles en main: development, preview, production, ios-simulator, interaction-e2e. Producción usa channel production, runtime 1.0.1 y versión remota; preview distribuye APK interno. Los workflows nativos firmados GitHub son una vía distinta de EAS Build: la lista EAS no sustituye su inventario.

Consulta de canales: production, preview, notification-phone-qa, ux-isolated-android, interaction-e2e, todos no pausados y vinculados a ramas de igual nombre; sin updateGroups devueltos. `eas update:list --branch production --limit 5 --json --non-interactive` devolvió lista vacía. No se publicó OTA. La submission iOS `d2a6ee83-7c1a-406e-979c-3c79e6460b73` está cancelada; Apple sí tiene build29 mediante la vía de upload posterior. No atribuir ese upload a una submission EAS exitosa.

## Implementación

- URL estable `/app`; landing pública ES/EN y ambas plataformas siempre seleccionables. Detección de iPhone/iPad/Android solo establece prioridad, no bloquea alternativas. No se hace un redirect automático fuera de TDF.
- Única configuración de distribución: `tdf-hq-ui/public/mobile-distribution.json`. El validador exige coherencia canal/plataforma/destino/identidad, HTTPS, fechas y política de admisión para closed testing. Solo URLs Apple/Google exactas; nunca destinos arbitrarios ni Expo artifacts como tienda.
- La landing refresca configuración cada minuto, recalcula expiración y revalida antes del clic. Caducidad, cupo lleno/desconocido o error inicial llevan a solicitud de acceso. **No existe sincronización en tiempo real de cupos con las tiendas**; actualizar la evidencia antes de `validUntil` y ante un cierre de cupo. Esto falla cerrado al caducar, pero no promete resolver carreras con cupos de Apple.
- CTAs en PublicBranding: navegación, footer, /tdf, inicio, fans/comunidad, perfiles; tarjeta contextual descartable durante 30 días en otras superficies móviles relevantes. Footer compacto; sin interstitial ni modal obligatorio. Menú de sesión persistente. Invitación posterior a signup conserva la navegación original, no añade campos al registro.
- Admisión sin formularios cuando existe enlace externo abierto. Solicitud voluntaria con email y consentimiento cuando no existe acceso comprobado. Se reutiliza `/feedback` y sus catálogos publicados; los operadores reciben la solicitud por el flujo existente y deben resolver admisión. Una solicitud guardada **no** significa tester admitido ni lista Google modificada.
- Feedback web y nativo: bug, UX, idea, comentario; selección de categoría publicada por intención; solicitudes/comentarios usan permissions/question/suggestion según disponibilidad, con Idea como alternativa informativa del catálogo vigente y tipo explícito en el contenido. No se usa el default Bug para solicitudes ni comentarios generales; se prefiere P4 para entradas informativas. Captura PNG/JPEG opcional de máximo 5 MB; descripción hasta 4.000 caracteres, conservada en memoria si falla. El formulario nativo permite excluir la metadata técnica. No se agregan tokens, emails de sesión, logs ni IDs de otras personas a la metadata/analytics. Los videos no se aceptan en este incremento porque no se verificó soporte seguro del endpoint para ese tipo/tamaño.
- Mobile: entry persistente en Perfil y Acerca de. Tras tres sesiones separadas al menos 30 minutos, tarjeta opcional; dismiss 30 días, opt-out persistente. El primer arranque observado no se denomina instalación.

## Analytics y atribución

Reutiliza PostHog. `mobile_promo_viewed` usa IntersectionObserver, no simplemente montaje. Eventos: `mobile_promo_dismissed`, `mobile_testing_interest_clicked`, `mobile_platform_selected`, `mobile_testing_join_clicked`, `mobile_store_clicked`, `mobile_testing_request_submitted`, `mobile_first_open`, `mobile_feedback_opened`, `mobile_feedback_submitted`.

Propiedades web: platform, surface, entry_surface, locale, authenticated, distribution_status cuando se conoce, source/medium/campaign. UTMs se conservan entre superficies TDF y se leen del mecanismo first-party ya existente; solo etiquetas alfanuméricas/guion de hasta 80 caracteres. No se transmiten querystrings completos, emails ni tokens. El clic se captura antes de navegar; la telemetría no bloquea el destino y un bloqueo del navegador/adblock puede perderlo. No se promete entrega perfecta.

`join_clicked` significa clic hacia opt-in, no aceptación observada. `request_submitted` solo tras 2xx del backend. `feedback_submitted` solo tras 2xx; nunca contiene texto/capturas/contacto. `mobile_first_open` es primer arranque observado de esta integración; reinstalar/borrar datos puede repetirlo. No hay Install Referrer/AdServices/deferred deep linking implementado: no atribuir instalaciones individuales a un UTM ni unir identidades de tienda. Los clientes sin clave PostHog hacen no-op; validar que la configuración de deployment esté habilitada antes de declarar recepción productiva.

## Deep links y dominios

Consulta HTTPS live devolvió JSON de asociación válido en `www.tdfrecords.net/.well-known/apple-app-site-association` y `assetlinks.json`: iOS team `83J23NPXG7`, bundle correcto; Android package correcto y dos fingerprints. Source mantiene ambos hosts www y pages.dev para /eventos/ y /conversacion/. `/app` permanece web, evitando abrir una ruta nativa no soportada. No se inventaron certificados ni se ampliaron rutas capturadas.

Los tests existentes de Expo Router comprueban resolución/allowlist, pero **no sustituyen handoff físico firmado**. Sigue pendiente probar abrir links en dispositivos con/sin app y verificar certificados contra Play App Signing actual. Se conservaron callbacks OAuth y compatibilidad pages.dev. URLs legales nativas pasan al dominio TDF comprobado; la página histórica /mobile-app enlaza /app y conserva las rutas de privacidad, soporte, términos y borrado.

## Operación y paso a producción

Antes de modificar `mobile-distribution.json`: comprobar consola y URL como tester elegible; registrar timestamp, build y commit, Beta Review/track, cupos y países. Para iOS public, exigir App Store realmente distribuida y URL id6779786470. Para Android public, exigir production publicado y package correcto; no basta draft/completed upload. Cambiar estado y URL en la misma revisión; las superficies derivan el CTA sin reimplementarse. Los enlaces a Google Play (incluido el canal de pruebas) usan la insignia oficial de Google Play; la insignia de App Store se usa solo con una ficha pública de App Store, por lo que TestFlight y las preventas conservan su enlace de texto accesible. Las insignias oficiales no se alteran.

Solicitudes: revisar el feedback recibido, coordinar con el usuario solo con su consentimiento, admitir en el canal autorizado y verificar instalación/primer uso por separado. Retiro: TestFlight/Play Testing y contacto de privacidad para solicitudes. No se enviaron campañas, correos de invitación ni mensajes a terceros durante este trabajo.

## Fuentes primarias y decisiones

- [Apple: invitar testers externos](https://developer.apple.com/help/app-store-connect/test-a-beta-version/invite-external-testers/) y [TestFlight](https://developer.apple.com/testflight/): aprobación, grupos y capacidad; distinguir interno/externo/público.
- [Google: tracks de testing](https://support.google.com/googleplay/android-developer/answer/9845334) y [requisitos de cuentas personales nuevas](https://support.google.com/googleplay/android-developer/answer/14151465): opt-in, elegibilidad y requisitos de producción, sin extrapolar tipo de cuenta.
- [Expo: runtime versions](https://docs.expo.dev/eas-update/runtime-versions/) y [deploy updates](https://docs.expo.dev/eas-update/deployment/): commit/build/channel/runtime son dimensiones distintas; sin OTA especulativa.
- [Apple: associated domains](https://developer.apple.com/documentation/xcode/supporting-associated-domains) y [depurar universal links](https://developer.apple.com/documentation/technotes/tn3155-debugging-universal-links): asociación HTTPS no acredita una prueba de dispositivo.
- [Android: App Links](https://developer.android.com/training/app-links/about): huella de firma y verificación del sistema necesarias.
- [WCAG 2.2](https://www.w3.org/TR/WCAG22/): semántica, foco, reflow y tamaño de objetivos. Controles nuevos de al menos 44px web/48dp nativo, sin animación obligatoria. Axe/browser no certifican VoiceOver/TalkBack físicos.

La invitación contextual, el consentimiento independiente, las opciones de descarte y la separación de clic/admisión/instalación son decisiones del diseño; no se afirma haber hecho un experimento A/B ni haber demostrado incremento de conversión.

## QA registrado

- Web: 44 pruebas focalizadas (distribución, formulario, PublicBranding, login) pasaron; lint y typecheck pasaron.
- El primer build excedió el presupuesto al precargar analytics. Tras carga diferida, build pasó: 5 preloads, 362.010 bytes gzip iniciales, límite intacto.
- Browser: 19/20 pasaron en Chromium desktop/phone/tablet, Firefox y WebKit; la primera ejecución coincidió con reconstrucción de assets y un arranque tablet no encontró la ruta. Se retuvo el fallo; la repetición del caso tablet sobre build estable pasó (1/1), sin aflojar aserciones.
- Mobile: release:check pasó; 89 suites/558 tests de base con cambios; pruebas finales específicas de feedback/participación/perfil pasaron. Expo Doctor 17/17 con red; 12 pruebas Python de guards de firma/artefactos pasaron.
- No hay certificación de instalación/VoiceOver/TalkBack física, ni recepción productiva PostHog, ni despliegue afirmado.

## Integración revisada y comprobaciones adicionales

- Mobile PR [127](https://github.com/diegueins680/TDF-mobile/pull/127) integrado con aprobación independiente en `abf4d1dd5735a4acf96272f73f3dfb20a364fd87`. No implica distribución de un binario nuevo.
- Mobile PR [128](https://github.com/diegueins680/TDF-mobile/pull/128) sincroniza el registro `/app` y los tipos con la API canónica del parent. `main` mobile contenía declaraciones generadas de pagos no presentes en `tdf-app/main`; regenerar desde el OpenAPI vigente conserva el checkout nativo y pasa TypeScript y 18 tests de checkout/feedback, además de 10 del registro. No se incorporó backend de ramas ajenas.
- El primer CI web ejecutó 2.691 tests: 2.690 pasaron y el registro detectó correctamente que faltaba `/app`. Corregido en el catálogo compartido; 37 pruebas focalizadas posteriores pasan. Se corrigieron cuatro expresiones señaladas por el lint de CI, sin desactivar reglas.
- La ejecución local completa tuvo además dos suites con timeouts bajo carga. Su repetición aislada pasó (9 tests); no se cambiaron aserciones ni timeouts.
- Preview Cloudflare del primer commit: https://24ea74f9.tdf-app.pages.dev/app; manifiesto de distribución descargado y comprobado. Es preview, no producción.
- La auditoría adicional `audit:features` detecta una omisión previa, `/configuracion/fuentes-videos`, ajena a la landing. No se oculta ese diagnóstico ni se afirma que esta auditoría adicional esté verde.

### Actualización de main durante la revisión

El repositorio principal incorporó pagos PR #414 en `fdac8e76523befee1603f49f6c7cf7d00762931b` mientras se revisaba este trabajo. Se integró esa base conservando la carga diferida de rutas y la invitación posterior a signup. Mobile [PR #130](https://github.com/diegueins680/TDF-mobile/pull/130) regenera los dos archivos compartidos contra esta API nueva, incluyendo ahora las declaraciones de pagos y las 159 entradas del catálogo. No se modifica código de checkout en esa sincronización. Typecheck y 27 pruebas de registro/checkout pasan; CI mobile también pasa.

La web corregida sobre esta base pasa 37 pruebas focalizadas y el build: 318.464 bytes gzip iniciales. La matriz previa completa pasó 20/20; se repite sobre esta base con una aserción adicional de selección de archivo mediante Enter. Los formularios de la beta antigua se orientan a `/app`, sin prometer que el binario TestFlight 19 incluya el nuevo formulario nativo.

### Pin final y QA del candidato

Mobile #130 integrado con aprobación independiente en `2b31ed16f6f2daa0c25da4091d8aa372a0014fce`, fijado por el parent. La matriz final sobre main actualizado terminó **20/20** en Chromium desktop/phone/tablet, Firefox y WebKit, con axe, reflow, dismiss persistente y selección de adjunto mediante Enter. Las cinco regresiones de procedencia de catálogos también pasan; no se eliminaron pruebas ni se relajaron límites.

El pin tiene el mismo árbol que el candidato `ce6cc51` validado por Mobile Validate [37248275111](https://github.com/diegueins680/TDF-mobile/actions/runs/37248275111). El código fuente nativo nuevo aún necesita un artefacto firmado y distribución autorizada: los builds públicos/beta existentes no contienen estos cambios.

### Correcciones de revisión

La revisión automática detectó siete problemas de UX/datos que se corrigieron antes del merge: invitación tras alta Google; invitación dentro del contenido visible de ambos layouts; eliminación del banner duplicado en perfiles; carga explícita del manifiesto; estados públicos sin dependencia del cupo beta; comentarios generales y solicitudes fuera de triage de bugs. Las instrucciones de instalación también distinguen beta, tienda pública y preventa. La corrección equivalente nativa está en [PR #131](https://github.com/diegueins680/TDF-mobile/pull/131), con pruebas del categoryId efectivamente enviado.

Nueva comprobación ASC 2026-10-05 02:41 UTC: último upload 29 VALID y App Store 1.0.1 REJECTED, sin cambio. Se inició el pipeline firmado [iOS build 30](https://github.com/diegueins680/TDF-mobile/actions/runs/37256446684) del commit `2b31ed16f6f2daa0c25da4091d8aa372a0014fce`; no hace submission ni publicación y precede al ajuste de categoría de #131. Un resultado de build no sustituye la validación física pendiente.
