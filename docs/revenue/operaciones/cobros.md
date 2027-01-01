# Cómo cobra TDF / How TDF collects

Pasos para cobrar las ventas propias de TDF en diciembre de 2026 y para activar el cobro dentro de la app. Comprobado contra producción y contra el código el 28 de noviembre de 2026. English version below.

Ninguna credencial se escribe en este repositorio, en un chat ni en un pull request. Encender un gate de pagos en producción, hacer un cobro real de prueba o devolver dinero requiere la aprobación del dueño.

## A. Hoy: transferencia y PayPal, a mano

Producción solo devuelve transferencia bancaria para reservas y PayPal para servicios profesionales, y `/reservar` no cobra. Hasta que eso cambie, cada venta sigue estos pasos:

1. **Confirmar por escrito** qué se vende: la [cotización](../plantillas/cotizacion-evento.md) para eventos; un mensaje con servicio, fecha, hora y precio final para lo demás.
2. **Enviar los datos de pago.** Transferencia a la cuenta de TDF, o una solicitud de pago desde la cuenta PayPal de TDF. PayPal cobra a TDF 5,40 % más USD 0,30 por cobro, así que la transferencia va primero.
3. **Comprobar el ingreso en el banco o en PayPal** antes de confirmar la fecha. Una captura de pantalla del cliente no es un pago.
4. **Emitir la factura.**
5. **Anotar la venta** en la hoja de control: fecha, cliente, concepto, valor base, IVA, medio de pago, número de factura y estado. Las tarjetas de regalo llevan además su código y su saldo.
6. **Agendar** la sesión o el evento en el calendario del estudio (`/estudio/calendario`).

## B. Para que `/reservar` cobre el depósito

Lo que ya existe en el código:

- Un borrador de política por servicio en `service_booking_commerce_policy`, creado por la migración `2026-08-16_service_booking_checkout_runtime`.
- El checkout público, que crea el cobro del depósito y aparta la sala cuando hay una política aprobada y activa (`POST /bookings/public/checkout`).
- El pago por transferencia: el cliente envía su referencia y una persona distinta la aprueba o la rechaza (`POST /bookings/{bookingId}/manual-payment/review`).
- Las instrucciones de transferencia que ve el cliente, tomadas de `COMMERCE_BANK_TRANSFER_INSTRUCTIONS`.

Lo que falta, en orden:

1. **Decidir las condiciones de cada servicio.** Tarifa, IVA, depósito, duración mínima y máxima, plazo de cancelación y texto de condiciones. Una política aprobada no se puede editar; cambiarla exige una versión nueva. Los precios de TDF incluyen IVA y el borrador suma el impuesto encima, así que antes de aprobar hay que fijar la tarifa sin IVA y el impuesto de modo que el total sea el precio publicado.
2. **Aprobar y activar la política.** No hay pantalla ni endpoint para esto: es un cambio de datos revisado en producción. El script es `ops/hetzner/approve-studio-booking-policies.sql` (versión `estudio-2026-12-v1`): aprueba grabación de banda ($25), grabación de voz ($35), ensayo ($30) y práctica en cabina DJ ($15) por hora, con el IVA de 15 % dentro del precio (`tax_included`), y se niega si la tarifa del catálogo no es el precio publicado o si ya hay otra política activa. Sin `-v apply=1` solo muestra lo que aprobaría. Requiere la migración `2026-11-30_service_booking_inclusive_tax` y la confirmación del contador (decisión 19); lo ejecuta quien tiene acceso a producción, según `ops/hetzner/README.md`.
3. **Encender `commerce.service_bookings` en producción**, con aprobación del dueño.
4. **Revisar `COMMERCE_BANK_TRANSFER_INSTRUCTIONS`** y definir quién aprueba las transferencias. El sistema exige que quien revisa no sea quien envió la referencia.
5. **Hacer una reserva real de bajo valor** de principio a fin: reserva, transferencia, aprobación, recibo y calendario.

Condiciones propuestas para la primera política (grabación de banda, grabación de voz y ensayo):

| Condición | Valor propuesto | Valor del borrador actual |
| --- | --- | --- |
| Depósito | 50 % | 50 % |
| Duración | de 1 a 14 horas, en pasos de 1 hora | igual |
| Tiempo para pagar antes de liberar la sala | 15 minutos | 15 minutos |
| Cambio o cancelación sin costo | hasta 24 horas antes | 24 horas |
| IVA | 15 % dentro del precio publicado (`tax_included`); el contador debe confirmarlo | 12 % sumado al precio |

Texto propuesto de condiciones:

> Reservas con el 50 % del valor. El saldo se paga el día de la sesión, antes de empezar. Puedes cambiar la fecha o cancelar con devolución del depósito hasta 24 horas antes de la sesión. Con menos de 24 horas, o si no asistes, el depósito no se devuelve. El tiempo reservado corre desde la hora acordada, aunque llegues tarde.

## C. Botón de PayPhone en producción para ventas propias

Suma el pago con tarjeta y es el requisito de PayPhone para pedir el split del marketplace. El Botón se probó el 17 de noviembre de 2026 en el comercio de TDF en modo Prueba; en producción no tiene ruta.

Lo que hace el dueño en PayPhone:

1. Entrar a PayPhone con el comercio de producción de TDF.
2. Configurar la aplicación web de producción con el dominio `https://www.tdfrecords.net` y la URL de respuesta `https://www.tdfrecords.net/pagos/retorno`.
3. Obtener el token y el identificador de la tienda de producción.

Lo que necesita el servidor de producción:

1. Los secretos `PAYPHONE_TOKEN`, `PAYPHONE_STORE_ID` y `PAYPHONE_RESPONSE_URL`, cargados según `ops/hetzner/README.md`.
2. El trabajador de consultas activo: `COMMERCE_PROVIDER_QUERY_RECOVERY_ENABLED=true` y el flag `checkout.provider_query_recovery`. Sin él no se ofrece el Botón, porque PayPhone revierte un pago que no se confirma en 5 minutos.
3. La recepción de notificaciones activa: los flags `checkout.payphone.notifications` y `checkout.provider_event_worker` habilitados para producción. Los dos se crean deshabilitados. El regreso del navegador y el aviso de PayPhone entran por ahí; sin ellos un pago no tendría cómo confirmarse y el Botón no se ofrece.
4. El secreto `COMMERCE_EVENT_ENCRYPTION_KEY`, de 32 a 256 caracteres y distinto de los demás. Con él se guardan cifradas las notificaciones.
5. La cuenta del proveedor lista. Para la prueba privada, registrar la evidencia real de sandbox de `card/one_time` y `card/server_verification` en la cuenta de producción como `sandbox_verified`.

Antes de crear el pedido, ejecutar en la base de producción `ops/hetzner/payphone-card-trial-preflight.sql`. Solo lee: lista las 14 condiciones de la base de datos que el servidor comprueba para ofrecer el Botón (la cuenta de PayPhone con contrato aprobado, credenciales validadas, identificador de tienda, estado `ready` y habilitada; el flag `checkout.payphone`; las dos capacidades de tarjeta; y los tres flags de los puntos 2 y 3) y dice cuáles siguen cerradas, para la prueba privada y para el público. No ve los secretos del servidor.

Usar un evento propio de TDF con venta abierta y política aprobada. Crear para el dueño un pedido con total de USD 1,00. Si hace falta, usar un código de descuento de un solo uso para esa tarifa. Configurar `PAYPHONE_CARD_TRIAL_CHECKOUT_ID` con el UUID canónico de ese checkout en todas las instancias antes de habilitar la cuenta. Comprobar que el pedido del dueño ofrezca el Botón y que la consulta pública de capacidades no lo ofrezca. El límite es un intento por checkout, incluso después de un rechazo. Reutilizar la misma clave de idempotencia para consultar un intento interrumpido. Reservar tiempo para confirmar el pago y verificar su reverso el mismo día.

Comprobación antes de ofrecerlo al público, con aprobación del dueño para un cobro real:

1. Un pago real de bajo valor con una tarjeta propia.
2. Medir el tiempo entre el pago y la confirmación: debe ser menor a 5 minutos.
3. Verificar que el cobro se aplicó una sola vez y que el recibo llegó.
4. Reversar ese pago y verificar el resultado.
5. Después de verificar el reverso, registrar la evidencia de producción de las capacidades comprobadas. Para abrir el Botón al público, retirar el ajuste privado en todas las instancias y confirmar que `GET /commerce/payment-capabilities` con `paymentMethod=card` y `productFlow=event_ticket` devuelve una ruta.

Estado al 19 de diciembre de 2026: la prueba privada se hizo el 15 de diciembre (pedido 13). PayPhone aprobó el cobro de USD 1,00 y el dueño lo anuló ese mismo día en PayPhone Business. Producción no devuelve todavía una ruta de tarjeta al público. Para abrirla, en este orden:

1. Registrar el reverso del pedido 13 en TDF: activar `COMMERCE_PAYPHONE_TICKET_REFUNDS_ENABLED=true`; el comprador o un organizador pide la devolución del pedido completo y otra persona, organizador o administrador, la aprueba. TDF vuelve a consultar a PayPhone, registra la devolución y cierra la revisión de reverso abierta.
2. Ejecutar `ops/hetzner/payphone-card-public-evidence.sql` con `-v verified_by=<nombre>`. Sin `-v apply=1` solo muestra la evidencia y lo que cambiaría. Se niega si la cuenta de PayPhone no está lista, si ningún pedido de entradas pagado con tarjeta por PayPhone tiene su devolución completa registrada en TDF, o si queda abierta alguna revisión de reverso de PayPhone. Con `-v apply=1` marca `card/one_time` y `card/server_verification` como `production_verified`.
3. Retirar `PAYPHONE_CARD_TRIAL_CHECKOUT_ID` en todas las instancias de la API y reiniciarlas. Mientras esté definida en cualquiera, la tarjeta solo se ofrece a ese checkout.
4. Confirmar que la consulta pública de capacidades con `paymentMethod=card` y `productFlow=event_ticket` devuelve una ruta para un monto normal, por ejemplo `amountMinor=1500`.

Después:

1. Enviar a PayPhone el formulario de autorización de split, modalidad «al día siguiente». El borrador está en el proyecto privado; faltan los datos legales de TDF.
2. PayPhone responde en 3 a 5 días hábiles.
3. Para el split hace falta además `PAYPHONE_CODING_PASSWORD` y completar la tabla de `docs/marketplace/manual-gates.md`.

Costo publicado por PayPhone: 5 % más IVA sobre esa comisión.

## D. Orden recomendado

1. Sección A desde hoy.
2. Sección C apenas el dueño tenga las credenciales de producción.
3. Sección B cuando esté fijada la tarifa sin IVA de cada servicio.

## E. Datafast (Dataweb) en producción: prueba privada

Datafast entregó las credenciales de producción el 30 de diciembre de 2026 y pide una captura del formulario de pago y una prueba final coordinada con ellos antes de dar por terminada la certificación. La prueba privada permite hacer ambas cosas sin ofrecer la tarjeta de Datafast a ningún otro comprador.

Qué tiene que estar listo, en todas las instancias de la API:

1. `DATAFAST_ENV=production`, `DATAFAST_BASE_URL` en el host de producción de oppwa.com, `DATAFAST_ENTITY_ID`, `DATAFAST_BEARER_TOKEN`, `DATAFAST_MID`, `DATAFAST_TID`, `DATAFAST_PSERV` y `DATAFAST_USER_DATA2`, sin `DATAFAST_TEST_MODE`.
2. `DATAFAST_TAX_PROJECTION=untaxed_base0` solo si el dueño confirma que las entradas vendidas por Datafast tienen IVA 0 %. Sin ese ajuste no se envía el desglose de impuestos que Datafast exige.
3. La cuenta de Datafast de producción en la base: contrato aprobado, credenciales validadas, `merchant_account_ref` igual a `DATAFAST_ENTITY_ID`, estado `ready`, y el flag `checkout.datafast` habilitado. Registrar la evidencia de la certificación de diciembre de 2026 de `card/one_time` y `card/server_verification` en la cuenta de producción como `sandbox_verified`.

Antes de crear el pedido, ejecutar en la base de producción `ops/hetzner/datafast-card-trial-preflight.sql`. Solo lee: lista las 10 condiciones de la base de datos y dice cuáles siguen cerradas, para la prueba privada y para el público.

Usar un evento propio de TDF con venta abierta y política aprobada. Crear para el dueño un pedido con total de USD 1,00. Configurar `DATAFAST_CARD_TRIAL_CHECKOUT_ID` con el UUID canónico de ese checkout en todas las instancias antes de habilitar la cuenta. Mientras esté definida, la tarjeta de Datafast solo se ofrece a ese checkout, y un valor vacío o mal formado la cierra para todos. Comprobar que el pedido del dueño ofrezca el formulario y que la consulta pública de capacidades no devuelva una ruta de Datafast. El límite es un intento por checkout, incluso después de un rechazo.

Con el formulario visible, enviar la captura a Datafast y acordar con ellos la fecha y la hora de la prueba final. No pagar antes de esa coordinación, y avisarles por correo en cuanto se haga la transacción.

Después de que Datafast confirme la prueba y de verificar su reverso, registrar las dos capacidades como `production_verified` y retirar `DATAFAST_CARD_TRIAL_CHECKOUT_ID` en todas las instancias para abrir la tarjeta al público.

---

# How TDF collects (English)

Steps to collect on TDF's own sales in December 2026 and to turn on payment inside the app. Checked against production and the code on November 28, 2026.

No credential is written in this repository, in a chat or in a pull request. Turning on a payment gate in production, making a real test charge or refunding money requires the owner's approval.

## A. Today: bank transfer and PayPal, by hand

Production only returns bank transfer for bookings and PayPal for professional services, and `/reservar` takes no payment. Until that changes, every sale follows these steps:

1. **Confirm in writing** what is being sold: the [quote](../plantillas/cotizacion-evento.md) for events; a message with service, date, time and final price for everything else.
2. **Send the payment details.** A transfer to TDF's account, or a payment request from TDF's PayPal account. PayPal charges TDF 5.40% plus USD 0.30 per payment, so the transfer comes first.
3. **Check the money in the bank or in PayPal** before confirming the date. A customer's screenshot is not a payment.
4. **Issue the invoice.**
5. **Record the sale** in the control sheet: date, client, item, base amount, IVA, payment method, invoice number and state. Gift cards also carry their code and balance.
6. **Schedule** the session or event in the studio calendar (`/estudio/calendario`).

## B. Making `/reservar` charge the deposit

What already exists in the code:

- A draft policy per service in `service_booking_commerce_policy`, created by the `2026-08-16_service_booking_checkout_runtime` migration.
- The public checkout, which creates the deposit charge and holds the room when an approved, active policy exists (`POST /bookings/public/checkout`).
- Payment by transfer: the customer submits their reference and a different person approves or rejects it (`POST /bookings/{bookingId}/manual-payment/review`).
- The transfer instructions the customer sees, taken from `COMMERCE_BANK_TRANSFER_INSTRUCTIONS`.

What is missing, in order:

1. **Decide each service's terms.** Rate, IVA, deposit, minimum and maximum duration, cancellation window and terms text. An approved policy cannot be edited; changing it takes a new version. TDF's prices include IVA and the draft adds tax on top, so before approval the pre-tax rate and the tax must be set so that the total equals the listed price.
2. **Approve and activate the policy.** There is no screen or endpoint for this: it is a reviewed data change in production. The script is `ops/hetzner/approve-studio-booking-policies.sql` (version `estudio-2026-12-v1`): it approves band recording ($25), vocal recording ($35), rehearsal ($30) and DJ booth practice ($15) per hour, with 15% IVA inside the price (`tax_included`), and refuses if the catalog rate is not the listed price or another policy is already active. Without `-v apply=1` it only shows what it would approve. It needs migration `2026-11-30_service_booking_inclusive_tax` and the accountant's confirmation (decision 19); whoever has production access runs it, following `ops/hetzner/README.md`.
3. **Turn on `commerce.service_bookings` in production**, with the owner's approval.
4. **Review `COMMERCE_BANK_TRANSFER_INSTRUCTIONS`** and decide who approves transfers. The system requires the reviewer to be someone other than the person who submitted the reference.
5. **Make one real low-value booking** end to end: booking, transfer, approval, receipt and calendar.

Proposed terms for the first policy (band recording, vocal recording and rehearsal):

| Term | Proposed value | Value in the current draft |
| --- | --- | --- |
| Deposit | 50% | 50% |
| Duration | 1 to 14 hours, in 1-hour steps | same |
| Time to pay before the room is released | 15 minutes | 15 minutes |
| Free change or cancellation | up to 24 hours before | 24 hours |
| IVA | 15% inside the listed price (`tax_included`); the accountant must confirm it | 12% added on top |

Proposed terms text (shown to customers in Spanish):

> Bookings require 50% of the price. The balance is paid on the day of the session, before it starts. You can change the date or cancel with a refund of the deposit up to 24 hours before the session. With less than 24 hours, or if you do not show up, the deposit is not refunded. Booked time runs from the agreed hour, even if you arrive late.

## C. PayPhone Botón in production for TDF's own sales

It adds card payments and is PayPhone's precondition for the marketplace split request. The Botón was tested on November 17, 2026 on TDF's merchant in Test mode; in production it has no route.

What the owner does in PayPhone:

1. Log in to PayPhone with TDF's production merchant.
2. Configure the production web application with the domain `https://www.tdfrecords.net` and the response URL `https://www.tdfrecords.net/pagos/retorno`.
3. Obtain the production token and store identifier.

What the production server needs:

1. The secrets `PAYPHONE_TOKEN`, `PAYPHONE_STORE_ID` and `PAYPHONE_RESPONSE_URL`, loaded as described in `ops/hetzner/README.md`.
2. The query worker running: `COMMERCE_PROVIDER_QUERY_RECOVERY_ENABLED=true` and the `checkout.provider_query_recovery` flag. Without it the Botón is not offered, because PayPhone reverses a payment that is not confirmed within 5 minutes.
3. Notification intake running: the `checkout.payphone.notifications` and `checkout.provider_event_worker` flags enabled for production. Both are created disabled. The browser return and PayPhone's callback come in through it; without them a payment would have no way to be confirmed and the Botón is not offered.
4. The `COMMERCE_EVENT_ENCRYPTION_KEY` secret, 32 to 256 characters long and different from the others. Notifications are stored encrypted with it.
5. A ready provider account. For the private trial, record the actual sandbox evidence for `card/one_time` and `card/server_verification` on the production account as `sandbox_verified`.

Before creating the order, run `ops/hetzner/payphone-card-trial-preflight.sql` against the production database. It only reads: it lists the 14 database conditions the server checks before offering the Button (the PayPhone account with an approved contract, validated credentials, store identifier, `ready` status and enabled; the `checkout.payphone` flag; the two card capabilities; and the three flags of points 2 and 3) and says which are still closed, for the private trial and for the public. It cannot see the server's secrets.

Use a TDF-owned event with an approved policy and tickets on sale. Create an order for the owner totaling USD 1.00, using a single-use discount for that tier if needed. Set `PAYPHONE_CARD_TRIAL_CHECKOUT_ID` to that checkout's canonical UUID on every instance before enabling the account. Verify that the owner's order offers the Button and that public capability discovery omits it. The limit is one attempt per checkout, including after a decline. Reuse the original idempotency key to recover an interrupted attempt. Allow time to confirm the payment and verify the reversal the same day.

Check before offering it to the public, with the owner's approval for a real charge:

1. One real low-value payment with the owner's own card.
2. Measure the time from payment to confirmation: it must be under 5 minutes.
3. Verify the charge was applied once and the receipt arrived.
4. Reverse that payment and verify the result.
5. After verifying the reversal, record the production evidence for the capabilities exercised. To open the Button to the public, remove the private setting on every instance and confirm that `GET /commerce/payment-capabilities` with `paymentMethod=card` and `productFlow=event_ticket` returns a route.

Status on December 19, 2026: the private trial ran on December 15 (order 13). PayPhone approved the USD 1.00 charge and the owner voided it the same day in PayPhone Business. Production does not yet return a card route to the public. To open it, in this order:

1. Record order 13's reversal in TDF: set `COMMERCE_PAYPHONE_TICKET_REFUNDS_ENABLED=true`; the buyer or an organizer requests the whole-order refund and a different organizer or admin approves it. TDF re-reads PayPhone, records the refund and closes the open reversal review.
2. Run `ops/hetzner/payphone-card-public-evidence.sql` with `-v verified_by=<name>`. Without `-v apply=1` it only shows the evidence and what would change. It refuses if the PayPhone account is not ready, if no ticket order paid by card through PayPhone has its full refund recorded in TDF, or if any PayPhone reversal review is still open. With `-v apply=1` it marks `card/one_time` and `card/server_verification` as `production_verified`.
3. Remove `PAYPHONE_CARD_TRIAL_CHECKOUT_ID` on every API instance and restart them. While it is set on any of them, cards are offered only to that checkout.
4. Confirm that the public capability lookup with `paymentMethod=card` and `productFlow=event_ticket` returns a route for an ordinary amount, for example `amountMinor=1500`.

After that:

1. Send PayPhone the split authorization form, "next day" modality. The draft is in the private project; TDF's legal details are missing.
2. PayPhone answers in 3 to 5 business days.
3. The split also needs `PAYPHONE_CODING_PASSWORD` and the completed table in `docs/marketplace/manual-gates.md`.

PayPhone's published cost: 5% plus IVA on that commission.

## D. Recommended order

1. Section A from today.
2. Section C as soon as the owner has the production credentials.
3. Section B once each service's pre-tax rate is set.

## E. Datafast (Dataweb) in production: private trial

Datafast issued the production credentials on December 30, 2026. Before closing the certification it asks for a screenshot of the payment form and a final test agreed with them. The private trial allows both without offering Datafast cards to any other buyer.

What must be ready, on every API instance:

1. `DATAFAST_ENV=production`, `DATAFAST_BASE_URL` on the production oppwa.com host, `DATAFAST_ENTITY_ID`, `DATAFAST_BEARER_TOKEN`, `DATAFAST_MID`, `DATAFAST_TID`, `DATAFAST_PSERV` and `DATAFAST_USER_DATA2`, with no `DATAFAST_TEST_MODE`.
2. `DATAFAST_TAX_PROJECTION=untaxed_base0` only if the owner confirms that tickets sold through Datafast carry 0% IVA. Without it the tax breakdown Datafast requires is not sent.
3. The production Datafast account in the database: approved contract, validated credentials, `merchant_account_ref` equal to `DATAFAST_ENTITY_ID`, status `ready`, and the `checkout.datafast` flag enabled. Record the December 2026 certification evidence for `card/one_time` and `card/server_verification` on the production account as `sandbox_verified`.

Before creating the order, run `ops/hetzner/datafast-card-trial-preflight.sql` against the production database. It only reads: it lists the 10 database gates and says which are still closed, for the private trial and for the public.

Use a TDF-owned event with an approved policy and tickets on sale. Create an order for the owner totaling USD 1.00. Set `DATAFAST_CARD_TRIAL_CHECKOUT_ID` to that checkout's canonical UUID on every instance before enabling the account. While it is set, Datafast cards are offered only to that checkout, and an empty or malformed value closes them for everyone. Check that the owner's order offers the form and that the public capability lookup returns no Datafast route. The limit is one attempt per checkout, even after a decline.

With the form visible, send the screenshot to Datafast and agree the date and time of the final test with them. Do not pay before that, and email them as soon as the transaction is made.

After Datafast confirms the test and its reversal is verified, record both capabilities as `production_verified` and remove `DATAFAST_CARD_TRIAL_CHECKOUT_ID` on every instance to open cards to the public.
