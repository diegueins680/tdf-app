# ADR 0140: Pago en línea de pedidos de tienda y excepción piloto de pago manual a vendedoras

Estado: propuesto; decisiones tomadas por el dueño del producto el 2026-12-22.
Extiende ADR 0138 y ADR 0139. Hace una excepción acotada a ADR 0115
(`0115-provider-neutral-payment-routing.md`). No enciende ningún flag de merch.

## Contexto

Los pedidos de tienda se creaban, pero no podían pagarse en línea: el checkout
quedaba en `holding`, estado que el ejecutor compartido de pagos no acepta, y el
pedido no publicaba su checkout. Además, ADR 0115 rechaza expresamente que TDF
reciba el dinero de una vendedora y se lo pague después a mano ("un libro mayor
interno no vuelve conforme la custodia ni la agregación") y deja el checkout de
marketplace cerrado hasta contratar un flujo de fondos administrado por el
proveedor. Para abrir las primeras tiendas de marca, el dueño del producto
decidió cobrar con los métodos ya activos en TDF y pagar a la vendedora por
transferencia, como piloto.

## Decisión

1. **El pedido se paga con el ejecutor compartido.** El checkout de un pedido
   de tienda nace en `awaiting_payment` y el pedido publica su checkout
   (`payment`). La compradora paga desde la página del pedido con los métodos
   alojados por el proveedor (PayPhone, Placetopay) que estén listos para el
   flujo `merchandise`. No se crea un adaptador nuevo.
2. **Interruptor propio.** `merch.checkout.hosted` nace apagado en todos los
   ambientes. El ejecutor compartido rechaza un pedido de tienda si ese
   interruptor, `merch.checkout` o `merch.checkout.runtime_ready` están
   apagados en el ambiente del checkout. No hay atajo de sandbox.
3. **Un pedido se paga una sola vez.** Si el pago falla, la base libera el
   stock y marca el pedido como fallido; el ejecutor rechaza otro intento y la
   compradora hace un pedido nuevo. Así nunca se cobra stock que ya no está
   apartado.
4. **Un pago en curso protege el pedido.** Mientras exista un intento sin
   respuesta final, el pedido no se puede cancelar y su vencimiento espera,
   como máximo 30 minutos después del plazo original. Pasado ese tiempo el
   stock se libera y el intento queda para conciliación.
   El vencimiento bloquea primero el checkout y decide después: un pago
   admitido justo en el plazo siempre se toma en cuenta. Pasado el plazo no se
   admite un pago nuevo, pero la compradora puede terminar en la página del
   proveedor el que ya empezó.
5. **Excepción piloto a ADR 0115.** Durante el piloto, TDF cobra como agente de
   cobro de la vendedora y le paga por transferencia bancaria con el
   settlement manual que ya existe (lo prepara una persona, lo aprueba otra y
   el pago exige comprobante). La excepción vale solo para tiendas abiertas
   con invitación de comerciante, mientras dure su piloto: los días de piloto
   de la invitación, contados desde que abrió la tienda. El ejecutor rechaza
   el pago de un pedido de cualquier otra tienda (sin invitación, con una
   invitación sin piloto o con el piloto terminado). Cada método pasa a
   reparto automático en el proveedor cuando este lo autorice, y entonces la
   excepción termina para ese método.
6. **Datos de facturación y pago.** La vendedora es quien vende y factura. Sus
   datos (régimen, RUC, banco, cuenta, titular) los guarda una persona con
   permiso de finanzas de la tienda, que debe aceptar esa condición, y los
   verifica otra persona del equipo de TDF, indicando la versión que leyó: si
   los datos cambiaron después de esa lectura, la verificación se rechaza.
   Cualquier cambio los devuelve a "sin verificar". No se aprueba un
   settlement para una tienda sin datos verificados; la aprobación comprueba
   los datos en su misma transacción y espera a un cambio que se esté
   guardando.
   La guía de llegada de ADR 0138 gana un paso obligatorio para estos datos,
   antes de enviar el primer producto a revisión.
7. **Costo del procesador y comisión.** El settlement ya descuenta del neto de
   la vendedora el costo del procesador y la comisión de TDF (0 % durante el
   piloto de la invitación, luego la política vigente).

## Consecuencias

- La excepción no vuelve conforme la custodia: la traslada a una decisión
  explícita, acotada y reversible. Sigue bloqueada por la lista legal,
  tributaria y operativa de `docs/artist-merch/OPERATIONS.md`, que necesita
  validación profesional, y por los términos de cada proveedor sobre cobrar
  por cuenta de terceros. Ninguna de las dos cosas se resuelve en código.
- El costo del procesador de cada pedido todavía no se registra de forma
  automática: nace en cero. Hasta automatizarlo, quien prepara el settlement
  debe ingresarlo como ajuste.
- La cuenta bancaria es un dato personal guardado en texto. Lo leen las
  personas con permiso de finanzas de la tienda (enmascarada) y los
  administradores estrictos (completa, con registro de cada lectura). El
  registro de auditoría nunca contiene el número.
- Datafast, PayPal y la transferencia directa de la compradora siguen sin
  recorrido propio para pedidos de tienda.

## Adenda 2026-12-23: transferencia bancaria de la compradora

Requisito MKT-MERCH-TRANSFER-001. Un pedido de tienda también puede pagarse por
transferencia bancaria, con el mismo recorrido de las entradas de eventos y
sobre los mismos registros compartidos (intento `manual_verify`, evidencia y
decisión de una segunda persona).

1. **Interruptor.** Usa `merch.checkout.manual`, que ya existía y sigue
   apagado en todos los ambientes.
2. **Plazos.** Elegir transferencia aparta el stock 2 horas. Avisar de la
   transferencia lo aparta 48 horas desde el aviso. Son valores iniciales
   fijados en el código; el dueño del producto puede cambiarlos. El vencimiento
   de un pedido con transferencia depende solo de ese plazo, no de la regla de
   30 minutos de los pagos en curso.
3. **Quién confirma.** Una persona administradora estricta de TDF, porque el
   dinero llega a la cuenta de TDF. No puede confirmar un pedido comprado con
   su propio correo. La vendedora no confirma pagos.
4. **Un solo camino de pago.** Un pedido que eligió transferencia no puede
   iniciar un pago en línea, y al revés. Una transferencia rechazada cierra el
   pedido (decisión 3: un pedido se paga una sola vez).
5. **Dinero tardío.** Si la transferencia se confirma después de vencido el
   plazo, no se marca el pedido como pagado: queda un caso de conciliación y el
   equipo devuelve el dinero a mano.
6. **Sin comprobante adjunto.** La compradora informa solo la referencia.

La transferencia directa deja de estar entre lo pendiente de la consecuencia
final de esta decisión; Datafast y PayPal siguen sin recorrido propio. El
costo del procesador sigue sin registrarse de forma automática: los registros
compartidos de pago no guardan hoy la comisión del proveedor de un cobro, así
que no hay dato que trasladar al settlement. Una transferencia no tiene costo
de procesador.

## Adenda 2026-12-23 (2): PayPal y Datafast

Requisitos MKT-MERCH-PAYPAL-001 y MKT-MERCH-DATAFAST-001. Un pedido de tienda
también puede pagarse con PayPal y con el formulario de tarjeta de Datafast.
Los dos recorridos usan las llamadas al proveedor, los vínculos y la
verificación en el servidor que ya usan las entradas de eventos. No hay
migración nueva.

1. **Interruptores.** `merch.checkout.paypal` y `merch.checkout.datafast`, que
   ya existían y siguen apagados en todos los ambientes.
2. **Un solo camino de pago.** Cuando PayPal tiene una orden que la compradora
   puede aprobar, o Datafast un formulario que puede pagar, el pedido se paga
   solo por ese camino. Una solicitud que nunca llegó al proveedor no bloquea
   nada.
3. **Qué cierra un pedido.** El pedido libera su stock cuando su checkout
   falla (decisión 3). Por eso solo lo cierra una respuesta que prueba que no
   hubo cobro, o un cobro que no corresponde al pedido. Una solicitud sin
   respuesta y una respuesta de Datafast que no es un éxito dejan el pedido
   abierto. Las entradas de eventos cierran la orden en más casos; aquí no,
   porque un pedido cerrado ya no puede cobrarse.
4. **Dinero para un pedido que ya liberó su stock.** El pago confirmado se
   registra en la misma transacción que comprueba que el pedido sigue
   esperando pago y con su stock apartado. Si no, el pedido queda sin pagar y
   el dinero es un caso de conciliación.
5. **Datafast solo describe pedidos simples.** La proyección certificada de
   Datafast rechaza un checkout con cargo de envío o descuento. No se cambió:
   enviar a Datafast el envío o el descuento de una tienda requiere antes una
   decisión fiscal sobre la base imponible de la venta de un tercero. Esos
   pedidos se pagan por otro camino.
6. **Sin conciliación automática.** El webhook de PayPal y el proceso de
   recuperación de Datafast no pagan pedidos de tienda. Queda pendiente.

## Alternativas descartadas

- Esperar al reparto automático de cada proveedor: correcto a largo plazo, pero
  deja sin abrir las primeras tiendas; se adopta como destino, no como
  condición de entrada.
- Reintentar el pago sobre el mismo pedido: exigiría volver a apartar stock
  dentro del pago; un pedido nuevo es más simple y no puede sobrevender.
- Que la vendedora cobre por su cuenta fuera de TDF: no deja evidencia de pago
  ni permite seguimiento, devoluciones o reseñas verificadas.

## Verificación

`scripts/test-merch-order-payments.sh` (CI: `tdf_merch_payments_test`) y
`MerchRuntimeSpec` (aprobación de settlement con y sin datos verificados).
Requisitos MKT-MERCH-PAY-001, MKT-MERCH-TRANSFER-001 y MKT-MERCH-PAYOUT-001.
