# ADR 0141: Costo del procesador por pedido de tienda y ejecución de reembolsos aprobados

Estado: propuesto el 2026-12-24. Extiende ADR 0140. No enciende ningún flag:
`merch.refunds` sigue apagado en todos los ambientes.

## Contexto

Faltaban dos piezas para poder encender el cobro de pedidos de tienda:

1. **El costo del procesador.** El neto de la vendedora es total − comisión −
   costo del procesador, pero ese costo siempre valía cero: nada lo capturaba y
   el personal debía recordarlo como ajuste al preparar la liquidación. Un cero
   no distinguía "no costó nada" de "nadie lo anotó".
2. **La ejecución del reembolso.** Un reembolso podía solicitarse y aprobarse
   por dos personas, pero `approved` no devolvía dinero y nada lo llevaba a
   `succeeded`.

## Decisión

### Costo del procesador

1. **El origen del costo es un dato.** Cada pedido pagado lleva
   `processor_fee_status`: `unknown`, `provider_reported`, `staff_recorded` o
   `no_fee`. `unknown` es el valor inicial, también para los pedidos ya pagados.
2. **Nunca se estima.** No se aplica ninguna tarifa. PayPal informa su comisión
   en la respuesta de la captura y se guarda tal cual; si la respuesta no la
   trae, o viene en otra moneda, el pedido queda `unknown`. La transferencia
   bancaria queda `no_fee` al confirmarse. Datafast, PayPhone y Placetopay no
   informan el costo de un pago: el personal lo anota en la conciliación, con la
   referencia del estado de cuenta.
3. **Libro append-only.** Cada registro va a `merch_order_processor_fee` con
   quién lo escribió y qué reemplazó. El pedido repite la fila más reciente y
   la base rechaza cualquier otro cambio del costo. Un costo informado por el
   procesador no se corrige a mano; uno anotado por el personal se puede
   corregir hasta que el pedido entra en una liquidación.
4. **Un costo desconocido bloquea la liquidación**, en la API (nombra los
   pedidos) y en la base (trigger sobre `merch_settlement_order`).
5. **La fórmula del neto no cambia.** Por eso
   `formal/payments/merch_money_arithmetic.py` no se modifica.

### Ejecución del reembolso

6. **Una sola solicitud al proveedor, detrás de un permiso confirmado.** El
   paso `approved` → `processing` del libro compartido de reembolsos es el
   permiso y se toma en una transacción propia antes de llamar a PayPal. Solo
   quien lo tomó envía la solicitud, con el identificador del reembolso como
   `PayPal-Request-Id`. Un reintento, un doble clic o un reinicio encuentran el
   permiso usado y no envían nada.
7. **El reembolso cuenta cuando se lee el registro del proveedor.** La
   respuesta a la solicitud solo nombra el reembolso. Lo completa la lectura
   posterior del registro de PayPal, que debe coincidir en reembolso, captura,
   cuenta, monto y moneda, con el mismo mecanismo que usan boletos y Domo.
8. **Resultado desconocido = reservado y a conciliación.** Sin respuesta, o con
   una respuesta que no coincide, el reembolso queda `outcome_unknown`, conserva
   su saldo reservado y abre un caso de conciliación. El sistema no reenvía ni
   libera. La salida es que el personal encuentre el reembolso en el panel de
   PayPal, registre su identificador y lo lea de vuelta. Si no aparece en el
   panel, nadie hace otro reembolso: el mismo estado se ve mientras la primera
   solicitud sigue en camino, así que la ausencia en el panel no autoriza otro
   movimiento de dinero. Queda en espera hasta que se concilie con PayPal.
9. **Los demás medios de pago van por comprobante.** En este repositorio no
   existe llamada de reembolso de Datafast, PayPhone ni Placetopay para pedidos
   de tienda, y una transferencia bancaria no tiene proveedor que la devuelva.
   El personal devuelve el dinero fuera de TDF y registra el comprobante con las
   reglas del comprobante de pago de una liquidación (imagen recodificada,
   checksum, referencia externa de un solo uso, almacenamiento privado).
10. **Regla de dos personas.** Quien solicita no aprueba, no ejecuta y no
    registra el comprobante. La base lo exige además de la API.
11. **Comisión del procesador en el reembolso.** Se guarda lo que el proveedor
    diga haber devuelto, o nada si no lo dice. El costo del pedido no cambia.
12. **Pedido ya pagado a la vendedora.** El trigger existente marca el pedido
    `adjusted` y suma a su ajuste la comisión de lo reembolsado. La liquidación
    pagada y su comprobante no se reescriben.
13. **Liquidación aún no pagada.** La liquidación copia los montos del pedido
    al prepararse. Si un reembolso se completa antes de pagar a la vendedora,
    la base actualiza esa copia y los totales en la misma transacción y deja la
    liquidación `held` con una nota y un evento de auditoría; alguien distinto
    de quien la preparó aprueba el nuevo total. Además, ni la API ni la base
    aprueban o pagan una liquidación mientras un pedido suyo tenga un
    reembolso abierto (`requested`, `approved`, `processing`) o mientras la
    copia difiera del pedido. Un reembolso siempre está abierto y confirmado
    antes de completarse, de modo que un pago que pasa esa comprobación no se
    cruza con un reembolso que no vio; la actualización toma además el mismo
    bloqueo de fila que el comprobante de pago.
14. **Pedido reembolsado por completo.** Si todavía deja un saldo (el costo
    del procesador que nadie devolvió), sigue siendo elegible para una
    liquidación y su costo se puede anotar. Mientras su costo sea desconocido
    permanece en la cola del personal, que es donde se anota; con un costo
    anotado de cero ya no debe nada y sale de la cola. Así la siguiente liquidación lo
    descuenta, igual que ya ocurría con un reembolso parcial. Solo aplica a
    pedidos entregados o devueltos, como el resto de la elegibilidad.
15. **Sin flags nuevos.** PayPal exige `merch.refunds`,
    `checkout.paypal.refunds`, `checkout.paypal.refund_reconciliation`, las
    capacidades de reembolso verificadas y las credenciales del servidor. El
    comprobante manual exige `merch.refunds`.

## Alternativas descartadas

- **Estimar el costo con la tarifa del contrato.** Daría un neto plausible y
  falso; la tarifa real varía por tarjeta, país y promoción.
- **Reintentar la solicitud con la misma clave de idempotencia.** Depende de un
  comportamiento de PayPal que no se ha confirmado en sandbox. Queda como
  decisión abierta.
- **Liberar automáticamente un reembolso sin respuesta.** Si PayPal sí lo
  ejecutó, el saldo liberado permitiría devolver el dinero dos veces.
- **Dar por completado el reembolso con la respuesta de la solicitud.** Esa
  respuesta no prueba a qué captura ni a qué cuenta se aplicó.

## Consecuencias

- Los pedidos pagados antes de esta migración quedan `unknown` y no entran en
  una liquidación hasta que el personal anote su costo.
- Un reembolso de PayPal sin respuesta que tampoco aparece en el panel queda
  reservado indefinidamente hasta que se decida cómo liberarlo.
- La recuperación del dinero de un pedido `adjusted` sigue siendo manual.
- Una liquidación con un reembolso abierto en alguno de sus pedidos no avanza
  hasta que ese reembolso se complete, falle o se cancele.
- Un pedido reembolsado por completo que nunca se entregó (cancelado antes del
  envío) no entra en una liquidación; su costo del procesador lo asume TDF
  mientras no se decida otra cosa.
- La migración también corrige el monto reembolsado del pedido, que no se
  actualizaba en el segundo reembolso parcial.
- Los nombres de campo de PayPal (`seller_receivable_breakdown.paypal_fee` en
  la captura, `seller_payable_breakdown.paypal_fee` en el reembolso) siguen su
  formato publicado y no se han probado contra sandbox.
