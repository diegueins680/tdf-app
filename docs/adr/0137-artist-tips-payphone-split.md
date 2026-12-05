# ADR 0137: Propinas a artistas con split de PayPhone

Estado: propuesto; dirección elegida por el dueño del producto el 2026-12-01 («PayPhone split»).
Extiende ADR 0136 (Botón de PayPhone con split) y ADR 0115 (ruteo neutral de proveedores). No
modifica el camino Stripe de las propinas (PAY-TIP-001).

## Contexto

Las propinas (`POST /fans/artists/{artistId}/tips`) usan hoy un cargo destino de Stripe Connect:
el fan paga con Stripe, TDF retiene el 10 % y el resto va a la cuenta conectada del artista.

Hechos verificados el 2026-12-01:

- La plataforma Stripe es TDF Records, LLC (Estados Unidos). Los pagos transfronterizos de Connect
  solo llegan a cuentas en Estados Unidos, Reino Unido, el EEE, Canadá o Suiza
  (docs.stripe.com/connect/cross-border-payouts). Ecuador no está: un artista ecuatoriano no puede
  recibir una propina por Stripe Connect. La plataforma tiene cero cuentas conectadas.
- Stripe Global Payouts sí llega a Ecuador (USD, por transferencia internacional), pero exige
  Treasury y que TDF cobre, custodie y después pague. ADR 0115 prohíbe esa custodia.
- PayPhone ya está integrado. El Botón de Pagos con `transferTo` cifrado (ADR 0136, B2b-1) paga a
  cada receptor su parte en el mismo cobro, sin que TDF custodie el dinero. Cada receptor debe ser
  usuario PayPhone, identificado por cédula/RUC (tipo 3) o teléfono (tipo 4).
- `marketplace_payout_account` ya guarda esa identificación por perfil del directorio y proveedor.
  La pestaña Acuerdos ya permite registrarla.
- PayPhone aún no ha autorizado el split para la tienda de TDF. La autorización se pide con un
  formulario que firma TDF, tarda de 3 a 5 días hábiles y exige el Botón operando en producción.

## Decisión

1. **La propina usa el checkout canónico.** Cada propina por PayPhone es una fila
   `artist_tip_charge` con su `commerce_checkout_session` de `domain_type='artist_tip'` y
   `domain_order_id` = id de la fila. `productFlowForDomain "artist_tip" = FlowMarketplace`. El
   ruteo existente solo ofrece PayPhone cuando la cuenta, las credenciales y las capacidades
   `connected_accounts`, `split_settlement` y `seller_payouts` están verificadas para `card`.
   Ningún módulo de propinas llama a PayPhone directamente.
2. **Receptor.** El artista se resuelve como hoy (perfil de artista de la parte, listado en el
   directorio). El receptor es la `marketplace_payout_account` de PayPhone, en estado `ready`, de su
   perfil público del directorio. Si el artista tiene cero o varios perfiles públicos con cuenta
   lista, la propina por PayPhone no se ofrece (409 «Este artista aún no recibe propinas»). Al crear
   la propina se congelan el tipo y el valor de la identificación.
3. **Reparto congelado.**
   - `platform_fee_minor = monto × 10 %` redondeado hacia abajo (`artistTipPlatformFeeCents`).
   - `processing_fee_minor` sale de `marketplace_payment_fee_rule` para `payphone`
     (5,75 % por defecto).
   - `artist_amount_minor = monto − platform_fee − processing_fee` (si la asume el artista), nunca
     negativo. Si es cero, la propina se rechaza antes de crear el checkout.
   Al verificar el cobro, el diario debita el total a `cash.payphone` y acredita el reparto
   congelado: la parte de TDF a `revenue.artist_tip`, la del artista a `liability.artist_payable`
   y la del procesador a `liability.processing_fee_payable`. Se omiten los importes de cero.
4. **Límites.** Monto entre USD 1,00 y USD 500,00; solo USD. El mínimo garantiza un neto positivo
   para el artista después de las comisiones.
5. **Estados.** `artist_tip_charge.status`: `pending` → `paid` | `failed` | `expired`. Solo la
   conciliación autenticada con PayPhone marca `paid`. Un trigger sobre `commerce_checkout_session`
   pasa la propina a `paid` cuando el checkout queda verificado, igual que en las entradas y los
   acuerdos (`*_require_verified_payment`). Ningún administrador puede marcarla pagada.
6. **Ejecución.** `lockCheckoutSplit` gana un caso `artist_tip`: bloquea la fila, comprueba que
   siga `pending`, que proveedor, monto y moneda coincidan con el checkout y devuelve el receptor
   congelado con `artist_amount_minor`. El `splitGuard` del ejecutor lo vuelve a comprobar en la
   transacción que registra el intento. Tanto el inicio del pago como la conciliación bloquean
   primero el checkout y después la propina.
7. **Idempotencia.** Se conserva la regla de PAY-TIP-001: la misma `Idempotency-Key` con la misma
   solicitud devuelve el mismo checkout; con otra solicitud es un conflicto.
8. **Interfaz.** El perfil público del artista muestra «Dar propina» solo cuando el backend
   informa que el artista la recibe. El fan elige el monto, ve el reparto (artista, TDF,
   procesador) y paga en la página alojada de PayPhone. El artista registra su cuenta de cobro de
   PayPhone en su perfil (componente existente de la pestaña Acuerdos).
9. **Gate.** Nuevo flag `fans.artist_tips_payphone`, FALSE en todos los entornos. Se enciende solo
   con la autorización de split de PayPhone y la evidencia de capacidades registrada.
10. **Stripe se mantiene** para artistas con cuenta conectada en un país soportado (PR #879 exige
    la capacidad de transferencias activa). Cuando ambos están disponibles, el fan elige.

## Fuera de alcance

- Reembolsos: el split inmediato de PayPhone no se revierte solo. Una propina pagada por error se
  devuelve a mano y queda registrada en `directory_audit_event`.
- Recibos tributarios de la propina: no se emiten en esta fase (pendiente de decisión contable).

## Consecuencias

- Ninguna propina por PayPhone se cobra hasta que PayPhone autorice el split. El código puede
  fusionarse antes, apagado.
- La identificación del receptor queda en claro, igual que en ADR 0136. Se revisa con privacidad
  antes de abrir el registro a todos los artistas.
- La comisión del procesador reduce lo que recibe el artista salvo que se cambie la regla.

## Decisiones pendientes del dueño

1. Enviar a PayPhone el formulario de autorización de split, pidiendo la modalidad «al día
   siguiente» (camino crítico, 3 a 5 días hábiles).
2. Quién asume la comisión de PayPhone en las propinas (por defecto, el artista).
3. Confirmar los límites de USD 1 a USD 500.
4. Registrar la cuenta de cobro de PayPhone del primer artista (Diego Saa): cédula o teléfono de
   su usuario PayPhone.

## Entregas

1. Este ADR.
2. Backend: migración (`artist_tip_charge`, triggers y flag), dominio `artist_tip` en el ruteo y
   el ejecutor, y ruta pública para crear la propina por PayPhone con su estado.
3. Web y móvil: botón «Dar propina» en el perfil del artista y página de resultado.

## Fuentes (consultadas 2026-12-01)

- Stripe, Cross-border payouts: https://docs.stripe.com/connect/cross-border-payouts
- Stripe, Global Payouts: https://docs.stripe.com/global-payouts
- Stripe, Global Payouts recipient requirements:
  https://docs.stripe.com/global-payouts/recipient-requirements
- PayPhone, Implementación de split: https://docs.payphone.app/split-de-pagos
