# ADR 0139: Códigos de descuento por tienda, edición con revisión y galería del producto

Estado: propuesto; decisiones tomadas por el dueño del producto el 2026-12-22.
Extiende el diseño de tiendas de merch (`docs/artist-merch/DESIGN.md`) y ADR
0138. No enciende ningún flag de merch.

## Contexto

Las órdenes de merch ya tenían una columna de descuento, siempre en cero: no
había forma de crear ni de aplicar un código. El panel del vendedor creaba
productos pero no permitía corregirlos, ordenar o quitar fotos ni indicar talla
y color. Al revisar el código aparecieron además dos huecos: un producto
publicado podía editarse sin volver a revisión, y editar un producto
sobrescribía el stock sin comprobar las unidades ya reservadas o vendidas.

## Decisión

1. **El código es de la tienda y lo paga quien vende.** Cada tienda crea sus
   códigos; el texto es único dentro de la tienda, no en toda la plataforma. El
   descuento se resta del subtotal de productos, nunca de la entrega, y la
   comisión de TDF se calcula sobre lo que queda.
2. **Términos inmutables.** Porcentaje o monto fijo, con fechas, tope de usos y
   compra mínima opcionales. Después de crear un código solo se puede apagar o
   encender. Así el descuento de una orden siempre se explica con la fila del
   código y con el registro de canje de la propia orden.
3. **Un canje por orden, guardado con la orden.** La orden con descuento exige
   un canje que repita su monto (restricción diferida). Una orden cancelada
   devuelve su uso. Una orden con pago fallido lo conserva mientras su checkout
   todavía se pueda pagar (hasta que venza, o mientras haya un reintento en
   curso), porque el reintento mantiene el descuento sin volver a pedir el
   código; después lo devuelve.
4. **El tope se respeta con compras simultáneas.** El checkout bloquea la fila
   del código y cuenta los usos después del bloqueo.
5. **Vista previa sin reserva.** El carrito puede preguntar cuánto descuenta un
   código; la orden vuelve a aplicarlo con la misma regla. Los códigos
   inexistentes, apagados, vencidos o agotados reciben la misma respuesta.
6. **Lo que ve quien compra es lo que TDF revisó.** Un producto a la venta no
   se edita: se pausa, se corrige y vuelve a revisión. Un producto pausado solo
   regresa a la venta por revisión.
7. **El stock con pedidos no se toca al editar.** Editar un producto fija el
   stock de variantes nuevas y de las que no tienen unidades reservadas ni
   vendidas; después, el stock cambia solo por su operación propia.
8. **Galería.** Varias fotos por producto, con orden elegido por quien vende
   (la primera es la portada) y eliminación sin borrar el archivo. Quien compra
   las recorre una por una.
9. **Opciones y plazo.** Talla y color son opciones de texto de la variante. Un
   producto bajo pedido puede indicar los días que toma hacerlo. No hay subida
   de artes ni cotizaciones.

## Alternativas descartadas

- **Código único en toda la plataforma.** Obliga a las tiendas a competir por
  textos como `AMIGOS10` y revela que otra tienda ya lo usa.
- **TDF absorbe el descuento o lo comparte.** Requiere presupuesto y reglas de
  liquidación que el piloto no tiene.
- **Editar términos de un código.** Rompe la explicación de órdenes anteriores.
- **Reservar el uso en la vista previa.** Permite agotar un código sin comprar.
- **Editar productos publicados con revisión posterior.** Deja a la vista
  contenido que nadie revisó.

## Consecuencias

- Quien vende no puede cambiar un precio en caliente: pausa, corrige y espera
  revisión. Es deliberado durante el piloto; si frena la operación, se puede
  separar el precio del contenido revisado en un cambio posterior.
- Pausar un producto exige una revisión para volver a venderlo, aunque no se
  haya editado.
- La migración es solo hacia adelante. Para retirar los códigos basta apagarlos.

## Verificación

`scripts/test-merch-catalog-discounts.sh` y las pruebas unitarias de
`discountForTerms`, `allocateMerchDiscount` y `normalizeDiscountCode`.
Contrato: `docs/artist-merch/CATALOG_AND_DISCOUNTS.md`.
