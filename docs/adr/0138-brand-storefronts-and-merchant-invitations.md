# ADR 0138: Tiendas de marca, invitaciones a comerciantes y anuncio derivado de la tienda

Estado: propuesto; decisiones tomadas por el dueño del producto el 2026-12-22.
Extiende ADR 0105 (directorio y clasificados) y el diseño de tiendas de merch
(`docs/artist-merch/DESIGN.md`). No enciende ningún flag de merch.

## Contexto

Las tiendas de merch solo podían pedirlas perfiles de artista, banda o proyecto
reclamados o verificados, y toda tienda esperaba revisión del equipo. TDF quiere
invitar a comerciantes que no son artistas (el primer caso es una marca de
camisetas personalizadas) y que su llegada funcione de principio a fin: perfil,
tienda, galería y presencia en los clasificados.

Ya existían tres piezas reutilizables: los enlaces personales de invitación a
artistas (token aleatorio del que solo se guarda el SHA-256), los anuncios
derivados de perfiles de artista (un anuncio por perfil, sincronizado por
triggers, no editable a mano) y la política de comisión por tienda con fecha de
fin.

## Decisión

1. **Nuevo tipo de perfil `brand` («Marca»).** Es un perfil del directorio como
   cualquier otro y puede pedir tienda. No se reutiliza `company` porque ese tipo
   describe empresas del sector musical y no debe ganar una tienda por accidente.
2. **Enlace personal de un solo uso para comerciantes.** Lo emite un
   administrador estricto. Quien lo canjea obtiene el derecho a abrir **una**
   tienda de marca que nace aprobada y activa. El enlace no crea el perfil: la
   persona lo crea por el flujo normal, guiada. Cada producto sigue pasando por
   revisión del equipo.
3. **La regla vive en la base de datos.** El trigger de elegibilidad acepta una
   tienda de marca si el dueño tiene una invitación canjeada, sin revocar y sin
   tienda, y bloquea la fila para que dos solicitudes simultáneas no abran dos
   tiendas.
4. **Comisión piloto en la invitación.** La invitación puede llevar una comisión
   y una duración; al abrir la tienda se registra como política con fecha de fin.
   Al terminar aplica la política global (10 %) sin intervención.
5. **Un anuncio por tienda de marca.** Categoría `merch-store`. Se deriva de la
   tienda y del perfil con el mismo mecanismo de los anuncios de artista. Los
   productos no se convierten en clasificados: siguen en comercio (ADR 0105).
6. **Guía de llegada calculada en el servidor.** El panel muestra seis pasos y
   su avance sale del estado real de la tienda, no de una lista recordada en el
   dispositivo.

## Alternativas descartadas

- **Reutilizar `company` u `organization`:** abriría tiendas a perfiles que nunca
  las pidieron y mezclaría dos significados.
- **Que el enlace cree el perfil y la tienda con datos escritos por el equipo:**
  publicaría un perfil que la persona no revisó.
- **Aprobar la tienda a mano después de la solicitud:** es lo que ya existía y
  deja a la invitada esperando sin poder cargar productos.
- **Un clasificado por producto:** duplicaría el catálogo y contradice ADR 0105.
- **Guardar el avance de la guía en el navegador:** se perdería al cambiar de
  teléfono a computadora y podría afirmar pasos que no ocurrieron.

## Consecuencias

- Una invitación canjeada evita la cola de tiendas; por eso solo la emite un
  administrador estricto, vence, se puede revocar antes del canje y queda
  auditada con su emisor como revisor de la tienda.
- La migración es solo hacia adelante. Para retirar la función se revocan las
  invitaciones sin usar y se suspenden las tiendas, lo que pausa sus anuncios.
- Canjear y solicitar tienda siguen exigiendo el flag `merch.seller_applications`;
  encenderlo en producción es una decisión aparte del dueño del producto.
- El enum `DirectoryProfileKind` gana un valor: web y mobile regeneran sus tipos.

## Pendiente fuera de este ADR

Códigos de descuento por tienda, edición de producto con tallas y colores, cobro
de pedidos de merch con los métodos activos, datos de pago de la vendedora y la
excepción piloto a ADR 0115 (TDF cobra y paga por transferencia) tienen sus
propios cambios y registros.
