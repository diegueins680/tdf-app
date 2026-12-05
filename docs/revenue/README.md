# Ingresos TDF / TDF revenue

Material de trabajo para que TDF Records empiece a cobrar por sus servicios y por el marketplace. Primera entrega: 28 de noviembre de 2026.

Working material for TDF Records to start charging for its services and for the marketplace. First delivery: November 28, 2026.

## Contenido / Contents

| Archivo / File | Qué es / What it is |
| --- | --- |
| [precios.md](precios.md) | Lista de precios pública, español e inglés. / Public price list, Spanish and English. |
| [campaigns/2026-12-diciembre.md](campaigns/2026-12-diciembre.md) | Textos y calendario de la campaña de diciembre. / December campaign copy and calendar. |
| [contratos/evento-cliente.md](contratos/evento-cliente.md) | Borrador del contrato de evento con el cliente (versión que rige). / Draft client event contract (governing version). |
| [contratos/evento-cliente.en.md](contratos/evento-cliente.en.md) | Traducción al inglés del contrato. / English translation of the contract. |
| [contratos/musico-evento.md](contratos/musico-evento.md) | Borrador del contrato marco con músicos (versión que rige). / Draft framework contract with musicians (governing version). |
| [contratos/musico-evento.en.md](contratos/musico-evento.en.md) | Traducción al inglés del contrato con músicos. / English translation of the musician contract. |
| [contratos/proveedor-marketplace.md](contratos/proveedor-marketplace.md) | Borrador de las condiciones para proveedores del marketplace (versión que rige). / Draft terms for marketplace providers (governing version). |
| [contratos/proveedor-marketplace.en.md](contratos/proveedor-marketplace.en.md) | Traducción al inglés de las condiciones para proveedores. / English translation of the provider terms. |
| [plantillas/cotizacion-evento.md](plantillas/cotizacion-evento.md) | Plantilla de cotización de evento. / Event quote template. |
| [terminos/verificado-por-tdf.md](terminos/verificado-por-tdf.md) | Términos de «Verificado por TDF». / "Verificado por TDF" terms. |
| [terminos/tarjeta-de-regalo.md](terminos/tarjeta-de-regalo.md) | Términos de la tarjeta de regalo. / Gift card terms. |
| [terminos/reservas-y-cancelaciones.md](terminos/reservas-y-cancelaciones.md) | Reservas, cambios y cancelaciones de los servicios del estudio. / Bookings, changes and cancellations for studio services. |
| [operaciones/cobros.md](operaciones/cobros.md) | Cómo cobrar hoy y cómo activar el cobro en la app. / How to collect today and how to turn on payment in the app. |
| [operaciones/manual.md](operaciones/manual.md) | Alta de proveedores, sesión de verificación, disputas y respuestas a clientes. / Provider onboarding, verification session, disputes and client replies. |
| [decisions.md](decisions.md) | Decisiones tomadas y su razón. / Decisions taken and why. |

## Qué queda fuera de este repositorio / What stays out of this repository

Este repositorio es público. Las metas de ingreso, los costos de músicos, los márgenes y el presupuesto viven en el proyecto privado de TDF, no aquí.

This repository is public. Revenue targets, musician costs, margins and the budget live in TDF's private project, not here.

## Cómo se cobra hoy / How TDF gets paid today

Comprobado en producción el 28 de noviembre de 2026 con `GET /commerce/payment-capabilities`:

- Reservas: transferencia bancaria revisada a mano. Tarjeta y PayPhone no tienen ruta.
- Servicios profesionales y entradas: billetera PayPal.
- `/reservar` crea reservas tentativas sin cobro: no hay una política de reserva pagada aprobada.

Checked in production on November 28, 2026 with `GET /commerce/payment-capabilities`:

- Bookings: manually reviewed bank transfer. Card and PayPhone have no route.
- Professional services and tickets: PayPal wallet.
- `/reservar` creates tentative bookings without payment: no approved payable-booking policy exists.

## Reglas / Rules

- Todo precio y toda afirmación de un anuncio deben ser ciertos el día en que se publica. Sin testimonios, clientes ni cifras inventadas.
- Los contratos y las notas tributarias son borradores hasta que los revise un abogado o un contador con licencia en Ecuador.
- El español de Ecuador es la versión que rige en todo lo que un cliente o un proveedor lee o firma.

- Every price and claim in an ad must be true the day it runs. No invented testimonials, clients or figures.
- Contracts and tax notes are drafts until a lawyer or accountant licensed in Ecuador reviews them.
- Ecuadorian Spanish is the governing version of anything a client or provider reads or signs.
