# Máquina de estados de producción

La clave de edición identifica un evento social canónico. Sus sectores de trabajo son independientes del período de inscripción. Un documento o un recibo pertenece a una sola edición. El permiso de aprobación final proviene de una identidad TDF verificada configurada por el operador. Si falta, la operación final se rechaza.

| Transición | Precondición | Próximo estado y observación |
|---|---|---|
| Crear | Administrador actual, clave libre, fecha válida | Evento en planificación y espacio privado; el inventario se calcula en el evento que usa checkout. |
| Ajustar aforo | Producción autorizada, A ≥ personal + cortesías + cupos comprometidos | Capacidad del evento social = A − personal − cortesías. Checkout y producción serializan en la misma fila. |
| Presupuestar | Producción o finanzas de la edición, cantidad ≥ 0 y precio ≥ 0 | Rubro por código; subtotal = cantidad × precio. Importes en centavos USD. |
| Comprometer auspicio | Finanzas, propuesta vigente y condiciones registradas | Compromiso independiente del efectivo recibido. |
| Acreditar | Finanzas, contrato firmado, referencia única, saldo suficiente | Un asiento por referencia; reintento idéntico no duplica, referencia contradictoria se rechaza. |
| Copiar | Permiso de lectura de la edición origen y creación en destino | Solo presupuesto y estructura expresamente escogidos. Tareas pendientes relativas al espectáculo; partes, órdenes, aceptación, adjudicaciones, recibos y derechos no se transfieren. |
| Habilitar concurso / adjudicar | Identidad de dirección y condiciones de concurso satisfechas | La aplicación conserva la versión aceptada y la decisión de adjudicación. |
| Vincular estreno | Ganador, autorización vigente de la misma edición y candidatura, recurso identificable | Publicación vinculada. Registrar actor, motivo, instante y versión. |

Los límites y contraejemplos de cada verificación deben identificarse por separado. Una prueba de importes con PostgreSQL no certifica la custodia del banco, la validez jurídica de una firma ni la recuperación de callbacks tras restaurar un respaldo.
