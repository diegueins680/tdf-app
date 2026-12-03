# Máquina de estados de producción

La clave de edición identifica un evento social canónico. Sus sectores de trabajo son independientes del período de inscripción. Un documento o un recibo pertenece a una sola edición. El permiso de aprobación final proviene de una identidad TDF verificada configurada por el operador. Si falta, la operación final se rechaza.

| Transición | Precondición | Próximo estado y observación |
|---|---|---|
| Crear | Dirección, administrador o producción con asignación en la edición de origen, clave libre, fecha válida | Evento en planificación y espacio privado; el inventario se calcula en el evento que usa checkout. |
| Ajustar aforo | Producción autorizada, A ≥ personal + cortesías + cupos comprometidos | Capacidad del evento social = A − personal − cortesías. Checkout y producción serializan en la misma fila. |
| Presupuestar | Producción o finanzas de la edición, cantidad ≥ 0 y precio ≥ 0 | Rubro por código; subtotal = cantidad × precio. Importes en centavos USD. |
| Comprometer auspicio | Finanzas, propuesta vigente y condiciones registradas | Compromiso independiente del efectivo recibido. |
| Acreditar | Finanzas, contrato firmado, referencia única, saldo suficiente | Un asiento por referencia; reintento idéntico no duplica, referencia contradictoria se rechaza. |
| Copiar | Permiso de lectura de la edición origen y creación en destino | Solo presupuesto y estructura expresamente escogidos. Tareas pendientes relativas al espectáculo; partes, órdenes, aceptación, adjudicaciones, recibos y derechos no se transfieren. |
| Habilitar concurso / adjudicar | Identidad de dirección y condiciones de concurso satisfechas | La aplicación conserva la versión aceptada y la decisión de adjudicación. |
| Vincular estreno | Ganador, autorización vigente de la misma edición y candidatura, cuatro o cinco temas, créditos y dos archivos públicos TDF del operador, uno de audio y otro de video | Sesión, recurso, colección y vínculo de estreno se escriben en una transacción. Se retiene la versión de la autorización. Repetir idéntica publicación conserva la sesión. |

Los límites y contraejemplos de cada verificación deben identificarse por separado. Una prueba de importes con PostgreSQL no certifica la custodia del banco, la validez jurídica de una firma ni la recuperación de callbacks tras restaurar un respaldo.


## Pruebas de correspondencia

El modelo financiero enumera estados alcanzables y operaciones. Cada arista se reproduce con puntos de restauración en PostgreSQL. Se compara aceptación o rechazo, firma y libro completo de referencias e importes. El modelo acota a un contrato de dos unidades, dos referencias, dos importes y dos niveles de acceso.

El modelo de ranking enumera 32 estados por proyecto. Para cada persona considera seguimiento anterior, seguimiento al corte, reacción, pertenencia al proyecto y exclusión documentada. El producto de dos proyectos del mismo género contiene 1.024 casos. La comparación abarca fans, reacciones, puntos y posición de ambos proyectos, incluido el empate. Usa las vistas SQL de la migración en una transacción de ensayo. El recorrido del navegador comprueba cómo se producen esos estados mediante acciones del usuario.

La adjudicación requiere una espera de 48 horas desde el cierre y la resolución de los reclamos. Cuando hay empate en el primer puesto, la última versión de la evaluación de la candidatura elegida debe haber sido completada por el jurado asignado. Dirección registra el fundamento y PostgreSQL impone un solo ganador por edición y género. El ensayo avanza únicamente las fechas de una edición sintética para observar los plazos.
