# Recuperación del pago de una reserva

La unidad de recuperación es la orden identificada por el servidor después de comprobar el token privado. El parámetro de navegación `pago=1` abre el formulario. La selección del comprador y el resultado financiero son operaciones distintas.

## Especificación del menú

Sea D la lista ordenada de métodos ofrecidos por el servidor para la orden. Sea K el catálogo de ocho ejecutores de reservas. Un pedido está abierto si su estado es `awaiting_payment` o `failed`, su vencimiento es estrictamente posterior al instante consultado y la evidencia manual está fuera de `submitted`, `under_review` y `approved`.

Para un pedido abierto, sea C el subconjunto de K que cumple las siguientes condiciones.

| Método | Condición adicional |
|---|---|
| PayPal | Identificador de cliente configurado en el navegador |
| Transferencia bancaria | Sin selección manual previa, o transferencia con evidencia pendiente de envío o rechazada |
| Datafast, tarjeta PlaceToPay, redirección bancaria PlaceToPay, DeUna QR, tarjeta PayPhone, billetera PayPhone | Ninguna en el cálculo del menú |

El resultado M es la subsecuencia de D cuyos elementos pertenecen a C. Para un pedido cerrado M es la lista vacía. Los controles de sesión del proveedor siguen gobernando la ejecución. La lectura del menú describe la disponibilidad en ese instante.

## Demostración

Por inducción sobre la longitud de D, el resultado contiene exactamente los elementos ejecutables de D en su orden original. Para la lista vacía, el filtro devuelve la lista vacía. Al añadir un elemento al final, el filtro conserva el prefijo por hipótesis inductiva. Añade el elemento si y solo si pasa la condición de su fila. La rama por defecto descarta cualquier identificador desconocido. Para pedidos cerrados, la devolución inmediata establece el resultado vacío para toda D. Esto prueba inclusión, completitud respecto del catálogo y preservación del orden para listas de longitud arbitraria, incluso con repeticiones. Como la condición de transferencia solo depende de la presencia del propio método en D y de los datos de la orden, una segunda aplicación con los mismos datos e instante produce el mismo menú.

La acción bancaria tiene tres resultados mutuamente excluyentes. Sin evidencia anterior corresponde seleccionar. Con una transferencia pendiente de referencia o rechazada corresponde enviar. En los demás casos corresponde abstenerse. Las dos primeras ramas son disjuntas porque exigen respectivamente ausencia y presencia de evidencia. Ambas requieren oferta bancaria, estado cobrable y plazo vigente. Una respuesta incierta oculta las acciones bancarias hasta consultar nuevamente la orden. El cliente adopta el estado devuelto por el servidor.

## Verificación reproducible

Desde la raíz, ejecutar `node formal/system/booking-transfer-recovery.mjs` con Node 24. El verificador importa las funciones de producción. Compara la acción bancaria con una relación de estados en 1.000 casos y el menú con su especificación en 18.432 casos. Recorre los 256 subconjuntos del catálogo, los dos estados de configuración de PayPal y clases de equivalencia de estado, plazo y revisión. La verificación de la acción individual incluye la igualdad exacta del plazo, una fecha inválida y métodos manuales distintos de transferencia.

Las pruebas de interfaz ejercitan la navegación desde seguimiento hasta las llamadas de Datafast y PayPal con el identificador y el token originales. La prueba de transferencia recorre selección, envío y revisión. Estas propiedades cubren las decisiones del cliente. La autorización, captura y liquidación del dinero dependen del servidor, del contrato y del proveedor.
