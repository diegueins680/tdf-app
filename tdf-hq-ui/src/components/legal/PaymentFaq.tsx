import { Link, Stack, Typography } from '@mui/material';
import type { ReactNode } from 'react';
import { LegalDisclosure } from './LegalDisclosure';

// Questions from Placetopay's merchant FAQ (EC-INT-A-001), required by the
// WebCheckout certification guide (7.5), filled in with TDF's own details.
// Departures from the template, on purpose:
// - Cost: TDF may add a buyer fee, shown before paying, so the template's
//   "no additional cost" answer is limited to what Placetopay charges.
// - The "green address bar" sentence is left out: browsers no longer show it.
// - No deferred payments (diferido) are offered.
const SUPPORT_EMAIL = 'info@tdfrecords.net';
const SUPPORT_WHATSAPP = 'https://wa.me/593984755301';
const PLACETOPAY_AFTER_SALES = 'servicioposventa@placetopay.ec';

const mail = (address: string) => <Link href={`mailto:${address}`}>{address}</Link>;
const whatsapp = (
  <Link href={SUPPORT_WHATSAPP} target="_blank" rel="noopener noreferrer">WhatsApp +593 98 475 5301</Link>
);

const questions: { id: string; question: string; answer: ReactNode }[] = [
  {
    id: 'que-es-placetopay',
    question: '¿Qué es Placetopay?',
    answer: (
      <Typography>
        Placetopay es la plataforma de pagos electrónicos que usa TDF Records para procesar en línea las
        transacciones generadas en su tienda virtual con las formas de pago habilitadas para tal fin.
      </Typography>
    ),
  },
  {
    id: 'como-puedo-pagar',
    question: '¿Cómo puedo pagar?',
    answer: (
      <Typography>
        En la tienda virtual de TDF Records puedes pagar con los medios habilitados para cada compra. A
        través de Placetopay aceptamos tarjetas Visa, Mastercard, American Express, Diners Club y Discover,
        en pago corriente. Los medios disponibles para tu compra se muestran antes de pagar.
      </Typography>
    ),
  },
  {
    id: 'es-seguro',
    question: '¿Es seguro ingresar mis datos bancarios en este sitio web?',
    answer: (
      <>
        <Typography>
          Para proteger tus datos, TDF Records delega en Placetopay la captura de la información sensible:
          TDF no pide ni guarda números de tarjeta ni códigos de seguridad. La plataforma de pagos de
          Placetopay cumple con los estándares de la norma internacional PCI DSS de seguridad en
          transacciones con tarjeta y cifra todas las comunicaciones con certificado de seguridad SSL.
        </Typography>
        <Typography>
          Placetopay también cuenta con el monitoreo constante de McAfee Secure y la firma de mensajes
          electrónicos con Certicámara. Placetopay es una marca de la empresa colombiana EGM Ingeniería Sin
          Fronteras S.A.S.
        </Typography>
      </>
    ),
  },
  {
    id: 'cualquier-dia',
    question: '¿Puedo realizar el pago cualquier día y a cualquier hora?',
    answer: (
      <Typography>
        Sí, en TDF Records puedes realizar tus compras en línea los 7 días de la semana, las 24 horas del día.
      </Typography>
    ),
  },
  {
    id: 'cambiar-forma-de-pago',
    question: '¿Puedo cambiar la forma de pago?',
    answer: (
      <Typography>
        Si aún no has finalizado tu pago, puedes volver al paso inicial y elegir la forma de pago que
        prefieras. Una vez finalizada la compra no es posible cambiar la forma de pago.
      </Typography>
    ),
  },
  {
    id: 'costo',
    question: '¿Pagar electrónicamente tiene algún valor para mí como comprador?',
    answer: (
      <Typography>
        Placetopay no cobra ningún valor adicional al comprador por los pagos electrónicos. Si tu compra en
        TDF Records incluye una tarifa de servicio, se muestra en el detalle del total antes de que pagues.
      </Typography>
    ),
  },
  {
    id: 'transaccion-no-concluyo',
    question: '¿Qué debo hacer si mi transacción no concluyó?',
    answer: (
      <>
        <Typography>
          Primero revisa si llegó un correo de confirmación del pago a la dirección que indicaste al pagar.
          Si no lo recibiste, escríbenos a {mail(SUPPORT_EMAIL)} para confirmar el estado de la transacción.
        </Typography>
        <Typography>
          Si tu transacción fue declinada, verifica que los datos de la tarjeta sean válidos, que esté
          habilitada para compras no presenciales y que tengas cupo o saldo disponible. Si continúa la
          declinación, comunícate con TDF Records. En última instancia, puedes enviar tu solicitud a{' '}
          {mail(PLACETOPAY_AFTER_SALES)}.
        </Typography>
      </>
    ),
  },
  {
    id: 'comprobante',
    question: '¿Qué debo hacer si no recibí el comprobante de pago?',
    answer: (
      <Typography>
        Por cada transacción aprobada a través de Placetopay recibirás un comprobante del pago, con la
        referencia de compra, en el correo electrónico que indicaste al pagar. Si no lo recibes, contáctanos
        por {whatsapp} o al correo {mail(SUPPORT_EMAIL)} para solicitar el reenvío del comprobante a la misma
        dirección registrada al pagar. En última instancia, puedes enviar tu solicitud a{' '}
        {mail(PLACETOPAY_AFTER_SALES)}.
      </Typography>
    ),
  },
  {
    id: 'no-llego-lo-que-compre',
    question: 'No me llegó lo que compré, ¿qué hago?',
    answer: (
      <Typography>
        Verifica en tu estado de cuenta que la transacción fue exitosa. Las entradas y demás compras
        digitales se emiten cuando el pago queda confirmado y las encuentras en la página de tu orden. Si el
        pago aparece aprobado y no ves tu compra, escríbenos a {mail(SUPPORT_EMAIL)} o por {whatsapp}.
      </Typography>
    ),
  },
];

export function PaymentFaq({ expandedId }: { expandedId?: string }) {
  return (
    <Stack spacing={1.5} component="section" aria-labelledby="preguntas-frecuentes-title">
      <Typography id="preguntas-frecuentes-title" variant="h5" component="h2" fontWeight={800}>
        Preguntas frecuentes sobre pagos electrónicos
      </Typography>
      <Typography color="text.secondary">
        Los pagos con tarjeta en TDF Records se procesan a través de Placetopay (Evertec).
      </Typography>
      {questions.map(({ id, question, answer }) => (
        <LegalDisclosure key={id} id={`faq-${id}`} headingLevel={3} title={question}
          defaultExpanded={expandedId === id}>
          {answer}
        </LegalDisclosure>
      ))}
    </Stack>
  );
}
