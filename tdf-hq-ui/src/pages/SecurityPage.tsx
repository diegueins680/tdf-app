import { Box, Card, CardContent, Divider, Link, MenuItem, MenuList, Stack, Typography } from '@mui/material';
import { Link as RouterLink, useLocation } from 'react-router-dom';
import { LegalDisclosure } from '../components/legal/LegalDisclosure';
import { PaymentFaq } from '../components/legal/PaymentFaq';
import { useDocumentTitle } from '../hooks/useDocumentTitle';

export default function SecurityPage() {
  useDocumentTitle('Seguridad y privacidad');
  const { hash } = useLocation();
  return (
    <Stack spacing={3}>
      <Stack spacing={0.5}>
        <Typography variant="overline" color="text.secondary">
          Seguridad y privacidad
        </Typography>
        <Typography variant="h4" fontWeight={800}>
          Protección de datos y términos de uso
        </Typography>
        <Typography color="text.secondary">
          Resumen de cómo manejamos la información, los derechos de los usuarios y los canales para
          reportar incidentes o solicitar eliminación de datos.
        </Typography>
      </Stack>

      <Card>
        <CardContent>
          <Typography variant="h6" id="reputation-rights-menu">Derechos y reputación</Typography>
          <MenuList aria-labelledby="reputation-rights-menu">
            <MenuItem component={RouterLink} to="/privacidad">Privacidad de reputación</MenuItem>
            <MenuItem component={RouterLink} to="/apelaciones">Apelaciones de reputación</MenuItem>
            <MenuItem component={RouterLink} to="/reputacion/como-se-calcula">Cómo se calcula la reputación</MenuItem>
          </MenuList>
        </CardContent>
      </Card>

      <Stack spacing={1.5}>
        <Box id="privacidad" sx={{ scrollMarginTop: 80 }}>
          <LegalDisclosure id="security-privacy-policy" headingLevel={2} title="Política de Privacidad" defaultExpanded={hash === '#privacidad'}>
            <Typography>
              Recopilamos datos de contacto, actividad de agenda y contenido necesario para operar TDF HQ.
              No vendemos datos a terceros. Solo compartimos información con proveedores esenciales
              (infraestructura, correo, pagos) bajo acuerdos de confidencialidad.
            </Typography>
            <Typography>
              Puedes solicitar acceso, rectificación o eliminación de tus datos escribiendo a{' '}
              <Link href="mailto:seguridad@tdfrecords.net">seguridad@tdfrecords.net</Link>. Para tokens de
              integraciones (Google, etc.) solo almacenamos lo mínimo para proveer la funcionalidad y puedes
              revocar acceso en cualquier momento.
            </Typography>
            <Typography>
              Cuando pagas con tarjeta a través de Datafast, el procesador de tarjetas exige tu número de
              cédula o RUC y una dirección de facturación. Los enviamos solo a Datafast para autorizar ese
              pago; TDF no los guarda en tu cuenta ni en el pedido.
            </Typography>
          </LegalDisclosure>
        </Box>
        <Box id="terminos" sx={{ scrollMarginTop: 80 }}>
          <LegalDisclosure id="security-terms-of-service" headingLevel={2} title="Términos del Servicio" defaultExpanded={hash === '#terminos'}>
            <Typography>
              El uso de TDF HQ está limitado a personal autorizado de TDF Records y clientes invitados.
              Está prohibido el uso malicioso, el acceso no autorizado y el intento de extraer datos fuera
              de las funcionalidades previstas.
            </Typography>
            <Typography>
              Nos reservamos el derecho de suspender cuentas por abuso, incumplimiento de estos términos o
              riesgo de seguridad. Las integraciones de terceros (ej. Google Calendar) se rigen también por
              sus propios términos.
            </Typography>
          </LegalDisclosure>
        </Box>
      </Stack>

      <Box id="preguntas-frecuentes" sx={{ scrollMarginTop: 80 }}>
        <PaymentFaq expandedId={hash.startsWith('#preguntas-frecuentes-') ? hash.slice('#preguntas-frecuentes-'.length) : undefined} />
      </Box>

      <Card>
        <CardContent>
          <Stack spacing={2}>
            <Typography variant="h6" fontWeight={700}>
              Contacto y reportes
            </Typography>
            <Typography>
              Para reportar vulnerabilidades o incidentes de seguridad:{' '}
              <Link href="mailto:seguridad@tdfrecords.net">seguridad@tdfrecords.net</Link>.
            </Typography>
            <Typography>
              Para solicitudes de datos personales (acceso, rectificación, eliminación):{' '}
              <Link href="mailto:privacidad@tdfrecords.net">privacidad@tdfrecords.net</Link>.
            </Typography>
            <Divider />
            <Box>
              <Typography variant="subtitle2" color="text.secondary">
                Última actualización:
              </Typography>
              <Typography>17 de diciembre de 2026</Typography>
            </Box>
          </Stack>
        </CardContent>
      </Card>
    </Stack>
  );
}
