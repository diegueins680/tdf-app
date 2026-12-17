import { useState } from 'react';
import { Alert, Box, Button, Card, CardContent, Container, Grid, MenuItem, Stack, TextField, Typography } from '@mui/material';
import { Link as RouterLink, useSearchParams } from 'react-router-dom';
import { useMetaTags } from '../hooks/useMetaTags';

const CONTACT_EMAIL = 'info@tdfrecords.net';
const copy = {
  es: {
    title: 'Software que hace funcionar tu negocio',
    intro: 'Centraliza clientes, reservas, pagos y tareas. Diseñamos sistemas a medida e integramos las herramientas que tu empresa ya utiliza.',
    offers: [
      ['Automatización empresarial', 'Integración de herramientas, flujos comerciales y tareas repetitivas.', 'USD 750–2.000'],
      ['Sistema de gestión empresarial', 'CRM, reservas, portales, permisos y reportes adaptados a tu operación.', 'USD 3.500–8.000'],
      ['Plataforma digital a medida', 'Aplicaciones web y móviles, integraciones y arquitectura según el alcance acordado.', 'Desde USD 10.000'],
    ],
    priceNote: 'Rangos orientativos de implementación, no cotizaciones vinculantes. Impuestos, servicios externos y soporte se detallan en la propuesta. No hay cobro ni contratación automática.',
    industries: 'Para negocios de eventos, turismo, educación, música y servicios profesionales.',
    evidence: 'Conoce la plataforma que desarrollamos para nuestras propias operaciones. Las funciones de cada proyecto se acuerdan y validan por separado.',
    demo: 'Explorar TDF',
    processTitle: 'Cómo trabajamos',
    steps: ['Entendemos tu operación y el problema prioritario.', 'Acordamos alcance, presupuesto y criterios de aceptación.', 'Implementamos, probamos y entregamos por etapas.'],
    formTitle: 'Solicita una consulta inicial',
    company: 'Empresa', name: 'Nombre de contacto', email: 'Correo de contacto', need: 'Servicio de interés', details: '¿Qué proceso quieres mejorar?',
    other: 'Necesito asesoría', send: 'Preparar correo de consulta',
    note: 'Se abrirá tu aplicación de correo con un borrador. Tú decides si lo envías; esta página no registra ni confirma una solicitud. No incluyas contraseñas, datos de clientes ni otra información confidencial.',
    fallback: 'También puedes escribir directamente a',
  },
  en: {
    title: 'Software that runs your business',
    intro: 'Bring customers, bookings, payments and tasks together. We design custom systems and integrate the tools your company already uses.',
    offers: [
      ['Business automation', 'Integrations, sales workflows and repetitive tasks.', 'USD 750–2,000'],
      ['Business management system', 'CRM, bookings, portals, permissions and reporting tailored to your operation.', 'USD 3,500–8,000'],
      ['Custom digital platform', 'Web and mobile applications, integrations and architecture within an agreed scope.', 'From USD 10,000'],
    ],
    priceNote: 'Indicative implementation ranges, not binding quotes. Taxes, third-party services and support are specified in the proposal. No automatic payment or contract.',
    industries: 'For events, tourism, education, music and professional services businesses.',
    evidence: 'Explore the platform we built for our own operations. Each project’s features are agreed and validated separately.',
    demo: 'Explore TDF',
    processTitle: 'How we work',
    steps: ['Understand your operation and its priority problem.', 'Agree on scope, budget and acceptance criteria.', 'Implement, test and deliver in stages.'],
    formTitle: 'Request an initial consultation',
    company: 'Company', name: 'Contact name', email: 'Contact email', need: 'Service of interest', details: 'What process would you like to improve?',
    other: 'I need advice', send: 'Prepare consultation email',
    note: 'Your email application will open a draft. You decide whether to send it; this page does not record or confirm a request. Do not include passwords, customer data or other confidential information.',
    fallback: 'You can also write directly to',
  },
} as const;

export function buildConsultationEmail(fields: { company: string; name: string; email: string; service: string; details: string }) {
  const body = ['Source: TDF Technologies /tecnologia', 'Company: ' + fields.company.trim(), 'Contact: ' + fields.name.trim(), 'Email: ' + fields.email.trim(), 'Service: ' + fields.service, '', fields.details.trim()].join('\r\n');
  return 'mailto:' + CONTACT_EMAIL + '?subject=' + encodeURIComponent('TDF Technologies | Consultation') + '&body=' + encodeURIComponent(body);
}

export default function TechnologiesPage() {
  const [params, setParams] = useSearchParams();
  const locale = params.get('lang') === 'en' ? 'en' : 'es';
  const text = copy[locale];
  const [company, setCompany] = useState('');
  const [name, setName] = useState('');
  const [email, setEmail] = useState('');
  const [service, setService] = useState('advice');
  const [details, setDetails] = useState('');
  const valid = Boolean(company.trim() && name.trim() && /^[^\s@]+@[^\s@]+\.[^\s@]+$/.test(email.trim()) && details.trim());
  const serviceNames: Record<string, string> = { automation: 'Business automation', management: 'Business management system', platform: 'Custom digital platform', advice: 'Advice' };
  const href = buildConsultationEmail({ company, name, email, service: serviceNames[service] ?? 'Advice', details });
  useMetaTags({ title: 'TDF Technologies', description: text.intro });

  return (
    <Container component="section" maxWidth="lg" lang={locale} sx={{ py: { xs: 4, md: 8 } }}>
      <Stack spacing={5}>
        <Stack spacing={2} alignItems="flex-start">
          <Stack direction="row" spacing={1} aria-label="Language">
            {(['es', 'en'] as const).map((lang) => (
              <Button key={lang} aria-pressed={locale === lang} variant={locale === lang ? 'contained' : 'outlined'} onClick={() => {
                const next = new URLSearchParams(params);
                next.set('lang', lang);
                setParams(next, { replace: true });
              }}>{lang.toUpperCase()}</Button>
            ))}
          </Stack>
          <Typography color="primary" fontWeight={800}>TDF Technologies</Typography>
          <Typography component="h1" variant="h2" fontWeight={900}>{text.title}</Typography>
          <Typography variant="h6" color="text.secondary">{text.intro}</Typography>
          <Button href="#consulta" variant="contained" size="large">{text.formTitle}</Button>
        </Stack>
        <Grid container spacing={2}>
          {text.offers.map(([title, description, price]) => (
            <Grid item xs={12} md={4} key={title}>
              <Card variant="outlined" sx={{ height: '100%' }}>
                <CardContent><Stack spacing={2}>
                  <Typography component="h2" variant="h5" fontWeight={800}>{title}</Typography>
                  <Typography variant="h6" color="primary">{price}</Typography>
                  <Typography>{description}</Typography>
                </Stack></CardContent>
              </Card>
            </Grid>
          ))}
        </Grid>
        <Alert severity="info">{text.priceNote}</Alert>
        <Stack spacing={1}>
          <Typography variant="h6">{text.industries}</Typography>
          <Typography>{text.evidence}</Typography>
          <Box><Button component={RouterLink} to="/tdf" variant="outlined">{text.demo}</Button></Box>
        </Stack>
        <Box>
          <Typography component="h2" variant="h4" fontWeight={800}>{text.processTitle}</Typography>
          <Box component="ol" sx={{ pl: 3 }}>{text.steps.map(step => <Typography component="li" key={step} sx={{ mb: 1 }}>{step}</Typography>)}</Box>
        </Box>
        <Card id="consulta" variant="outlined">
          <CardContent sx={{ p: { xs: 2, md: 4 } }}>
            <Stack spacing={2}>
              <Typography component="h2" variant="h4" fontWeight={800}>{text.formTitle}</Typography>
              <TextField required label={text.company} value={company} onChange={e => setCompany(e.target.value)} inputProps={{ maxLength: 120 }} />
              <TextField required label={text.name} value={name} onChange={e => setName(e.target.value)} inputProps={{ maxLength: 120 }} />
              <TextField required type="email" label={text.email} value={email} onChange={e => setEmail(e.target.value)} inputProps={{ maxLength: 254 }} />
              <TextField select label={text.need} value={service} onChange={e => setService(e.target.value)}>
                {['automation', 'management', 'platform'].map((value, i) => <MenuItem key={value} value={value}>{text.offers[i]?.[0]}</MenuItem>)}
                <MenuItem value="advice">{text.other}</MenuItem>
              </TextField>
              <TextField required multiline minRows={3} label={text.details} value={details} onChange={e => setDetails(e.target.value)} inputProps={{ maxLength: 600 }} />
              <Typography variant="body2" color="text.secondary">{text.note}</Typography>
              {valid ? <Button variant="contained" href={href}>{text.send}</Button> : <Button variant="contained" disabled>{text.send}</Button>}
              <Typography variant="body2">{text.fallback} <a href={'mailto:' + CONTACT_EMAIL}>{CONTACT_EMAIL}</a>.</Typography>
            </Stack>
          </CardContent>
        </Card>
      </Stack>
    </Container>
  );
}
