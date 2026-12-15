import MarkdownText from '../components/MarkdownText';
import { Card, CardContent, Link, Stack, Typography } from '@mui/material';
import { Link as RouterLink } from 'react-router-dom';
import { useLocalePreferences } from '../contexts/LocalePreferencesContext';
import { useDocumentTitle } from '../hooks/useDocumentTitle';

type ReputationRightsView = 'privacy' | 'appeal' | 'calculation';

const privacyEmail = 'privacidad@tdfrecords.net';

function mailto(subject: string) {
  return `mailto:${privacyEmail}?subject=${encodeURIComponent(subject)}`;
}

export default function PublicReputationRightsPage({ view = 'privacy' }: { view?: ReputationRightsView }) {
  const { locale } = useLocalePreferences();
  const english = locale.toLowerCase().startsWith('en');
  const copy = english ? {
    privacyTitle: 'Privacy and reputation',
    privacyBody: 'Request access, export, correction, or deletion of your reputation data. Individual positions and evaluator identities are not public.',
    withdrawal: 'Withdraw consent',
    withdrawalBody: 'During the pilot, send a withdrawal request for participation, public visibility, rankings, or reminders. We stop the selected processing before any new public reading or reminder.',
    appealTitle: 'Reputation review requests',
    appealBody: 'Ask for a review of a signal, category, badge, or aggregated result. We do not reveal other evaluators’ identities.',
    appealAction: 'Request a reputation review',
    calculationTitle: 'How contextual reputation is calculated',
    calculationBody: 'Version public-bayes-roc-v1 starts each category/context estimate at 50 with Bayesian strength 8, applies a 365-day half-life, caps one evaluator at 25%, and provisionally excludes disputed signals. Public results remain in progress until three verified signals; then they show low, moderate, or high confidence. The current overall score is the verified-signal-count-weighted average of category estimates. Comparable ordinal rankings use a Bayesian Bradley–Terry model with ties and are never converted directly to stars. Personal category priorities create a private compatibility score and never change another person’s public reputation.',
    calculationMore: 'Read the technical calculation and safeguards',
    contact: 'For a request, contact ',
    contactSuffix: '. Include your account email, request type, and relevant context. We will not disclose third-party data.',
    privacyAction: 'Request privacy help',
    appealSubject: 'Contextual reputation — review request',
    withdrawalSubject: 'Contextual reputation — withdraw consent',
  } : {
    privacyTitle: 'Privacidad y reputación',
    privacyBody: 'Solicita acceso, exportación, corrección o eliminación de tus datos de reputación. Las posiciones individuales y la identidad de evaluadores no son públicas.',
    withdrawal: 'Retirar consentimiento',
    withdrawalBody: 'Durante el piloto, solicita retirar por separado tu participación, visibilidad pública, rankings o recordatorios. Detenemos el tratamiento seleccionado antes de una nueva lectura pública o recordatorio.',
    appealTitle: 'Solicitudes de revisión de reputación',
    appealBody: 'Solicita una revisión de una señal, categoría, insignia o resultado agregado. No revelamos la identidad de otros evaluadores.',
    appealAction: 'Solicitar revisión de reputación',
    calculationTitle: 'Cómo se calcula la reputación contextual',
    calculationBody: 'La versión public-bayes-roc-v1 inicia cada estimación por categoría y contexto en 50 con fuerza bayesiana 8, aplica semivida de 365 días, limita a un evaluador al 25% y excluye provisionalmente señales disputadas. Los resultados públicos permanecen en formación hasta tres señales verificadas; después muestran confianza baja, moderada o alta. La puntuación global actual es el promedio de las estimaciones por categoría ponderado por cantidad de señales verificadas. Los rankings ordinales comparables usan un modelo Bradley–Terry bayesiano con empates y nunca se convierten directamente en estrellas. Las prioridades personales crean una puntuación privada de compatibilidad y nunca cambian la reputación pública de otra persona.',
    calculationMore: 'Leer el cálculo técnico y las salvaguardas',
    contact: 'Para iniciar una solicitud, escribe a ',
    contactSuffix: '. Incluye el correo de tu cuenta, el tipo de solicitud y el contexto. No expondremos datos de terceros.',
    privacyAction: 'Solicitar ayuda de privacidad',
    appealSubject: 'Reputación contextual — solicitud de revisión',
    withdrawalSubject: 'Reputación contextual — retirar consentimiento',
  };

  const title = view === 'appeal' ? copy.appealTitle : view === 'calculation' ? copy.calculationTitle : copy.privacyTitle;
  const body = view === 'appeal' ? copy.appealBody : view === 'calculation' ? copy.calculationBody : copy.privacyBody;
  useDocumentTitle(title);

  return (
    <Stack spacing={3} sx={{ maxWidth: 760, mx: 'auto', py: 4 }} lang={english ? 'en' : 'es'}>
      <Typography component="h1" variant="h3" fontWeight={800}>{title}</Typography>
      <MarkdownText color="text.secondary">{body}</MarkdownText>
      <Card><CardContent><Stack spacing={2}>
        {view === 'privacy' && <>
          <Typography id="retirar-consentimientos" component="h2" variant="h6">{copy.withdrawal}</Typography>
          <Typography>{copy.withdrawalBody}</Typography>
          <Link component={RouterLink} to="/reputation/consents">{copy.withdrawal}</Link>
        </>}
        {view === 'appeal' && <Link href={mailto(copy.appealSubject)}>{copy.appealAction}</Link>}
        {view === 'calculation' && <Link component={RouterLink} to="/privacidad">{copy.privacyAction}</Link>}
        {view !== 'calculation' && <Link component={RouterLink} to="/reputacion/como-se-calcula">{copy.calculationMore}</Link>}
        <Typography>{copy.contact}<Link href={`mailto:${privacyEmail}`}>{privacyEmail}</Link>{copy.contactSuffix}</Typography>
      </Stack></CardContent></Card>
    </Stack>
  );
}
