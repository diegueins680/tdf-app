import { useEffect, useRef } from 'react';
import { Alert, Box, Button, Stack, Typography } from '@mui/material';
import LockOutlinedIcon from '@mui/icons-material/LockOutlined';
import { Link as RouterLink } from 'react-router-dom';
import {
  accessRequestPath,
  featureLabel,
  type FeatureAccessDecision,
} from '../utils/featureRegistry';
import appI18n from '../i18n';
import { missingAccessLabel } from '../utils/accessLabels';

interface ForbiddenPageProps {
  decision: FeatureAccessDecision;
}

export default function ForbiddenPage({ decision }: ForbiddenPageProps) {
  const headingRef = useRef<HTMLHeadingElement | null>(null);
  const canNameFeature = decision.feature.safeLockedDisclosure;
  const canRequest = decision.state === 'locked' && decision.feature.accessRequestEligible;
  const locale = appI18n.resolvedLanguage ?? appI18n.language ?? 'es';
  const missingModule = decision.missingModules[0];
  const missingRole = decision.missingRoles[0];
  const missingName = missingAccessLabel(missingModule, missingRole);
  const howToGetIt = canRequest
    ? 'Puedes pedirlo con el botón de abajo.'
    : 'Puedes pedirlo a administración.';
  const missingExplanation = missingRole === 'strict-admin' && !missingModule
    ? 'Esta sección solo está disponible para la cuenta principal de administración.'
    : missingName
      ? `No tienes acceso a ${missingName}. ${howToGetIt}`
      : `Tu cuenta no tiene acceso a esta sección. ${howToGetIt}`;

  useEffect(() => {
    headingRef.current?.focus();
  }, []);

  return (
    <Box sx={{ minHeight: '55vh', display: 'grid', placeItems: 'center', px: 2 }}>
      <Stack spacing={2.5} alignItems="center" textAlign="center" maxWidth={560}>
        <LockOutlinedIcon aria-hidden="true" sx={{ fontSize: 56, color: 'warning.main' }} />
        <Typography variant="overline" color="text.secondary">Acceso restringido</Typography>
        <Typography ref={headingRef} tabIndex={-1} variant="h4" component="h1" fontWeight={700}>
          No tienes permiso para abrir esta sección
        </Typography>
        {canNameFeature ? (
          <Typography variant="body1" color="text.secondary">
            {featureLabel(decision.feature, locale)} no está incluido en tu cuenta por ahora.
          </Typography>
        ) : null}
        <Alert severity="warning" role="status" sx={{ width: '100%', textAlign: 'left' }}>
          {missingExplanation} No se mostró ningún dato protegido.
        </Alert>
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1.5} sx={{ width: { xs: '100%', sm: 'auto' } }}>
          {canRequest ? (
            <Button
              variant="contained"
              component={RouterLink}
              to={accessRequestPath(decision.feature, 'view')}
              sx={{ minHeight: 44 }}
            >
              Solicitar acceso
            </Button>
          ) : null}
          <Button variant="outlined" component={RouterLink} to="/inicio" sx={{ minHeight: 44 }}>
            Volver al inicio
          </Button>
        </Stack>
      </Stack>
    </Box>
  );
}
