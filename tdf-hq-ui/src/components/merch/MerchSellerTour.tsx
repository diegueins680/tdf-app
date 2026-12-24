import { useState } from 'react';
import { Box, Button, Chip, Collapse, LinearProgress, Paper, Stack, Typography } from '@mui/material';
import CheckCircleIcon from '@mui/icons-material/CheckCircle';
import RadioButtonUncheckedIcon from '@mui/icons-material/RadioButtonUnchecked';
import { nextMerchTourStep, type MerchTourStep, type MerchTourTarget } from './sellerTourSteps';

const HIDDEN_KEY = 'tdf-merch-seller-tour-hidden';

const readHidden = () => {
  try {
    return window.localStorage.getItem(HIDDEN_KEY) === '1';
  } catch {
    return false;
  }
};

const writeHidden = (hidden: boolean) => {
  try {
    if (hidden) window.localStorage.setItem(HIDDEN_KEY, '1');
    else window.localStorage.removeItem(HIDDEN_KEY);
  } catch {
    // Private browsing: the guide simply shows again next time.
  }
};

interface Props {
  steps: readonly MerchTourStep[];
  language: 'es' | 'en';
  onNavigate: (target: Exclude<MerchTourTarget, { kind: 'link' }>) => void;
}

/**
 * First-arrival guide for a store owner. It can be hidden and reopened; hiding
 * is remembered on this device only, while progress always comes from the
 * server, so nothing is lost by hiding it.
 */
export default function MerchSellerTour({ steps, language, onNavigate }: Props) {
  const [hidden, setHidden] = useState(readHidden);
  const next = nextMerchTourStep(steps);
  const [openId, setOpenId] = useState<string | undefined>(next?.id);
  const required = steps.filter((step) => !step.optional);
  const completed = required.filter((step) => step.done).length;
  const text = language === 'en'
    ? { title: 'Set up your store', show: 'Show the setup guide', hide: 'Hide guide', done: 'Done', progress: `${completed} of ${required.length} steps done`, finished: 'Everything is set up. You can reopen this guide whenever you need it.' }
    : { title: 'Arma tu tienda', show: 'Ver la guía para armar tu tienda', hide: 'Ocultar guía', done: 'Listo', progress: `${completed} de ${required.length} pasos listos`, finished: 'Todo está listo. Puedes volver a abrir esta guía cuando la necesites.' };

  const toggle = (value: boolean) => { writeHidden(value); setHidden(value); };

  if (hidden) {
    return <Box><Button size="small" onClick={() => toggle(false)}>{text.show} · {text.progress}</Button></Box>;
  }

  return (
    <Paper component="section" aria-label={text.title} variant="outlined" sx={{ p: { xs: 2, md: 3 }, borderRadius: 3 }}>
      <Stack spacing={2}>
        <Stack direction="row" justifyContent="space-between" alignItems="flex-start" spacing={1}>
          <Box>
            <Typography component="h2" variant="h5" fontWeight={800}>{text.title}</Typography>
            <Typography variant="body2" color="text.secondary">{text.progress}</Typography>
          </Box>
          <Button size="small" onClick={() => toggle(true)}>{text.hide}</Button>
        </Stack>
        <LinearProgress variant="determinate" value={(completed / Math.max(1, required.length)) * 100} aria-label={text.progress} />
        {!next && <Typography>{text.finished}</Typography>}
        <Stack component="ol" spacing={1} sx={{ listStyle: 'none', p: 0, m: 0 }}>
          {steps.map((step, index) => {
            const open = openId === step.id;
            return (
              <Box component="li" key={step.id}>
                <Button
                  fullWidth
                  onClick={() => setOpenId(open ? undefined : step.id)}
                  aria-expanded={open}
                  aria-current={next?.id === step.id ? 'step' : undefined}
                  startIcon={step.done ? <CheckCircleIcon color="success" /> : <RadioButtonUncheckedIcon />}
                  sx={{ justifyContent: 'flex-start', textAlign: 'left', minHeight: 44, textTransform: 'none', fontWeight: next?.id === step.id ? 800 : 500 }}
                >
                  {index + 1}. {step.title}
                  {step.done && <Chip size="small" label={text.done} sx={{ ml: 1 }} />}
                </Button>
                <Collapse in={open} unmountOnExit>
                  <Stack spacing={1.5} sx={{ pl: { xs: 1, sm: 5 }, pr: 1, pb: 1.5 }}>
                    <Typography>{step.body}</Typography>
                    {step.target.kind === 'link'
                      ? <Button component="a" href={step.target.to} variant={step.done ? 'outlined' : 'contained'} sx={{ alignSelf: 'flex-start', minHeight: 44 }}>{step.action}</Button>
                      : <Button onClick={() => onNavigate(step.target as Exclude<MerchTourTarget, { kind: 'link' }>)} variant={step.done ? 'outlined' : 'contained'} sx={{ alignSelf: 'flex-start', minHeight: 44 }}>{step.action}</Button>}
                  </Stack>
                </Collapse>
              </Box>
            );
          })}
        </Stack>
      </Stack>
    </Paper>
  );
}
