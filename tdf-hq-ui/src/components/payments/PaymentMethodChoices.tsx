import CheckCircleIcon from '@mui/icons-material/CheckCircle';
import { Box, Button, CircularProgress, Stack, Typography, type ButtonProps } from '@mui/material';
import type { ReactNode } from 'react';

// Read by assistive technology and kept in the text, but not drawn.
const visuallyHidden = {
  border: 0, clip: 'rect(0 0 0 0)', height: 1, margin: -1, overflow: 'hidden',
  padding: 0, position: 'absolute', whiteSpace: 'nowrap', width: 1,
} as const;

/**
 * One payment option. It looks and behaves like a button; `selected` marks the
 * chosen option when choosing only reveals its details below the list.
 * Presentation only: the caller keeps method availability and payment dispatch.
 */
export function PaymentMethodButton({ children, busy = false, selected = false, ...props }: Omit<ButtonProps, 'children' | 'variant'> & {
  children: string;
  busy?: boolean;
  selected?: boolean;
}) {
  const [method, processor] = children.split(' · ');
  return (
    <Button
      // No ripple: on iPhone WebKit the ripple element inserted at touch time made
      // a tap on one option land on the list instead, while a text field was focused.
      disableRipple
      {...props} variant="outlined" aria-label={children} aria-pressed={selected}
      sx={[(theme) => ({
        justifyContent: 'flex-start',
        minHeight: 60,
        minWidth: { sm: 190 },
        px: 2,
        py: 1.25,
        gap: 1,
        textTransform: 'none',
        borderRadius: 2,
        borderWidth: 2,
        borderColor: selected ? theme.palette.primary.main : theme.palette.divider,
        bgcolor: selected ? theme.palette.action.selected : theme.palette.background.paper,
        boxShadow: selected ? 'none' : theme.shadows[1],
        transition: theme.transitions.create(['box-shadow', 'border-color', 'background-color']),
        // Hover feedback only where a pointer hovers: on iPhone Safari a hover
        // style change turns the first tap into a hover and swallows the click.
        '&:hover': { borderWidth: 2, borderColor: selected ? theme.palette.primary.main : theme.palette.divider,
          bgcolor: selected ? theme.palette.action.selected : theme.palette.background.paper },
        '@media (hover: hover)': {
          '&:hover': { borderColor: theme.palette.primary.main, boxShadow: theme.shadows[3] },
        },
        '&.Mui-disabled': { borderWidth: 2, boxShadow: 'none' },
      }),
      ...(Array.isArray(props.sx) ? props.sx : props.sx ? [props.sx] : [])]}>
      {busy
        ? <CircularProgress size={20} color="inherit" />
        : selected && <CheckCircleIcon fontSize="small" color="primary" />}
      <Stack component="span" alignItems="flex-start">
        <Typography component="span" fontWeight={700} color="text.primary">{method}</Typography>
        {processor && (
          <Typography component="span" variant="body2" color="text.secondary" sx={{ textTransform: 'none' }}>
            {/* Shown on a second line; the separator keeps the text "Tarjeta · Placetopay". */}
            <Box component="span" sx={visuallyHidden}> · </Box>{processor}
          </Typography>
        )}
      </Stack>
    </Button>
  );
}

export default function PaymentMethodChoices({ methods, children, english = false }: {
  methods: ReactNode;
  children?: ReactNode;
  english?: boolean;
}) {
  return (
    <Stack spacing={1.5} component="section" aria-label={english ? 'Payment methods' : 'Métodos de pago'}>
      <Typography variant="subtitle2" fontWeight={800}>{english ? 'Choose how to pay' : 'Elige cómo pagar'}</Typography>
      <Stack role="group" aria-label={english ? 'Available payment methods' : 'Métodos de pago disponibles'}
        direction={{ xs: 'column', sm: 'row' }} spacing={1} useFlexGap flexWrap="wrap">
        {methods}
      </Stack>
      {children}
    </Stack>
  );
}
