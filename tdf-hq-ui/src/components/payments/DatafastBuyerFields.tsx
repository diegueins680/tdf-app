import {
  Button,
  Dialog,
  DialogActions,
  DialogContent,
  DialogTitle,
  MenuItem,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import { useCallback, useRef, useState } from 'react';
import type { ReactNode } from 'react';
import type { DatafastBuyerDetails } from '../../api/datafastBuyer';
import { validCedula, validRuc } from './HostedProviderCheckout';

export type { DatafastBuyerDetails };
export type DatafastBuyerDocumentType = DatafastBuyerDetails['documentType'];

export interface DatafastBuyerForm {
  documentType: DatafastBuyerDocumentType;
  document: string;
  middleName: string;
  street: string;
  postcode: string;
}

export type DatafastBuyerErrors = Partial<Record<keyof DatafastBuyerForm, string>>;

export const emptyDatafastBuyerForm = (): DatafastBuyerForm => ({
  documentType: 'cedula',
  document: '',
  middleName: '',
  street: '',
  postcode: '',
});

const digitsOnly = (value: string): string => value.replace(/\D/g, '');
/** Digits to validate and send; a nine-digit cédula gets its dropped leading zero back, as the API does. */
const documentDigits = (form: DatafastBuyerForm): string => {
  const digits = digitsOnly(form.document);
  return form.documentType === 'cedula' && digits.length === 9 ? `0${digits}` : digits;
};
const hasControl = (value: string): boolean => [...value].some((character) => {
  const code = character.charCodeAt(0);
  return code < 32 || code === 127;
});

export const datafastBuyerErrors = (form: DatafastBuyerForm, english = false): DatafastBuyerErrors => {
  const errors: DatafastBuyerErrors = {};
  const document = documentDigits(form);
  if (form.documentType === 'cedula' ? !validCedula(document) : !validRuc(document)) {
    errors.document = form.documentType === 'cedula'
      ? (english ? 'The ID number (cédula) is not valid.' : 'La cédula no es válida.')
      : (english ? 'The RUC is not valid.' : 'El RUC no es válido.');
  }
  const street = form.street.trim();
  if (street.length < 1 || street.length > 100 || hasControl(form.street)) {
    errors.street = english ? 'Enter your address (up to 100 characters).' : 'Ingresa tu dirección (hasta 100 caracteres).';
  }
  const middle = form.middleName.trim();
  if (middle && (middle.length < 2 || middle.length > 50 || hasControl(form.middleName))) {
    errors.middleName = english ? 'Use 2 to 50 characters.' : 'Usa entre 2 y 50 caracteres.';
  }
  const postcode = form.postcode.trim();
  if (postcode && !/^[0-9A-Za-z-]{1,10}$/.test(postcode)) {
    errors.postcode = english ? 'Up to 10 letters or digits.' : 'Hasta 10 letras o números.';
  }
  return errors;
};

/** Wire payload; optional fields are omitted, never sent as null or placeholders. */
export const toDatafastBuyerDetails = (form: DatafastBuyerForm): DatafastBuyerDetails => {
  const middleName = form.middleName.trim();
  const postcode = form.postcode.trim();
  return {
    documentType: form.documentType,
    document: documentDigits(form),
    street: form.street.trim(),
    ...(middleName ? { middleName } : {}),
    ...(postcode ? { postcode } : {}),
    country: 'EC',
  };
};

/** Validates and returns the payload, or the errors to show. */
export const prepareDatafastBuyer = (
  form: DatafastBuyerForm,
  english = false,
): { buyer: DatafastBuyerDetails; errors: null } | { buyer: null; errors: DatafastBuyerErrors } => {
  const errors = datafastBuyerErrors(form, english);
  return Object.keys(errors).length > 0
    ? { buyer: null, errors }
    : { buyer: toDatafastBuyerDetails(form), errors: null };
};

interface DatafastBuyerFieldsProps {
  value: DatafastBuyerForm;
  onChange: (next: DatafastBuyerForm) => void;
  errors?: DatafastBuyerErrors;
  disabled?: boolean;
  english?: boolean;
}

export default function DatafastBuyerFields({
  value,
  onChange,
  errors = {},
  disabled = false,
  english = false,
}: DatafastBuyerFieldsProps) {
  const update = <K extends keyof DatafastBuyerForm>(key: K, next: DatafastBuyerForm[K]) =>
    onChange({ ...value, [key]: next });
  return (
    <Stack component="fieldset" spacing={1} sx={{ border: 0, p: 0, m: 0 }} data-testid="datafast-buyer-fields">
      <Typography component="legend" variant="subtitle2">
        {english ? 'Card payment details (Datafast)' : 'Datos para pagar con tarjeta (Datafast)'}
      </Typography>
      <Typography variant="caption" color="text.secondary">
        {english
          ? 'Datafast requires your ID and address to verify the card payment. TDF does not keep them.'
          : 'Datafast pide tu documento y dirección para verificar el pago con tarjeta. TDF no los guarda.'}
      </Typography>
      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
        <TextField
          select
          size="small"
          required
          label={english ? 'ID type' : 'Tipo de documento'}
          value={value.documentType}
          disabled={disabled}
          onChange={(event) => onChange({
            ...value,
            documentType: event.target.value as DatafastBuyerDocumentType,
            document: '',
          })}
          sx={{ minWidth: { sm: 170 } }}
        >
          <MenuItem value="cedula">Cédula</MenuItem>
          <MenuItem value="ruc">RUC</MenuItem>
        </TextField>
        <TextField
          size="small"
          required
          fullWidth
          label={english ? 'ID number' : 'Número de documento'}
          value={value.document}
          disabled={disabled}
          error={Boolean(errors.document)}
          helperText={errors.document}
          onChange={(event) => update('document',
            digitsOnly(event.target.value).slice(0, value.documentType === 'ruc' ? 13 : 10))}
          inputProps={{ inputMode: 'numeric', autoComplete: 'off' }}
        />
      </Stack>
      <TextField
        size="small"
        required
        fullWidth
        label={english ? 'Address' : 'Dirección'}
        value={value.street}
        disabled={disabled}
        error={Boolean(errors.street)}
        helperText={errors.street}
        onChange={(event) => update('street', event.target.value.slice(0, 100))}
        inputProps={{ autoComplete: 'street-address' }}
      />
      <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
        <TextField
          size="small"
          fullWidth
          label={english ? 'Middle name (optional)' : 'Segundo nombre (opcional)'}
          value={value.middleName}
          disabled={disabled}
          error={Boolean(errors.middleName)}
          helperText={errors.middleName}
          onChange={(event) => update('middleName', event.target.value.slice(0, 50))}
          inputProps={{ autoComplete: 'additional-name' }}
        />
        <TextField
          size="small"
          label={english ? 'Postal code (optional)' : 'Código postal (opcional)'}
          value={value.postcode}
          disabled={disabled}
          error={Boolean(errors.postcode)}
          helperText={errors.postcode}
          onChange={(event) => update('postcode', event.target.value.slice(0, 10))}
          inputProps={{ autoComplete: 'postal-code' }}
          sx={{ minWidth: { sm: 190 } }}
        />
      </Stack>
    </Stack>
  );
}

/**
 * Asks for the Datafast buyer details before a page starts its checkout.
 * Resolves with the validated payload, or null when the buyer cancels.
 */
export function useDatafastBuyerPrompt(english = false): {
  requestBuyer: () => Promise<DatafastBuyerDetails | null>;
  dialog: ReactNode;
} {
  const [open, setOpen] = useState(false);
  const [form, setForm] = useState<DatafastBuyerForm>(emptyDatafastBuyerForm);
  const [errors, setErrors] = useState<DatafastBuyerErrors>({});
  const resolver = useRef<((buyer: DatafastBuyerDetails | null) => void) | null>(null);

  const settle = (buyer: DatafastBuyerDetails | null) => {
    resolver.current?.(buyer);
    resolver.current = null;
    setOpen(false);
  };

  const requestBuyer = useCallback(() => new Promise<DatafastBuyerDetails | null>((resolve) => {
    resolver.current?.(null);
    resolver.current = resolve;
    setErrors({});
    setOpen(true);
  }), []);

  const submit = () => {
    const prepared = prepareDatafastBuyer(form, english);
    if (prepared.errors) {
      setErrors(prepared.errors);
      return;
    }
    settle(prepared.buyer);
  };

  const dialog = (
    <Dialog open={open} onClose={() => settle(null)} maxWidth="xs" fullWidth>
      <DialogTitle>{english ? 'Pay by card with Datafast' : 'Pagar con tarjeta por Datafast'}</DialogTitle>
      <DialogContent>
        <DatafastBuyerFields value={form} onChange={setForm} errors={errors} english={english} />
      </DialogContent>
      <DialogActions>
        <Button color="inherit" onClick={() => settle(null)}>{english ? 'Cancel' : 'Cancelar'}</Button>
        <Button variant="contained" onClick={submit}>{english ? 'Continue' : 'Continuar'}</Button>
      </DialogActions>
    </Dialog>
  );

  return { requestBuyer, dialog };
}
