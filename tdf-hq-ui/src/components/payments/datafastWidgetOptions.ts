// Datafast (OPPWA COPYandPAY) widget options shared by every page that mounts
// the Dataweb card form. The widget accepts an empty cardholder name and the
// gateway then rejects the payment (100.100.400), so the holder is checked
// before submission, as Datafast's certification script requires.
//
// Datafast also requires every card payment to state its credit type and
// number of installments. TDF sells in regular credit only, so the form always
// carries SHOPPER_TIPOCREDITO 00 and zero installments; the widget posts any
// named field inside its card form along with the card data.

/** The widget's own locale codes; TDF pages pass Spanish unless the viewer reads English. */
export type DatafastWidgetLocale = Parameters<typeof holderCopy>[0];

function holderCopy(locale: 'es' | 'en') {
  return locale === 'en'
    ? { message: 'Enter the cardholder name', label: 'Name (as on the card)' }
    : { message: 'Ingrese el nombre del titular de la tarjeta', label: 'Nombre (igual que en la tarjeta)' };
}

const HOLDER_ERROR_CLASS = 'wpwl-hint-cardHolderError';

/**
 * Returns false (blocking submission) when the cardholder field is missing or
 * blank, and shows an inline hint next to it. Runs inside the widget's form.
 */
export const validateDatafastCardHolder = (
  root: ParentNode,
  locale: DatafastWidgetLocale,
): boolean => {
  root.querySelectorAll(`.${HOLDER_ERROR_CLASS}`).forEach((node) => node.remove());
  const holder = root.querySelector<HTMLInputElement>('.wpwl-control-cardHolder');
  if (holder && holder.value.trim() !== '') {
    holder.classList.remove('wpwl-has-error');
    holder.removeAttribute('aria-invalid');
    return true;
  }
  if (holder) {
    holder.classList.add('wpwl-has-error');
    holder.setAttribute('aria-invalid', 'true');
    const hint = holder.ownerDocument.createElement('div');
    hint.className = `wpwl-hint ${HOLDER_ERROR_CLASS}`;
    hint.setAttribute('role', 'alert');
    hint.textContent = holderCopy(locale).message;
    holder.insertAdjacentElement('afterend', hint);
    holder.focus();
  }
  // The widget disables its pay button on submit; re-enable it so the buyer
  // can retry after typing the name.
  const pay = root.querySelector<HTMLButtonElement>('.wpwl-button-pay');
  if (pay) {
    pay.classList.remove('wpwl-button-pay-disabled');
    pay.disabled = false;
  }
  return false;
};

/** Regular credit ("corriente"): Datafast credit type 00 with no installments. */
export const DATAFAST_REGULAR_CREDIT_FIELDS: readonly (readonly [string, string])[] = [
  ['customParameters[SHOPPER_TIPOCREDITO]', '00'],
  ['recurring.numberOfInstallments', '0'],
];

/**
 * Adds the regular-credit fields to every mounted card form, once. Returns
 * false when no card form is mounted, so a payment never leaves without them.
 */
export const ensureDatafastRegularCredit = (root: ParentNode): boolean => {
  const forms = root.querySelectorAll<HTMLFormElement>('form.wpwl-form-card');
  forms.forEach((form) => {
    DATAFAST_REGULAR_CREDIT_FIELDS.forEach(([name, value]) => {
      const existing = Array.from(form.querySelectorAll<HTMLInputElement>('input[type="hidden"]')).find(
        (input) => input.name === name,
      );
      const input = existing ?? form.ownerDocument.createElement('input');
      input.type = 'hidden';
      input.name = name;
      input.value = value;
      if (!existing) form.appendChild(input);
    });
  });
  return forms.length > 0;
};

/** Datafast's certification mark; its go-live checklist requires it above the pay button. */
export const DATAFAST_CERTIFICATION_IMAGE_URL = 'https://www.datafast.com.ec/images/verified.png';

const CERTIFICATION_IMAGE_CLASS = 'tdf-datafast-certification';

/** Shows the Datafast certification mark above the pay button of every mounted card form, once. */
export const ensureDatafastCertificationImage = (root: ParentNode): void => {
  root.querySelectorAll<HTMLFormElement>('form.wpwl-form-card').forEach((form) => {
    if (form.querySelector(`.${CERTIFICATION_IMAGE_CLASS}`)) return;
    const button = form.querySelector('.wpwl-button');
    if (!button) return;
    const image = form.ownerDocument.createElement('img');
    image.className = CERTIFICATION_IMAGE_CLASS;
    image.src = DATAFAST_CERTIFICATION_IMAGE_URL;
    image.alt = 'Powered by Datafast';
    image.style.cssText = 'display:block;margin:16px auto;width:100%;';
    button.insertAdjacentElement('beforebegin', image);
  });
};

export const datafastWidgetOptions = (locale: DatafastWidgetLocale): Record<string, unknown> => ({
  locale,
  style: 'card',
  labels: { cardHolder: holderCopy(locale).label },
  onReady: () => {
    ensureDatafastRegularCredit(document);
    ensureDatafastCertificationImage(document);
  },
  onBeforeSubmitCard: () =>
    ensureDatafastRegularCredit(document) && validateDatafastCardHolder(document, locale),
});
