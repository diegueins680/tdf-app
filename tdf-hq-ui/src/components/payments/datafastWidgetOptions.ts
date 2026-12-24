// Datafast (OPPWA COPYandPAY) widget options shared by every page that mounts
// the Dataweb card form. The widget accepts an empty cardholder name and the
// gateway then rejects the payment (100.100.400), so the holder is checked
// before submission, as Datafast's certification script requires.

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

export const datafastWidgetOptions = (locale: DatafastWidgetLocale): Record<string, unknown> => ({
  locale,
  style: 'card',
  labels: { cardHolder: holderCopy(locale).label },
  onBeforeSubmitCard: () => validateDatafastCardHolder(document, locale),
});
