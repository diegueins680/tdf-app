// Datafast (OPPWA COPYandPAY) widget options shared by every page that mounts
// the Dataweb card form. The widget accepts an empty cardholder name and the
// gateway then rejects the payment (100.100.400), so the holder is checked
// before submission, as Datafast's certification script requires.

export type DatafastWidgetLocale = 'es' | 'en';

const holderMessages: Record<DatafastWidgetLocale, string> = {
  es: 'Ingrese el nombre del titular de la tarjeta',
  en: 'Enter the cardholder name',
};

const holderLabels: Record<DatafastWidgetLocale, string> = {
  es: 'Nombre (igual que en la tarjeta)',
  en: 'Name (as on the card)',
};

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
    hint.textContent = holderMessages[locale];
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
  labels: { cardHolder: holderLabels[locale] },
  onBeforeSubmitCard: () => validateDatafastCardHolder(document, locale),
});
