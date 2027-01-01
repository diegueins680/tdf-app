import {
  DATAFAST_CERTIFICATION_IMAGE_URL,
  datafastWidgetOptions,
  ensureDatafastCertificationImage,
  ensureDatafastRegularCredit,
  validateDatafastCardHolder,
} from './datafastWidgetOptions';

const mountWidget = (holderValue: string | null) => {
  document.body.innerHTML = `
    <form class="wpwl-form wpwl-form-card">
      ${holderValue === null ? '' : `<input class="wpwl-control-cardHolder" value="${holderValue}" />`}
      <button class="wpwl-button-pay wpwl-button-pay-disabled" disabled>Pagar</button>
    </form>`;
};

describe('Datafast cardholder validation', () => {
  afterEach(() => {
    document.body.innerHTML = '';
  });

  it('blocks an empty holder, shows a Spanish hint and re-enables the pay button', () => {
    mountWidget('   ');
    expect(validateDatafastCardHolder(document, 'es')).toBe(false);
    const holder = document.querySelector('.wpwl-control-cardHolder');
    expect(holder?.getAttribute('aria-invalid')).toBe('true');
    expect(document.querySelector('[role="alert"]')?.textContent).toBe(
      'Ingrese el nombre del titular de la tarjeta',
    );
    const pay = document.querySelector<HTMLButtonElement>('.wpwl-button-pay');
    expect(pay?.disabled).toBe(false);
    expect(pay?.classList.contains('wpwl-button-pay-disabled')).toBe(false);
  });

  it('does not stack hints on repeated attempts and clears them once a name is typed', () => {
    mountWidget('');
    validateDatafastCardHolder(document, 'en');
    validateDatafastCardHolder(document, 'en');
    expect(document.querySelectorAll('.wpwl-hint-cardHolderError')).toHaveLength(1);
    expect(document.querySelector('[role="alert"]')?.textContent).toBe('Enter the cardholder name');

    const holder = document.querySelector<HTMLInputElement>('.wpwl-control-cardHolder');
    if (holder) holder.value = 'Ana Pérez';
    expect(validateDatafastCardHolder(document, 'en')).toBe(true);
    expect(document.querySelectorAll('.wpwl-hint-cardHolderError')).toHaveLength(0);
    expect(holder?.hasAttribute('aria-invalid')).toBe(false);
  });

  it('blocks submission when the widget rendered no holder field', () => {
    mountWidget(null);
    expect(validateDatafastCardHolder(document, 'es')).toBe(false);
  });

  it('wires the check into the widget options for the page locale', () => {
    mountWidget('');
    const options = datafastWidgetOptions('es');
    expect(options).toMatchObject({ locale: 'es', style: 'card' });
    expect((options.onBeforeSubmitCard as () => boolean)()).toBe(false);
  });
});

describe('Datafast regular credit fields', () => {
  afterEach(() => {
    document.body.innerHTML = '';
  });

  const fieldValues = () =>
    Array.from(document.querySelectorAll<HTMLInputElement>('form.wpwl-form-card input[type="hidden"]')).map(
      (input) => [input.name, input.value],
    );

  it('adds credit type 00 and zero installments to the card form when the widget is ready', () => {
    mountWidget('Ana Pérez');
    (datafastWidgetOptions('es').onReady as () => void)();
    expect(fieldValues()).toEqual([
      ['customParameters[SHOPPER_TIPOCREDITO]', '00'],
      ['recurring.numberOfInstallments', '0'],
    ]);
  });

  it('does not duplicate the fields and restores a changed value before submission', () => {
    mountWidget('Ana Pérez');
    const options = datafastWidgetOptions('es');
    (options.onReady as () => void)();
    const installments = document.querySelector<HTMLInputElement>('input[name="recurring.numberOfInstallments"]');
    if (installments) installments.value = '12';
    expect((options.onBeforeSubmitCard as () => boolean)()).toBe(true);
    expect(fieldValues()).toEqual([
      ['customParameters[SHOPPER_TIPOCREDITO]', '00'],
      ['recurring.numberOfInstallments', '0'],
    ]);
  });

  it('blocks submission when no card form is mounted', () => {
    document.body.innerHTML = '<input class="wpwl-control-cardHolder" value="Ana Pérez" />';
    expect(ensureDatafastRegularCredit(document)).toBe(false);
    expect((datafastWidgetOptions('es').onBeforeSubmitCard as () => boolean)()).toBe(false);
  });
});

describe('Datafast certification image', () => {
  afterEach(() => {
    document.body.innerHTML = '';
  });

  const mountCardForm = () => {
    document.body.innerHTML = `
      <form class="wpwl-form wpwl-form-card">
        <div class="wpwl-group wpwl-group-submit"><button class="wpwl-button wpwl-button-pay">Pagar</button></div>
      </form>`;
  };

  it('shows the Datafast mark right above the pay button when the widget is ready', () => {
    mountCardForm();
    (datafastWidgetOptions('es').onReady as () => void)();
    const image = document.querySelector<HTMLImageElement>('form.wpwl-form-card img');
    expect(image?.src).toBe(DATAFAST_CERTIFICATION_IMAGE_URL);
    expect(image?.alt).toBe('Powered by Datafast');
    expect(image?.nextElementSibling?.classList.contains('wpwl-button')).toBe(true);
  });

  it('adds the mark only once and skips a form without a button', () => {
    mountCardForm();
    ensureDatafastCertificationImage(document);
    ensureDatafastCertificationImage(document);
    expect(document.querySelectorAll('form.wpwl-form-card img')).toHaveLength(1);

    document.body.innerHTML = '<form class="wpwl-form wpwl-form-card"></form>';
    ensureDatafastCertificationImage(document);
    expect(document.querySelectorAll('img')).toHaveLength(0);
  });
});
