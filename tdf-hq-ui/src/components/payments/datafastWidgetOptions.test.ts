import { datafastWidgetOptions, validateDatafastCardHolder } from './datafastWidgetOptions';

const mountWidget = (holderValue: string | null) => {
  document.body.innerHTML = `
    <form class="wpwl-form">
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
