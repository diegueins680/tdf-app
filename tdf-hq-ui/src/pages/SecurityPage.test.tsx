import '@testing-library/jest-dom';
import { act, cleanup, render, screen } from '@testing-library/react';
import { MemoryRouter, useNavigate, type NavigateFunction } from 'react-router-dom';

import SecurityPage from './SecurityPage';

afterEach(cleanup);

describe('SecurityPage deep links', () => {
  it('provides menu destinations for public reputation rights', () => {
    render(<MemoryRouter><SecurityPage /></MemoryRouter>);
    expect(screen.getByRole('menuitem', { name: 'Privacidad de reputación' })).toHaveAttribute('href', '/privacidad');
    expect(screen.getByRole('menuitem', { name: 'Apelaciones de reputación' })).toHaveAttribute('href', '/apelaciones');
    expect(screen.getByRole('menuitem', { name: 'Cómo se calcula la reputación' })).toHaveAttribute('href', '/reputacion/como-se-calcula');
  });

  it('expands the policy named by an in-app hash change, not only on first load', () => {
    let navigate: NavigateFunction | undefined;
    function CaptureNavigate() {
      navigate = useNavigate();
      return null;
    }
    render(
      <MemoryRouter initialEntries={['/seguridad']}>
        <CaptureNavigate />
        <SecurityPage />
      </MemoryRouter>,
    );
    const privacy = () => screen.getByRole('button', { name: /Política de Privacidad/ });
    const terms = () => screen.getByRole('button', { name: /Términos del Servicio/ });
    expect(privacy()).toHaveAttribute('aria-expanded', 'false');
    expect(terms()).toHaveAttribute('aria-expanded', 'false');

    act(() => navigate!('/seguridad#privacidad'));
    expect(privacy()).toHaveAttribute('aria-expanded', 'true');
    expect(terms()).toHaveAttribute('aria-expanded', 'false');

    act(() => navigate!('/seguridad#terminos'));
    expect(terms()).toHaveAttribute('aria-expanded', 'true');
  });

  it('answers the Placetopay payment questions, opening the one named in the link', () => {
    const question_ = (text: string) => screen.getByRole('button', { name: (name) => name.startsWith(text) });
    render(<MemoryRouter initialEntries={['/seguridad#preguntas-frecuentes-comprobante']}><SecurityPage /></MemoryRouter>);
    expect(screen.getByRole('heading', { name: 'Preguntas frecuentes sobre pagos electrónicos' })).toBeInTheDocument();
    for (const question of [
      '¿Qué es Placetopay?', '¿Cómo puedo pagar?', '¿Es seguro ingresar mis datos bancarios en este sitio web?',
      '¿Puedo realizar el pago cualquier día y a cualquier hora?', '¿Puedo cambiar la forma de pago?',
      '¿Pagar electrónicamente tiene algún valor para mí como comprador?', '¿Qué debo hacer si mi transacción no concluyó?',
      '¿Qué debo hacer si no recibí el comprobante de pago?', 'No me llegó lo que compré, ¿qué hago?',
    ]) expect(question_(question)).toBeInTheDocument();
    expect(question_('¿Qué debo hacer si no recibí el comprobante de pago?')).toHaveAttribute('aria-expanded', 'true');
    expect(question_('¿Qué es Placetopay?')).toHaveAttribute('aria-expanded', 'false');
  });
});
