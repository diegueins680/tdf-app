import { fireEvent, render, screen } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import TechnologiesPage, { buildConsultationEmail } from './TechnologiesPage';
import { expectNoSeriousAccessibilityViolations } from '../test/accessibility';

describe('TechnologiesPage', () => {
  it('describes indicative prices and does not claim a request was submitted', () => {
    render(<MemoryRouter><TechnologiesPage /></MemoryRouter>);
    expect(screen.getByText(/no cotizaciones vinculantes/)).toBeTruthy();
    expect(screen.getByText(/no registra ni confirma una solicitud/)).toBeTruthy();
    expect(screen.getByRole<HTMLButtonElement>('button', { name: 'Preparar correo de consulta' }).disabled).toBe(true);
    fireEvent.change(screen.getByLabelText(/Empresa/), { target: { value: 'Example' } });
    fireEvent.change(screen.getByLabelText(/Nombre de contacto/), { target: { value: 'Ana' } });
    fireEvent.change(screen.getByLabelText(/Correo de contacto/), { target: { value: 'ana@example.com' } });
    fireEvent.change(screen.getByLabelText(/Qué proceso/), { target: { value: 'Reservations & payments' } });
    const link = screen.getByRole('link', { name: 'Preparar correo de consulta' });
    expect(link.getAttribute('href')).toContain('mailto:info@tdfrecords.net?');
    expect(link.getAttribute('href')).toContain('Reservations%20%26%20payments');
  });

  it('supports English deep links and language changes', () => {
    render(<MemoryRouter initialEntries={['/tecnologia?lang=en']}><TechnologiesPage /></MemoryRouter>);
    expect(screen.getByRole('heading', { name: 'Software that runs your business' })).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: 'ES' }));
    expect(screen.getByRole('heading', { name: 'Software que hace funcionar tu negocio' })).toBeTruthy();
  });

  it('encodes user text as body content, never as new mail headers', () => {
    const href = buildConsultationEmail({ company: 'A&bcc=other@example.com', name: 'Ana', email: 'ana@example.com', service: 'Advice', details: 'A # B' });
    expect(href).not.toContain('&bcc=');
    expect(decodeURIComponent(href)).toContain('Company: A&bcc=other@example.com');
    expect(href).toContain('A%20%23%20B');
  });

  it('has no serious automated accessibility violations', async () => {
    const { container } = render(<MemoryRouter><TechnologiesPage /></MemoryRouter>);
    await expectNoSeriousAccessibilityViolations(container);
  });
});
