import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { MemoryRouter } from 'react-router-dom';
import type { Application, Contest, OpenCallDesk } from './contest';

const post = jest.fn<(path: string, body: Record<string, unknown>) => Promise<unknown>>();
const uploadToDrive = jest.fn<() => Promise<{ id: string }>>();
jest.unstable_mockModule('../../api/client', () => ({ get: jest.fn(), post, put: jest.fn(), patch: jest.fn(), del: jest.fn(), postForm: jest.fn() }));
jest.unstable_mockModule('../../api/drive', () => ({ uploadToDrive }));
jest.unstable_mockModule('../../config/apiBase', () => ({ resolveApiBase: () => 'https://api.test' }));
const { default: OpenCall } = await import('./OpenCall');
beforeEach(() => { post.mockResolvedValue({ saved: true }); uploadToDrive.mockResolvedValue({ id: 'cancion' }); });
afterEach(() => { cleanup(); post.mockReset(); uploadToDrive.mockReset(); });

const contest: Contest = { title: 'Batalla de Bandas', venue: 'Estudios de TDF Records', showDate: '2027-02-11', genres: [], feeMinor: 0,
  registrationStarts: '2026-12-16T05:00:00Z', registrationEnds: '2027-02-01T05:00:00Z', opens: '2027-02-03T05:00:00Z', closes: '2027-02-08T05:00:00Z',
  asOf: '2026-12-20T12:00:00Z', terms: 'Bases aprobadas', eventId: null, tierId: null, phase: 'registration', ranking: [],
  openCall: { announcement: '2027-02-11', recordingStarts: '2027-02-15', recordingEnds: '2027-02-21', finalistLimit: 10 } };
const application: Application = { id: 4, artist: 7, mine: true, name: 'Los Páramos', song: 'Neblina', genre: 'Cumbia punk', media: 'm', media_type: 'audio/mpeg',
  credits: 'Propia', withdrawn: false, contactName: 'Ana', contactPhone: '+593990000000', city: 'Quito', links: ['https://example.com'], lineup: ['Ana, voz'],
  hasMinors: false, updatedAt: '2026-12-20T12:00:00Z' };
const own: OpenCallDesk = { staff: false, director: false, draftTerms: null, applications: [] };
const refresh = jest.fn(() => Promise.resolve());
const show = (props: { contest?: Contest; desk?: OpenCallDesk; signedIn?: boolean }) => render(<MemoryRouter>
  <OpenCall edition="batalla-de-bandas-2027" contest={props.contest ?? contest} desk={props.desk} deskError={false} signedIn={props.signedIn ?? true} refresh={refresh} /></MemoryRouter>);
const fill = (label: RegExp, value: string) => fireEvent.change(screen.getByLabelText(label), { target: { value } });

it('shows the last valid day of each stage and invites visitors to sign in', () => {
  show({ signedIn: false });
  expect(screen.getByText(/hasta el 31 de enero, 23:59/)).toBeTruthy();
  expect(screen.getByText(/del 3 de febrero al 7 de febrero/)).toBeTruthy();
  expect(screen.getByRole('link', { name: 'Iniciar sesión para postular' }).getAttribute('href')).toBe('/login?redirect=%2Fconcursos%2Fbatalla-de-bandas-2027');
  expect(screen.queryByRole('button', { name: 'Enviar postulación' })).toBeNull();
});

it('takes no application and announces no prize while the call is a draft', () => {
  show({ contest: { ...contest, phase: 'draft', terms: '' }, desk: own });
  expect(screen.getByRole('heading', { name: 'Convocatoria en preparación' })).toBeTruthy();
  expect(screen.queryByText(/Premio/)).toBeNull();
  expect(screen.queryByRole('button', { name: 'Enviar postulación' })).toBeNull();
});

it('sends the application with its declarations and uploads the song once across retries', async () => {
  post.mockRejectedValueOnce(new Error('Crea primero tu perfil de artista.'));
  show({ desk: own });
  fill(/^Canción original/, 'Neblina'); fill(/^Género/, 'Cumbia punk'); fill(/^Créditos/, 'Propia'); fill(/^Integrantes, uno/, 'Ana, voz\n\nLuis, batería');
  fill(/^Ciudad/, 'Quito'); fill(/^Nombre de contacto/, 'Ana'); fill(/^Teléfono/, '+593990000000');
  fireEvent.change(screen.getByLabelText(/^Archivo de audio/), { target: { files: [new File(['a'], 'neblina.mp3', { type: 'audio/mpeg' })] } });
  fireEvent.click(screen.getByLabelText(/menores de 18/));
  for (const box of screen.getAllByRole<HTMLInputElement>('checkbox')) if (!box.checked) fireEvent.click(box);
  const form = screen.getByRole('button', { name: 'Enviar postulación' }).closest('form')!;
  fireEvent.submit(form);
  expect((await screen.findByRole('alert')).textContent).toBe('Crea primero tu perfil de artista.');
  expect(screen.getByLabelText<HTMLInputElement>(/^Canción original/).value).toBe('Neblina');
  fireEvent.submit(form);
  expect((await screen.findByRole('status')).textContent).toMatch(/Recibimos tu postulación/);
  expect(uploadToDrive).toHaveBeenCalledTimes(1);
  expect(post).toHaveBeenLastCalledWith('/contests/batalla-de-bandas-2027/open-apply', expect.objectContaining({ media: 'cancion', lineup: ['Ana, voz', 'Luis, batería'],
    links: [], minors: true, guardian: true, adult: true, original: true, available: true, travel: true, accepted: true, terms: 'Bases aprobadas' }));
});

it('shows the stored application without any review result', () => {
  show({ desk: { ...own, applications: [application] } });
  expect(screen.getByText(/Recibida. Folio #4/)).toBeTruthy();
  expect(screen.queryByText(/[Pp]reseleccion(ada|ar)/)).toBeNull();
});

it('lets staff shortlist the exact version on screen and leaves opening to the director', async () => {
  show({ desk: { ...own, staff: true, applications: [{ ...application, mine: false, shortlisted: false, reviewNote: '' }] } });
  fireEvent.click(screen.getByRole('button', { name: 'Preseleccionar' }));
  await waitFor(() => expect(post).toHaveBeenCalledWith('/contests/batalla-de-bandas-2027/open-review',
    { entry: 4, updatedAt: application.updatedAt, shortlisted: true, note: '' }));
  cleanup();
  const draft = { ...contest, phase: 'draft' as const, terms: '' };
  const terms = 'Bases en revisión con todas las condiciones del concurso.';
  show({ contest: draft, desk: { ...own, staff: true, draftTerms: terms } });
  expect(screen.queryByRole('button', { name: /abrir convocatoria/ })).toBeNull();
  cleanup();
  show({ contest: draft, desk: { ...own, staff: true, director: true, draftTerms: terms } });
  fill(/^Bases del concurso/, terms + ' Cambio sin guardar.');
  expect(screen.getByRole<HTMLButtonElement>('button', { name: /abrir convocatoria/ }).disabled).toBe(true);
});

const paidCall: Contest = { ...contest, feeMinor: 1000, eventId: 90, tierId: 900 };
const unpaid: Application = { ...application, paid: false, orderId: null, payment: null, paymentFinal: false };

it('states the fee per band and sends an unpaid application to the registration checkout', () => {
  show({ contest: paidCall, desk: { ...own, applications: [unpaid] } });
  expect(screen.getByText(/La inscripción cuesta USD 10 por banda/)).toBeTruthy();
  expect(screen.queryByText(/Postula gratis/)).toBeNull();
  expect(screen.getByText(/Falta pagar la inscripción/)).toBeTruthy();
  expect(screen.getByRole('link', { name: 'Pagar inscripción · USD 10' }).getAttribute('href'))
    .toBe('/eventos/90/entradas?concurso=batalla-de-bandas-2027&candidatura=4');
});

it('keeps the receipt of a live order and offers no new payment for it', () => {
  show({ contest: paidCall, desk: { ...own, applications: [{ ...unpaid, orderId: 55, payment: 'awaiting_payment' }] } });
  expect(screen.getByRole('link', { name: 'Ver comprobante #55' }).getAttribute('href')).toBe('/eventos/90/orden/55');
  expect(screen.queryByRole('button', { name: 'Intentar otro pago' })).toBeNull();
});

it('offers a new payment only after a final failure and binds an order from another device', async () => {
  show({ contest: paidCall, desk: { ...own, applications: [{ ...unpaid, orderId: 55, payment: 'failed', paymentFinal: true }] } });
  fireEvent.click(screen.getByRole('button', { name: 'Intentar otro pago' }));
  await waitFor(() => expect(post).toHaveBeenLastCalledWith('/contests/batalla-de-bandas-2027/open-renew', {}));
  fill(/^Número de orden/, '56'); fill(/^Clave de consulta/, 'clave');
  fireEvent.submit(screen.getByRole('button', { name: 'Vincular comprobante' }).closest('form')!);
  await waitFor(() => expect(post).toHaveBeenLastCalledWith('/contests/batalla-de-bandas-2027/open-receipt', { orderId: 56, token: 'clave' }));
});

it('shows a paid application as complete and lets staff shortlist only paid ones', () => {
  const other = { ...unpaid, id: 5, mine: false, name: 'Los Volcanes', updatedAt: '2026-12-21T12:00:00Z' };
  show({ contest: paidCall, desk: { ...own, staff: true, applications: [{ ...unpaid, paid: true, orderId: 55, payment: 'paid' }, other] } });
  expect(screen.getByText(/Inscripción pagada/)).toBeTruthy();
  expect(screen.queryByRole('link', { name: /Pagar inscripción/ })).toBeNull();
  expect(screen.getByText(/2 postulaciones · 1 con pago/)).toBeTruthy();
  const buttons = screen.getAllByRole<HTMLButtonElement>('button', { name: 'Preseleccionar' });
  expect(buttons.map(b => b.disabled)).toEqual([false, true]);
});

it('lets only the director start charging an open free call once, with new terms', async () => {
  const terms = 'Bases aprobadas con todas las condiciones del concurso gratuito.';
  show({ desk: { ...own, staff: true, draftTerms: terms } });
  expect(screen.queryByRole('button', { name: /activar el cobro/ })).toBeNull();
  cleanup();
  show({ desk: { ...own, staff: true, director: true, draftTerms: terms } });
  const start = screen.getByRole<HTMLButtonElement>('button', { name: 'Aprobar bases y activar el cobro' });
  fill(/^ID de la tarifa/, '900');
  expect(start.disabled).toBe(true);
  fill(/^Bases nuevas/, terms + ' La inscripción cuesta USD 10 por banda.');
  expect(start.disabled).toBe(false);
  fireEvent.submit(start.closest('form')!);
  await waitFor(() => expect(post).toHaveBeenLastCalledWith('/contests/batalla-de-bandas-2027/open-reprice',
    { tierId: 900, terms: terms + ' La inscripción cuesta USD 10 por banda.' }));
  cleanup();
  show({ contest: paidCall, desk: { ...own, staff: true, director: true, draftTerms: terms, applications: [{ ...unpaid, mine: false, paid: true, feeExempt: true }] } });
  expect(screen.queryByRole('button', { name: /activar el cobro/ })).toBeNull();
  expect(screen.getByText(/Postuló con bases gratuitas/)).toBeTruthy();
  expect(screen.getByRole<HTMLButtonElement>('button', { name: 'Preseleccionar' }).disabled).toBe(false);
});
