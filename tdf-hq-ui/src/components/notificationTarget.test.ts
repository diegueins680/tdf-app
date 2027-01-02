import { buildLoginRedirectPath, resolvePostAuthPath } from '../utils/loginRouting';
import type { NotificationDTO } from '../api/types';
import { notificationFallbackPath, notificationLink, notificationTargetPath } from './notificationTarget';
const key = '00000000-0000-0000-0000-000000000017';
const notification = (overrides: Partial<NotificationDTO>): NotificationDTO => ({
  nId: 1, nType: 'test', nTitle: 'Test', nBody: 'Test', nTargetType: null,
  nTargetId: null, nIsRead: false, nCreatedAt: '2026-09-10T00:00:00Z', ...overrides,
});
describe('notification destination identities', () => {
  it('preserves the merged mobile chat destination using only a positive safe thread ID', () => {
    expect(notificationTargetPath(notification({ nTargetType: 'chat_thread', nTargetKey: '42' }))).toBe('/chat?threadId=42');
    for (const nTargetKey of ['0', '-1', '1.2', '9007199254740992', 'https://evil.example', '42?partyId=5']) {
      expect(notificationTargetPath(notification({ nTargetType: 'chat_thread', nTargetKey }))).toBeNull();
    }
    expect(notificationFallbackPath(notification({ nTargetType: 'chat_thread' }))).toBe('/chat');
  });
  it('uses the stored follower identity, never names or the old recipient target', () => {
    expect(notificationTargetPath(notification({ nType: 'artist_liked', nTargetType: 'party_profile', nTargetId: 7, nBody: 'Galo' }))).toBe('/perfil/7');
    expect(notificationTargetPath(notification({ nType: 'artist_liked', nTargetType: 'artist', nTargetId: 5, nBody: 'Galo' }))).toBeNull();
  });
  it('sends a request to follow a private profile to the list where it is answered', () => {
    const request = { nType: 'social.follow.request', nTargetType: 'social_follow_request' };
    expect(notificationTargetPath(notification({ ...request, nTargetId: 9 }))).toBe('/social');
    expect(notificationTargetPath(notification({ ...request, nTargetId: 0 }))).toBeNull();
    expect(notificationFallbackPath(notification(request))).toBe('/social');
    expect(notificationTargetPath(notification({ nType: 'social.follow.approved', nTargetType: 'party_profile', nTargetId: 7 }))).toBe('/perfil/7');
  });
  it.each(['access_request_review', 'access_request_submitted', 'access_request_decided'])('preserves the specific request for %s', (nType) => {
    expect(notificationTargetPath(notification({ nType, nTargetType: 'feature_access_request', nTargetId: 17 }))).toBe('/solicitudes-acceso?request=17');
  });
  it.each([
    ['internal_feedback_report', `/feedback/interno/${key}`],
    ['intern_audit_plan', `/practicas/auditorias/${key}`],
    ['directory_application', `/mis-clasificados?application=${key}`],
    ['directory_invitation', `/mis-clasificados?invitation=${key}`],
    ['directory_review', `/mis-clasificados?review=${key}`],
    ['directory_alert', `/mis-clasificados?alert=${key}`],
  ])('routes %s with its exact UUID', (nTargetType, path) => {
    expect(notificationTargetPath(notification({ nTargetType, nTargetKey: key }))).toBe(path);
  });
  it('retains logistics activity context', () => {
    expect(notificationTargetPath(notification({ nTargetType: 'event_logistics', nTargetId: 42, nTargetKey: '91' }))).toBe('/social/eventos/42/logistica?activity=91');
  });
  it.each([0, -1, NaN, Infinity, 1.5, Number.MAX_SAFE_INTEGER + 1])('rejects invalid numeric identity %s', (nTargetId) => {
    expect(notificationTargetPath(notification({ nTargetType: 'party_profile', nTargetId }))).toBeNull();
  });
  it.each(['//evil.example', 'https://evil.example', '../secret', key + '?redirect=https://evil.example'])('rejects unsafe UUID identity %s', (nTargetKey) => {
    expect(notificationTargetPath(notification({ nTargetType: 'intern_audit_plan', nTargetKey }))).toBeNull();
  });
  it('opens the release workspace for music editorial notifications', () => {
    expect(notificationTargetPath(notification({ nType: 'music_release_changes_requested', nTargetType: 'music_release', nTargetId: 84 }))).toBe('/label/releases');
  });
  it('keeps unknown and unresolved historical records actionable without inventing a target', () => {
    expect(notificationLink(notification({ nType: 'weekly_top', nTargetType: 'unknown' }))).toBe('/notificaciones/1');
  });
});

it.each(['/perfil/7', '/solicitudes-acceso?request=17', '/notificaciones/3', '/chat?threadId=42'])('retains notification destination through an expired session: %s', (path) => {
  const login = buildLoginRedirectPath(path);
  const redirect = new URL(login, 'https://tdf.local').searchParams.get('redirect');
  expect(redirect).toBe(path);
  expect(resolvePostAuthPath(null, ['Customer'], [], redirect)).toBe(path);
});

it('opens a chat notification by its stored thread identity', () => {
  expect(notificationTargetPath(notification({ nTargetType: 'chat_thread', nTargetKey: '42' }))).toBe('/chat?threadId=42');
});
it.each(['0', '-1', '1.2', '9007199254740992', 'https://evil.example', '42?partyId=5'])('rejects unsafe chat thread identity %s', (nTargetKey) => {
  expect(notificationTargetPath(notification({ nTargetType: 'chat_thread', nTargetKey }))).toBeNull();
});

it('retains an event-memory invitation identity through login without accepting arbitrary targets', () => {
  const path = `/social/eventos/141?compose=1&invitation=${key}#momentos`;
  expect(notificationTargetPath(notification({ nTargetType: 'event_memories', nTargetId: 141, nTargetKey: key }))).toBe(path);
  const redirect = new URL(buildLoginRedirectPath(path), 'https://tdf.local').searchParams.get('redirect');
  expect(resolvePostAuthPath(null, ['Customer'], [], redirect)).toBe(path);
  expect(notificationTargetPath(notification({ nTargetType: 'event_memories', nTargetId: 141, nTargetKey: 'https://bad.test' }))).toBeNull();
});

it('opens a public booking request notification in the studio calendar', () => {
  expect(notificationTargetPath(notification({ nType: 'public_booking_request', nTargetType: 'booking', nTargetId: 12 }))).toBe('/estudio/calendario');
  expect(notificationTargetPath(notification({ nType: 'public_booking_request', nTargetType: 'booking', nTargetId: 0 }))).toBeNull();
  expect(notificationFallbackPath(notification({ nTargetType: 'booking' }))).toBe('/estudio/calendario');
});

it('opens a public trial request notification in the trial lessons workspace', () => {
  expect(notificationTargetPath(notification({ nType: 'public_trial_request', nTargetType: 'trial_request', nTargetId: 7 }))).toBe('/escuela/trial-lessons');
  expect(notificationTargetPath(notification({ nType: 'public_trial_request', nTargetType: 'trial_request', nTargetId: 0 }))).toBeNull();
  expect(notificationFallbackPath(notification({ nTargetType: 'trial_request' }))).toBe('/escuela/trial-lessons');
});

it('opens course sign-up and follow-up notifications in the registration dossier', () => {
  expect(notificationTargetPath(notification({ nType: 'public_course_registration', nTargetType: 'course_registration', nTargetId: 25, nTargetKey: 'produccion-musical-dic-19-2026' })))
    .toBe('/configuracion/inscripciones-curso?registration=25&slug=produccion-musical-dic-19-2026');
  expect(notificationTargetPath(notification({ nType: 'course_follow_up_reminder', nTargetType: 'course_registration', nTargetId: 25, nTargetKey: 'https://evil.example' })))
    .toBe('/configuracion/inscripciones-curso?registration=25');
  expect(notificationTargetPath(notification({ nType: 'public_course_registration', nTargetType: 'course_registration', nTargetId: 0 }))).toBeNull();
  expect(notificationFallbackPath(notification({ nTargetType: 'course_registration' }))).toBe('/configuracion/inscripciones-curso');
});

it('opens a private agreement notification in its event workspace', () => {
  expect(notificationTargetPath(notification({ nTargetType: 'event_agreement', nTargetId: 216, nTargetKey: 'c84ad7a0-ea51-42ac-94bb-66b43857a200' }))).toBe('/social/eventos/216/acuerdos?agreement=c84ad7a0-ea51-42ac-94bb-66b43857a200');
});
