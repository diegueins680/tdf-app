import type { NotificationDTO } from '../api/types';

export const positiveNotificationId = (value: unknown): string | null =>
  typeof value === 'number' && Number.isSafeInteger(value) && value > 0 ? String(value) : null;
export const notificationUuid = (value: unknown): string | null =>
  typeof value === 'string' && /^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i.test(value) ? value : null;

// Only typed identities form links. Text, display names and arbitrary URLs never do.
export function notificationTargetPath(notification: NotificationDTO): string | null {
  const id = positiveNotificationId(notification.nTargetId);
  const key = notificationUuid(notification.nTargetKey);
  const activity = typeof notification.nTargetKey === 'string' && /^[1-9]\d*$/.test(notification.nTargetKey)
    ? positiveNotificationId(Number(notification.nTargetKey)) : null;
  switch (notification.nTargetType) {
    case 'interaction_target': return key ? `/conversacion/target/${key}` : null;
    case 'interaction_comment': return key ? `/conversacion/comment/${key}` : null;
    case 'chat_thread': return activity ? `/chat?threadId=${activity}` : null;
    case 'party_profile': return id ? `/perfil/${id}` : null;
    // Requests to follow a private profile are answered from one list.
    case 'social_follow_request': return id ? '/social' : null;
    case 'feature_access_request': return id ? `/solicitudes-acceso?request=${id}` : null;
    case 'event_memories': return id && key ? `/social/eventos/${id}?compose=1&invitation=${key}#momentos` : null;
    case 'event_logistics': return id ? `/social/eventos/${id}/logistica${activity ? `?activity=${activity}` : ''}` : null;
    case 'event_agreement': return id ? `/social/eventos/${id}/acuerdos${key ? `?agreement=${key}` : ''}` : null;
    case 'intern_audit_plan': return key ? `/practicas/auditorias/${key}` : null;
    case 'internal_feedback_report': return key ? `/feedback/interno/${key}` : null;
    case 'booking': return id ? '/estudio/calendario' : null;
    // Trial requests are worked from one shared list, not a page per request.
    case 'trial_request': return id ? '/escuela/trial-lessons' : null;
    // Course sign-ups and follow-up reminders open the registration's dossier;
    // the key, when present, is the course slug that filters the list.
    case 'course_registration': {
      if (!id) return null;
      const slug = typeof notification.nTargetKey === 'string' && /^[a-z0-9][a-z0-9-]{0,119}$/.test(notification.nTargetKey)
        ? notification.nTargetKey : null;
      return `/configuracion/inscripciones-curso?registration=${id}${slug ? `&slug=${slug}` : ''}`;
    }
    case 'directory_application': return key ? `/mis-clasificados?application=${key}` : null;
    case 'directory_invitation': return key ? `/mis-clasificados?invitation=${key}` : null;
    case 'directory_review': return key ? `/mis-clasificados?review=${key}` : null;
    case 'directory_alert': return key ? `/mis-clasificados?alert=${key}` : null;
    // Editorial release notifications open the shared workspace, not a row.
    case 'music_release': return '/label/releases';
    // Old artist_liked rows point at the recipient, so they must not be used.
    default: return null;
  }
}

export function notificationFallbackPath(notification: NotificationDTO): string {
  const kind = notification.nTargetType;
  if (kind === 'chat_thread') return '/chat';
  if (kind === 'social_follow_request') return '/social';
  if (kind === 'feature_access_request') return '/solicitudes-acceso';
  if (kind?.startsWith('directory_')) return '/mis-clasificados';
  if (kind === 'internal_feedback_report') return '/feedback/interno';
  if (kind === 'intern_audit_plan' || kind === 'internship_task') return '/practicas';
  if (kind === 'event_memories') return '/social/eventos';
  if (kind === 'event_logistics') return '/social/eventos';
  if (kind === 'booking') return '/estudio/calendario';
  if (kind === 'trial_request') return '/escuela/trial-lessons';
  if (kind === 'course_registration') return '/configuracion/inscripciones-curso';
  return '/inicio';
}

export function notificationLink(notification: NotificationDTO): string {
  return `/notificaciones/${positiveNotificationId(notification.nId) ?? '0'}`;
}
