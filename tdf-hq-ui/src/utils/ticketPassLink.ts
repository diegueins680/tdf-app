/**
 * A link to one ticket's admission QR. The code travels in the fragment, which
 * browsers keep to themselves: it is not sent to the server, to analytics or in
 * the Referer header. Whoever holds the link holds the ticket.
 */
const TICKET_CODE = /^[A-Za-z0-9][A-Za-z0-9-]{3,199}$/;
// Names the fragment, so another anchor on the event's ticket page is never read as a ticket.
const FRAGMENT_KEY = 'entrada';

export function ticketPassPath(eventId: string | number, code: string): string {
  return `/eventos/${encodeURIComponent(String(eventId))}/entradas#${FRAGMENT_KEY}=${encodeURIComponent(code)}`;
}

export function ticketPassUrl(origin: string, eventId: string | number, code: string): string {
  return `${origin.replace(/\/+$/, '')}${ticketPassPath(eventId, code)}`;
}

/** The ticket code a link carries, or null when the fragment is not one. */
export function ticketCodeFromHash(hash: string): string | null {
  const prefix = `#${FRAGMENT_KEY}=`;
  if (!hash.startsWith(prefix)) return null;
  let value = hash.slice(prefix.length);
  try {
    value = decodeURIComponent(value);
  } catch {
    return null;
  }
  value = value.trim();
  return TICKET_CODE.test(value) ? value : null;
}
