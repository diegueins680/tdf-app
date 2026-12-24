import { ticketCodeFromHash, ticketPassPath, ticketPassUrl } from './ticketPassLink';
import { extractTicketCode } from '../components/events/ticketCheckInScan';

const CODE = 'TDF-9504F76ACC3946A2B1D67A4A25E8962B';

describe('ticket pass link', () => {
  it('carries the code in the fragment and reads it back', () => {
    expect(ticketPassPath(243, CODE)).toBe(`/eventos/243/entrada#${CODE}`);
    const url = ticketPassUrl('https://www.tdfrecords.net/', '243', CODE);
    expect(url).toBe(`https://www.tdfrecords.net/eventos/243/entrada#${CODE}`);
    const parsed = new URL(url);
    // Nothing that identifies the ticket is in the part of the address a server receives.
    expect(`${parsed.pathname}${parsed.search}`).toBe('/eventos/243/entrada');
    expect(ticketCodeFromHash(parsed.hash)).toBe(CODE);
  });

  it.each(['', '#', '#abc', '#TDF 123456', '#%E0%A4%A', '#<script>alert(1)</script>', `#${'A'.repeat(201)}`])('refuses the fragment "%s"', (hash) => {
    expect(ticketCodeFromHash(hash)).toBeNull();
  });

  it('accepts an encoded or padded code', () => {
    expect(ticketCodeFromHash(`#%20${CODE}%20`)).toBe(CODE);
  });

  it('does not make the door scanner read a pasted link as a code', () => {
    // The QR encodes the bare code; a link typed or scanned by mistake is not admitted as one.
    expect(extractTicketCode(ticketPassUrl('https://www.tdfrecords.net', 243, CODE))).toBeNull();
  });
});
