import { jest } from '@jest/globals';

const postMock = jest.fn<(path: string, body: unknown, init?: RequestInit) => Promise<unknown>>();

jest.unstable_mockModule('./client', () => ({
  get: jest.fn(),
  post: postMock,
  del: jest.fn(),
  patch: jest.fn(),
  put: jest.fn(),
}));

const { EventTickets } = await import('./eventTickets');
const { DomoQuotes } = await import('./domoQuotes');
const { Courses } = await import('./courses');
const { Bookings } = await import('./bookings');
const { ServiceStorefront } = await import('./serviceStorefront');

const buyer = { documentType: 'cedula' as const, document: '1710034065', street: 'Quito', country: 'EC' };

describe('Datafast checkout bodies', () => {
  beforeEach(() => postMock.mockReset());

  it('sends the buyer details for a fresh checkout and {} otherwise', async () => {
    postMock.mockResolvedValue({});
    await EventTickets.createDatafastCheckout(4, 11, 'secret', buyer);
    await EventTickets.createDatafastCheckout(4, 11, 'secret');
    await DomoQuotes.createDatafastCheckout('4f1c2a9e-5b7d-4c3e-9a1b-2d3e4f5a6b7c', 'secret', buyer);
    await Courses.createDatafastCheckout('produccion', 3, 'secret', buyer);
    await Bookings.createPublicDatafastCheckout(42, 'secret', buyer);
    await ServiceStorefront.createDatafastCheckout('SO-1', 'secret', buyer);
    const bodies = postMock.mock.calls.map(([, body]) => body);
    expect(bodies).toEqual([{ buyer }, {}, { buyer }, { buyer }, { buyer }, { buyer }]);
  });
});
