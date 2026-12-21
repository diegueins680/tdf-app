import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import '../i18n/index';

const get = jest.fn<(...args: unknown[]) => Promise<unknown>>();
jest.unstable_mockModule('../api/client', () => ({ get }));
const { default: ArtistSocialPosts } = await import('./ArtistSocialPosts');

function showFeed() {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  return render(<QueryClientProvider client={client}><ArtistSocialPosts artistId={28} /></QueryClientProvider>);
}

afterEach(() => { cleanup(); get.mockReset(); });

test('renders an artist-scoped public post linked to its source', async () => {
  const permalink = 'https://www.instagram.com/p/test/';
  get.mockResolvedValue([{ platform: 'instagram', permalink, summary: 'En concierto' }]);
  showFeed();
  const link = await screen.findByRole('link', { name: /En concierto/ });
  expect(link.getAttribute('href')).toBe(permalink);
  expect(get).toHaveBeenCalledWith('/artists/28/social-posts', expect.objectContaining({ signal: expect.anything() }));
});

test('rejects a response with an unexpected link destination', async () => {
  get.mockResolvedValue([{ platform: 'instagram', permalink: 'https://example.org/test/', summary: 'Wrong source' }]);
  showFeed();
  await screen.findByRole('alert');
  expect(screen.queryByRole('link')).toBeNull();
});

test('filters the view and copies the latest 30 matching public links', async () => {
  const instagram = Array.from({ length: 32 }, (_, i) => ({
    platform: 'instagram', permalink: `https://www.instagram.com/p/post-${i}/`, summary: `Instagram ${i}`,
  }));
  get.mockResolvedValue([...instagram, { platform: 'linkedin', permalink: 'https://www.linkedin.com/feed/update/urn:li:share:1/', summary: 'LinkedIn' }]);
  const writeText = jest.fn<(text: string) => Promise<void>>().mockResolvedValue(undefined);
  const clipboard = Object.getOwnPropertyDescriptor(navigator, 'clipboard');
  Object.defineProperty(navigator, 'clipboard', { configurable: true, value: { writeText } });
  try {
    showFeed();
    fireEvent.change(await screen.findByRole('combobox'), { target: { value: 'instagram' } });
    expect(screen.queryByRole('link', { name: /LinkedIn/ })).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: /cop/i }));
    await screen.findByRole('status');
    expect(writeText).toHaveBeenCalledWith(instagram.slice(0, 30).map(post => post.permalink).join('\n'));
  } finally {
    if (clipboard) Object.defineProperty(navigator, 'clipboard', clipboard);
    else Reflect.deleteProperty(navigator, 'clipboard');
  }
});

test('exports the visible feed to CSV and JSON', async () => {
  const post = { platform: 'instagram', permalink: 'https://www.instagram.com/p/show/', summary: '=show' };
  get.mockResolvedValue([post]);
  const downloads: Blob[] = [];
  const previous = Object.getOwnPropertyDescriptor(URL, 'createObjectURL');
  Object.defineProperty(URL, 'createObjectURL', { configurable: true, value: (blob: Blob) => {
    downloads.push(blob);
    return 'blob:artist-feed-test';
  } });
  const click = jest.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(() => {});
  const textOf = (blob: Blob) => new Promise<string>((resolve, reject) => {
    const reader = new FileReader();
    reader.onload = () => resolve(typeof reader.result === 'string' ? reader.result : '');
    reader.onerror = () => reject(reader.error ?? new Error('read failed'));
    reader.readAsText(blob);
  });
  try {
    showFeed();
    fireEvent.click(await screen.findByRole('button', { name: 'CSV' }));
    fireEvent.click(screen.getByRole('button', { name: 'JSON' }));
    expect(click.mock.instances.map(link => (link as HTMLAnchorElement).download)).toEqual(['artist-28-posts.csv', 'artist-28-posts.json']);
    expect(await textOf(downloads[0]!)).toContain(`"'=show"`);
    expect(JSON.parse(await textOf(downloads[1]!))).toEqual([post]);
  } finally {
    click.mockRestore();
    if (previous) Object.defineProperty(URL, 'createObjectURL', previous);
    else Reflect.deleteProperty(URL, 'createObjectURL');
  }
});
