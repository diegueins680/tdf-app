import { jest } from '@jest/globals';
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { QueryClient, QueryClientProvider } from '@tanstack/react-query';
import { MemoryRouter } from 'react-router-dom';

const get = jest.fn(async () => []);
const post = jest.fn(async (_path: string, _input: unknown) => 7);
const upload = jest.fn(async (file: File) => ({ id: file.name }));
jest.unstable_mockModule('../api/client', () => ({ get, post, del: jest.fn() }));
jest.unstable_mockModule('../api/drive', () => ({ uploadToDrive: upload }));
const { default: Wall } = await import('./ProfilePhotoWall');
afterEach(cleanup);

it('posts all six photos to the visited profile under one retry-safe request', async () => {
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  render(<QueryClientProvider client={client}><MemoryRouter><Wall viewerId={12} profileId={137} /></MemoryRouter></QueryClientProvider>);
  const picker = await screen.findByLabelText('Seleccionar fotos');
  const photos = Array.from({ length: 6 }, (_, i) => new File(['photo'], `foto-${i}.jpg`, { type: 'image/jpeg' }));
  fireEvent.change(picker, { target: { files: photos } });
  fireEvent.change(screen.getByLabelText('Descripción y créditos'), { target: { value: 'Fotos de David Celaya' } });
  post.mockRejectedValueOnce(new Error('Respuesta perdida'));
  fireEvent.click(screen.getByRole('button', { name: 'Publicar fotos' }));
  await screen.findByText('Respuesta perdida');
  fireEvent.click(screen.getByRole('button', { name: 'Reintentar publicación' }));
  await waitFor(() => expect(post).toHaveBeenCalledTimes(2));
  expect(upload).toHaveBeenCalledTimes(6);
  expect(post.mock.calls[0]).toEqual(['/social/profiles/137/photos', {
    requestId: expect.any(String), caption: 'Fotos de David Celaya', fileIds: photos.map(photo => photo.name),
  }]);
  expect(post.mock.calls[1]).toEqual(post.mock.calls[0]);
  await waitFor(() => expect(screen.getByLabelText<HTMLTextAreaElement>('Descripción y créditos').value).toBe(''));
  client.clear();
});

it('unlocks the composer after a definitive rejection and starts a new request', async () => {
  post.mockClear(); upload.mockClear();
  const client = new QueryClient({ defaultOptions: { queries: { retry: false } } });
  render(<QueryClientProvider client={client}><MemoryRouter><Wall viewerId={12} profileId={137} /></MemoryRouter></QueryClientProvider>);
  const picker = await screen.findByLabelText('Seleccionar fotos');
  fireEvent.change(picker, { target: { files: [new File(['photo'], 'foto.jpg', { type: 'image/jpeg' })] } });
  fireEvent.change(screen.getByLabelText('Descripción y créditos'), { target: { value: 'Borrador' } });
  post.mockRejectedValueOnce(Object.assign(new Error('La publicación ya no existe'), { status: 409 }));
  fireEvent.click(screen.getByRole('button', { name: 'Publicar fotos' }));
  await screen.findByText('La publicación ya no existe');
  // The draft is kept and editable; the next attempt is a new request.
  expect(screen.getByLabelText<HTMLTextAreaElement>('Descripción y créditos').value).toBe('Borrador');
  expect(screen.getByLabelText<HTMLTextAreaElement>('Descripción y créditos').disabled).toBe(false);
  expect(screen.getByLabelText<HTMLInputElement>('Seleccionar fotos').disabled).toBe(false);
  fireEvent.click(screen.getByRole('button', { name: 'Publicar fotos' }));
  await waitFor(() => expect(post).toHaveBeenCalledTimes(2));
  const requestIds = post.mock.calls.map(([, input]) => (input as { requestId: string }).requestId);
  expect(requestIds[1]).not.toBe(requestIds[0]);
  client.clear();
});

it('stays hidden while the API does not offer photo walls', async () => {
  get.mockClear();
  get.mockRejectedValueOnce(Object.assign(new Error('Not Found'), { status: 404 }));
  const client = new QueryClient();
  const { container } = render(<QueryClientProvider client={client}><MemoryRouter><Wall viewerId={12} profileId={137} /></MemoryRouter></QueryClientProvider>);
  await waitFor(() => expect(container.textContent).toBe(''));
  expect(get).toHaveBeenCalledTimes(1);
  client.clear();
});
