import { useEffect, useRef, useState } from 'react';
import { useInfiniteQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Box, Button, Stack, TextField, Typography } from '@mui/material';
import { Link } from 'react-router-dom';
import { del, get, post } from '../api/client';
import { uploadToDrive } from '../api/drive';
import { newUploadKey } from '../api/uploadFailure';
import { getAuthSessionEpoch } from '../auth/authEvents';
import { isNotFoundError } from '../utils/notFoundError';

import type { components } from '../api/generated/types';

type WallPost = components['schemas']['ProfilePhotoPost'];
interface SelectedPhoto { file: File; key: string; uploadedId?: string }
const imageTypes = ['image/jpeg', 'image/png', 'image/webp', 'image/gif'];

export default function ProfilePhotoWall({ profileId, viewerId }: { profileId: number; viewerId: number }) {
  const path = `/social/profiles/${profileId}/photos`;
  const queryKey = ['profile-photo-wall', viewerId, profileId];
  const client = useQueryClient();
  const feed = useInfiniteQuery({
    queryKey,
    initialPageParam: 0,
    queryFn: ({ pageParam }) => get<WallPost[]>(path + (pageParam ? `?before=${pageParam}` : '')),
    getNextPageParam: (page) => page.length === 20 ? page[page.length - 1]?.id : undefined,
    retry: false,
  });
  const [caption, setCaption] = useState('');
  const [files, setFiles] = useState<SelectedPhoto[]>([]);
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState('');
  const [sealed, setSealed] = useState(false);
  const [removeId, setRemoveId] = useState<number | null>(null);
  const request = useRef('');
  const pending = useRef(false);
  const mounted = useRef(false);
  const picker = useRef<HTMLInputElement>(null);
  useEffect(() => { mounted.current = true; return () => { mounted.current = false; }; }, []);
  const publish = async () => {
    if (pending.current || !files.length) return;
    pending.current = true;
    setBusy(true); setError('');
    const epoch = getAuthSessionEpoch();
    const current = () => mounted.current && epoch === getAuthSessionEpoch();
    try {
      for (const photo of files) {
        if (!current()) return;
        if (!photo.uploadedId) {
          const uploaded = await uploadToDrive(photo.file, { authMode: 'server', destination: 'tdf', visibility: 'public', idempotencyKey: photo.key });
          photo.uploadedId = uploaded.id;
        }
      }
      if (!current()) return;
      request.current ||= crypto.randomUUID();
      setSealed(true);
      await post<number>(path, { requestId: request.current, caption: caption.trim(), fileIds: files.map(photo => photo.uploadedId) });
      if (!current()) return;
      setFiles([]); setCaption(''); setSealed(false); request.current = '';
      if (picker.current) picker.current.value = '';
      await client.invalidateQueries({ queryKey });
    } catch (err) {
      if (current()) {
        const status = err && typeof err === 'object' && 'status' in err && typeof err.status === 'number' ? err.status : null;
        // A definitive rejection (removed album, ineligible upload) fails again on every
        // retry of the same request. Unlock the composer and keep the draft; ambiguous
        // failures stay sealed so a retry cannot publish the album twice.
        if (status !== null && status >= 400 && status < 500 && status !== 408 && status !== 429) {
          setSealed(false);
          request.current = '';
        }
        setError(err instanceof Error ? err.message : 'No se pudo publicar. Vuelve a intentarlo.');
      }
    } finally {
      pending.current = false;
      if (current()) setBusy(false);
    }
  };
  const remove = async (id: number) => {
    setBusy(true); setError('');
    try {
      await del(path + '/' + id);
      setRemoveId(null);
      await client.invalidateQueries({ queryKey });
    } catch { setError('No se pudo retirar la publicación.'); }
    finally { setBusy(false); }
  };
  if (isNotFoundError(feed.error)) return null;
  return <Stack component="section" spacing={2} aria-label="Muro de fotos">
    <Typography variant="h5">Muro de fotos</Typography>
    {feed.isSuccess && <>
      <Typography variant="body2">Las fotos serán accesibles por enlace. La publicación mostrará tu nombre.</Typography>
      <input ref={picker} aria-label="Seleccionar fotos" type="file" accept={imageTypes.join(',')} multiple disabled={busy || sealed}
        onChange={event => {
          const chosen = Array.from(event.target.files ?? []);
          const invalid = chosen.length > 12 || chosen.some(f => !imageTypes.includes(f.type) || !f.size || f.size > 50 * 1024 * 1024);
          setError(invalid ? 'Selecciona hasta 12 fotos JPEG, PNG, WebP o GIF de hasta 50 MB cada una.' : '');
          setFiles(invalid ? [] : chosen.map(file => ({ file, key: newUploadKey() })));
          if (invalid) event.target.value = '';
        }} />
      <TextField label="Descripción y créditos" value={caption} disabled={busy || sealed} multiline inputProps={{ maxLength: 1000 }}
        onChange={event => setCaption(event.target.value)} />
      <Button onClick={() => void publish()} disabled={busy || !files.length}>{busy ? 'Guardando…' : sealed ? 'Reintentar publicación' : 'Publicar fotos'}</Button>
    </>}
    {error && <Alert severity="error">{error}</Alert>}
    {feed.isPending && <Typography role="status">Cargando fotos…</Typography>}
    {feed.isError && <Alert severity="error" action={<Button onClick={() => void feed.refetch()}>Reintentar</Button>}>No se pudo cargar el muro.</Alert>}
    {feed.isSuccess && !feed.data.pages[0]?.length && <Typography>Todavía no hay fotos en este muro.</Typography>}
    {feed.data?.pages.flat().map(item => <Stack key={item.id} component="article" spacing={1}>
      <Link to={`/perfil/${item.authorId}`}>{item.authorName}</Link>
      <Typography variant="caption" component="time" dateTime={item.createdAt}>{new Date(item.createdAt).toLocaleString()}</Typography>
      {item.caption && <Typography sx={{ whiteSpace: 'pre-wrap' }}>{item.caption}</Typography>}
      <Box sx={{ display: 'grid', gap: 1, gridTemplateColumns: 'repeat(auto-fit,minmax(min(100%,160px),1fr))' }}>
        {item.photos.map((url, index) => <a href={url} key={url} target="_blank" rel="noreferrer">
          <Box component="img" loading="lazy" src={url} alt={`Foto ${index + 1} de ${item.photos.length}`} sx={{ width: '100%', maxHeight: 320, objectFit: 'contain' }} />
        </a>)}
      </Box>
      {(viewerId === profileId || viewerId === item.authorId) && (removeId === item.id
        ? <Stack direction="row"><Button disabled={busy} onClick={() => void remove(item.id)}>Confirmar retiro</Button><Button onClick={() => setRemoveId(null)}>Cancelar</Button></Stack>
        : <Button disabled={busy} onClick={() => setRemoveId(item.id)}>Retirar del muro</Button>)}
    </Stack>)}
    {feed.hasNextPage && <Button disabled={feed.isFetchingNextPage} onClick={() => void feed.fetchNextPage()}>Ver más fotos</Button>}
  </Stack>;
}
