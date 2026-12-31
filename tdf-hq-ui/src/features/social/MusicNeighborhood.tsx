import { useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, Checkbox, FormControlLabel, Stack, TextField, Typography } from '@mui/material';
import { SocialV2 } from '../../api/socialV2';
import { emptyPreferences, project, reason } from './neighborhoodModel';

import { followLabel } from '../../api/musicNeighborhood';
import type { Mode, MusicNode, MusicPreferences } from '../../api/musicNeighborhood';

export default function MusicNeighborhood({ actor }: { actor: number }) {
  const [mode, setMode] = useState<Mode>('artist');
  const [center, setCenter] = useState<number>();
  const [yaw, rotate] = useState(0);
  const [draft, edit] = useState<MusicPreferences>();
  const [selected, select] = useState<number>();
  const client = useQueryClient();
  const root = ['social-v2', actor];
  const graph = useQuery({ queryKey: [...root, 'neighborhood', mode, center ?? actor],
    queryFn: () => SocialV2.neighborhood(mode, center), gcTime: 0, retry: false });
  const refresh = () => client.resetQueries({ queryKey: root });
  const follow = useMutation({ mutationFn: (n: MusicNode) =>
    SocialV2.command(n.partyId, 'follow', n.revision, crypto.randomUUID()), onSettled: refresh });
  const save = useMutation({ mutationFn: (p: MusicPreferences) => SocialV2.saveMusicPreferences(p),
    onSuccess: () => edit(undefined), onSettled: refresh });
  const data = graph.isError ? undefined : graph.data;
  const node = data?.items.find(n => n.partyId === selected);
  function move(id?: number) { setCenter(id); select(undefined); }
  const points = (data?.items ?? []).map(n => ({ n, ...project(n, yaw) })).sort((a,b) => a.depth-b.depth);
  return <Stack spacing={2}>
    <Typography variant="h5">Tu red musical</Typography>
    <Stack direction="row" flexWrap="wrap">
      <Button aria-pressed={mode === 'artist'} onClick={() => setMode('artist')}>Descubrir artistas</Button>
      <Button aria-pressed={mode === 'collaborator'} onClick={() => setMode('collaborator')}>Encontrar colaboradores</Button>
      <Button onClick={() => move()}>Volver a mi nodo</Button>
    </Stack>
    {graph.isPending && <span role="status">Cargando red…</span>}
    {graph.isError && <Alert severity="error">Red no disponible. <Button onClick={() => void graph.refetch()}>Reintentar</Button></Alert>}
    {data && <>
      <Button onClick={() => edit(data.preferences ?? emptyPreferences)}>Editar mi perfil de descubrimiento</Button>
      {draft && <Stack spacing={1}>
        {([['style','Estilos musicales (p. ej., dub, jazz)'],['offers','Roles que ofrezco (p. ej., batería, producción)'],['seeks','Roles que busco (p. ej., producción)']] as const).map(([key,label]) =>
          <TextField key={key} label={label} value={draft[key]} inputProps={{ maxLength: 64 }}
            onChange={e => edit({ ...draft, [key]: e.target.value })} />)}
        <FormControlLabel label="Usar mis favoritos y escuchas repetidas para descubrir artistas" control={<Checkbox checked={draft.useListening} onChange={e => edit({ ...draft, useListening: e.target.checked })}/>} />
        <FormControlLabel label="Permitir mostrar mis conexiones con otros perfiles que también lo permitan"
          control={<Checkbox checked={draft.shareEdges} onChange={e => edit({ ...draft, shareEdges: e.target.checked })}/>} />
        <Button disabled={save.isPending} onClick={() => save.mutate(draft)}>Guardar</Button><Button onClick={() => edit(undefined)}>Cancelar</Button>
      </Stack>}
      <Typography component="h3">Centro · {data.center}</Typography>
      <Typography>La flecha indica a quién sigue el centro. La línea discontinua indica una sugerencia para ti. Más cerca indica mayor afinidad musical contigo.</Typography>
      <svg viewBox="0 0 288 288" style={{width:'100%',maxHeight:360,background:'#101b2d',borderRadius:12}} aria-label="Red musical en tres dimensiones">
        <defs><marker id="music-arrow" viewBox="0 0 10 10" refX="10" refY="5" markerWidth="5" markerHeight="5" orient="auto"><path d="M0 0 L10 5 L0 10" fill="#83dfdb"/></marker></defs>
        {points.map(({n,x,y}) => <line key={n.partyId} x1="144" y1="144" x2={144+(x-144)*0.85} y2={144+(y-144)*0.85}
          stroke={n.edge?'#83dfdb':'#bc9de7'} strokeDasharray={n.edge?undefined:'3 4'} markerEnd={n.edge?'url(#music-arrow)':undefined}/>)}
        <circle cx="144" cy="144" r="7" fill="white"/>
        {points.map(({n,x,y,scale}) => <g key={n.partyId} role="button" tabIndex={0} aria-label={n.displayName}
          onKeyDown={e => { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); select(n.partyId); } }}
          onClick={() => select(n.partyId)} style={{cursor:'pointer'}}>
          <title>{n.displayName}</title><circle cx={x} cy={y} r={12*scale} fill="transparent"/><circle cx={x} cy={y} r={5*scale}
            fill={n.edge?'#83dfdb':'#bc9de7'} stroke={n.partyId===selected?'white':'none'}/></g>)}
      </svg>
      <Stack direction="row"><Button onClick={() => rotate(yaw-.4)}>Girar izquierda</Button><Button onClick={() => rotate(yaw+.4)}>Girar derecha</Button></Stack>
      {data.items.length === 0 && <Typography>No hay perfiles visibles en este vecindario.</Typography>}
      {node && <Stack aria-label="Perfil seleccionado">
        <Typography role="status">{node.displayName} · {reason(node)}</Typography>
        <Button onClick={() => move(node.partyId)}>Centrar el mapa aquí</Button>
        <Button disabled={node.following || Boolean(node.followRequested) || follow.isPending} onClick={() => follow.mutate(node)}>{node.following ? 'Seguir perfil seleccionado' : followLabel(node, 'perfil seleccionado')}</Button>
      </Stack>}
      {data.items.map(n => <Stack key={n.partyId} spacing={0.5}>
        <strong>{n.displayName}</strong><span>{n.edge ? data.center+' sigue este perfil' : 'Sugerencia para ti'} · {reason(n)}</span>
        <Stack direction="row"><Button onClick={() => move(n.partyId)}>Explorar {n.displayName}</Button>
        <Button disabled={n.following || Boolean(n.followRequested) || follow.isPending} onClick={() => follow.mutate(n)}>{followLabel(n, n.displayName)}</Button></Stack>
      </Stack>)}
    </>}
    {(save.isError || follow.isError) && <Alert severity="error">No se pudo guardar el cambio.</Alert>}
  </Stack>;
}
