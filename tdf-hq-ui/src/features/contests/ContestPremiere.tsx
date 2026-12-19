import { useQuery } from '@tanstack/react-query';
import { Link } from 'react-router-dom';
import { Records, nativeSessionMedia } from '../../api/records';
import type { Ranked } from './contest';
import { usePremiereEngagement } from './premiereEngagement';

export default function ContestPremiere({ edition, entry, signedIn }: { edition: string; entry: Ranked; signedIn: boolean }) {
  const feed = useQuery({queryKey:['records','feed','es'],queryFn:()=>Records.getFeed('es')});
  const params = new URLSearchParams(entry.session_path?.split('?')[1]);
  const collection = params.has('recording') ? feed.data?.recordings : feed.data?.sessions;
  const id = params.get('recording') ?? params.get('session');
  const item = collection?.find(entity=>entity.id===id);
  const media = item?.resources.map(resource => nativeSessionMedia(resource, entry.artist)).find(Boolean);
  const handlers=usePremiereEngagement({edition,entry:entry.id},signedIn,!!media);
  return <section className="contest-entry"><h2>Sesión en vivo · {entry.artist_name}</h2>
    {/* eslint-disable-next-line jsx-a11y/media-has-caption -- Artist-supplied recordings currently have no timed text resource. */}
    {media ? <><video controls preload="metadata" src={media.video} {...handlers}/><p>Escuchar solo el audio</p><audio controls preload="none" src={media.audio} {...handlers}/></> :
    <p>{feed.isLoading?'Buscando la sesión…':'Los másteres de esta sesión aún no están disponibles en el catálogo.'}</p>}
    {media && id && <p><Link to={'/records?' + new URLSearchParams({[params.has('recording') ? 'recording' : 'session']: id}).toString()}>Abrir ficha en Records</Link></p>}
    <Link to={'/fans/clubs/'+entry.artist}>Visitar el club de {entry.artist_name}</Link></section>;
}
