import { useEffect, useRef } from 'react';
import { useQuery } from '@tanstack/react-query';
import { Link } from 'react-router-dom';
import { Records, nativeSessionMedia } from '../../api/records';
import { contests, type Ranked } from './contest';

export default function ContestPremiere({ edition, entry, signedIn }: { edition: string; entry: Ranked; signedIn: boolean }) {
  const feed = useQuery({queryKey:['records','feed','es'],queryFn:()=>Records.getFeed('es')});
  const params = new URLSearchParams(entry.session_path?.split('?')[1]);
  const collection = params.has('recording') ? feed.data?.recordings : feed.data?.sessions;
  const id = params.get('recording') ?? params.get('session');
  const item = collection?.find(entity=>entity.id===id);
  const media = item?.resources.map(resource => nativeSessionMedia(resource, entry.artist)).find(Boolean);
  const elapsed=useRef(0), previous=useRef<number|null>(null), sent=useRef(false);
  const ready=!!media;
  useEffect(()=>{if (signedIn && ready) void contests.act(edition,'visit',{entry:entry.id}).catch(()=>undefined);},[edition,entry.id,signedIn,ready]);
  const handlers={
    onPlaying:(e:React.SyntheticEvent<HTMLMediaElement>)=>{previous.current=e.currentTarget.currentTime;},
    onSeeking:()=>{previous.current=null;}, onPause:()=>{previous.current=null;},
    onTimeUpdate:(e:React.SyntheticEvent<HTMLMediaElement>)=>{
      const media=e.currentTarget, now=media.currentTime, delta=previous.current===null?0:now-previous.current;
      previous.current=now;
      if (media.paused||media.seeking||delta<=0||delta>1.5) return;
      elapsed.current+=delta;
      if (signedIn&&!sent.current&&elapsed.current>=30) {sent.current=true;void contests.act(edition,'listen',{entry:entry.id}).catch(()=>{sent.current=false;});}
    },
  };
  return <section className="contest-entry"><h2>Sesión en vivo · {entry.artist_name}</h2>
    {/* eslint-disable-next-line jsx-a11y/media-has-caption -- Artist-supplied recordings currently have no timed text resource. */}
    {media ? <><video controls preload="metadata" src={media.video} {...handlers}/><p>Escuchar solo el audio</p><audio controls preload="none" src={media.audio} {...handlers}/></> :
    <p>{feed.isLoading?'Buscando la sesión…':'Los másteres de esta sesión aún no están disponibles en el catálogo.'}</p>}
    {media && id && <p><Link to={'/records?' + new URLSearchParams({[params.has('recording') ? 'recording' : 'session']: id}).toString()}>Abrir ficha en Records</Link></p>}
    <Link to={'/fans/clubs/'+entry.artist}>Visitar el club de {entry.artist_name}</Link></section>;
}
