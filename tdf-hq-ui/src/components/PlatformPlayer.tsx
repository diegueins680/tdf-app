import { Suspense, useContext } from 'react';
import { Button } from '@mui/material';
import { useLocation } from 'react-router-dom';
import RoutedRadioWidget from './RoutedRadioWidget';
import { BOTTOM_DOCK_OFFSET } from '../utils/bottomDock';
import { lazyWithReload } from '../utils/lazyWithReload';
import { AudioTransport } from '../player/audioTransport';
import { usePlayer } from '../player/PlayerProvider';

const GlobalPlayer = lazyWithReload(() => import('../player/GlobalPlayer'));

export default function PlatformPlayer() {
  const { currentTrack } = usePlayer();
  const transport = useContext(AudioTransport);
  const musicVisible = Boolean(currentTrack) && transport?.mode !== 'radio';
  // An explicit visit to the radio section shows its controls even while a
  // song is loaded; the song keeps playing until the listener starts the radio.
  const radioRequested = useLocation().hash === '#radio';
  return <>
    {musicVisible && <Suspense fallback={null}><GlobalPlayer /></Suspense>}
    <RoutedRadioWidget controlsVisible={!musicVisible || radioRequested} switchControl={currentTrack && <Button
      variant="contained" size="small"
      sx={{ position: 'fixed', right: 12, bottom: `calc(${BOTTOM_DOCK_OFFSET} + 8px)`, zIndex: 'appBar' }}
      onClick={() => transport?.select(musicVisible ? 'radio' : 'music')}
    >{musicVisible ? 'Abrir radio' : 'Abrir cola musical'}</Button>} />
  </>;
}
