import { Suspense, useContext } from 'react';
import { Button } from '@mui/material';
import RoutedRadioWidget from '../components/RoutedRadioWidget';
import { BOTTOM_DOCK_OFFSET } from '../utils/bottomDock';
import { lazyWithReload } from '../utils/lazyWithReload';
import { AudioTransport } from './audioTransport';
import { usePlayer } from './PlayerProvider';

const GlobalPlayer = lazyWithReload(() => import('./GlobalPlayer'));

export default function PlatformPlayer() {
  const { currentTrack } = usePlayer();
  const transport = useContext(AudioTransport);
  const musicVisible = Boolean(currentTrack) && transport?.mode !== 'radio';
  return <>
    {musicVisible && <Suspense fallback={null}><GlobalPlayer /></Suspense>}
    <RoutedRadioWidget controlsVisible={!musicVisible} switchControl={currentTrack && <Button
      variant="contained" size="small"
      sx={{ position: 'fixed', right: 12, bottom: `calc(${BOTTOM_DOCK_OFFSET} + 8px)`, zIndex: 'appBar' }}
      onClick={() => transport?.select(musicVisible ? 'radio' : 'music')}
    >{musicVisible ? 'Abrir radio' : 'Abrir cola musical'}</Button>} />
  </>;
}
