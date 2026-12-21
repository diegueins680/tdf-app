import { Suspense } from 'react';
import { Routes } from 'react-router-dom';

import RouteLoadingFallback from '../routes/RouteLoadingFallback';
import { renderProtectedRoutes } from '../routes/protectedRoutes';
import { renderPublicRoutes } from '../routes/publicRoutes';
import { PlayerProvider } from './PlayerProvider';
import PlatformPlayer from '../components/PlatformPlayer';

export default function PlayerShell() {
  return (
    <PlayerProvider>
      <Suspense fallback={<RouteLoadingFallback />}>
        <Routes>
          {renderPublicRoutes()}
          {renderProtectedRoutes()}
        </Routes>
      </Suspense>
      <PlatformPlayer />
    </PlayerProvider>
  );
}
