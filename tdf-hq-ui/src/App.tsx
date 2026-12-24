import NavigationScrollRestoration from './routes/NavigationScrollRestoration';
import { Suspense } from 'react';
import { useLocation } from 'react-router-dom';

import AppErrorBoundary from './routes/AppErrorBoundary';
import RouteLoadingFallback from './routes/RouteLoadingFallback';
import PlatformPlayer from './components/PlatformPlayer';
import OnboardingRecovery from './session/OnboardingRecovery';
import { lazyWithReload } from './utils/lazyWithReload';
import { useEdgeMetadataReset } from './hooks/useEdgeMetadataReset';

const AppRoutes = lazyWithReload(() => import('./routes/AppRoutes'));

export default function App() {
  const location = useLocation();
  useEdgeMetadataReset();
  return (
    <AppErrorBoundary resetKey={location.pathname}>
      {/* The session-owned player outlives route and query-cache transitions. */}
      <NavigationScrollRestoration />
      <OnboardingRecovery />
      <Suspense fallback={<RouteLoadingFallback />}>
        <AppRoutes />
      </Suspense>
      <PlatformPlayer />
    </AppErrorBoundary>
  );
}
