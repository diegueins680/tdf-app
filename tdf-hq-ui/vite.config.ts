import { defineConfig } from 'vite';
import react from '@vitejs/plugin-react';
import { execSync } from 'node:child_process';
import { createRequire } from 'node:module';
import path from 'node:path';
import packageJson from './package.json';

function resolveGitSha() {
  const envKeys = [
    'VITE_UI_COMMIT',
    'SOURCE_COMMIT',
    'SOURCE_VERSION',
    'GIT_SHA',
  ];

  for (const key of envKeys) {
    const value = process.env[key];
    if (value && value.trim().length > 0) {
      return value.trim();
    }
  }

  try {
    return execSync('git rev-parse HEAD').toString().trim();
  } catch {
    return 'dev';
  }
}

const uiCommit = resolveGitSha();
const uiVersion = packageJson.version ?? '0.0.0';
const require = createRequire(import.meta.url);
const muiMaterialRoot = path.dirname(require.resolve('@mui/material/package.json'));
const muiSystemRoot = (() => {
  try {
    return path.dirname(
      require.resolve('@mui/system/package.json', { paths: [muiMaterialRoot] }),
    );
  } catch {
    return path.dirname(require.resolve('@mui/system/package.json'));
  }
})();
const muiMaterialSubpathRegex = /^@mui\/material\/(.*)$/;
const muiMaterialSubpathReplacement = `${muiMaterialRoot}/$1/index.js`;
const muiSystemEntry = `${muiSystemRoot}/index.js`;
const muiSystemExactRegex = /^@mui\/system$/;
const muiSystemSubpathRegex = /^@mui\/system\/(.*)$/;
const muiSystemSubpathReplacement = `${muiSystemRoot}/$1/index.js`;

export default defineConfig({
  plugins: [react()],
  server: { port: 5173, host: true },
  resolve: {
    dedupe: ['react', 'react-dom'],
    alias: [
      // Ensure Vite resolves MUI deep imports to their ESM entry points.
      { find: muiMaterialSubpathRegex, replacement: muiMaterialSubpathReplacement },
      { find: muiSystemExactRegex, replacement: muiSystemEntry },
      { find: muiSystemSubpathRegex, replacement: muiSystemSubpathReplacement },
    ],
  },
  build: {
    chunkSizeWarningLimit: 500,
    rollupOptions: {
      output: {
        manualChunks(id) {
          if (!id.includes('node_modules')) {
            // Route modules already use dynamic imports. Assigning every page
            // to a manual chunk creates cross-route edges that Rollup then
            // module-preloads on the public entry, defeating lazy loading.
            return;
          }
          // React core — match the exact package dirs so react-router /
          // react-i18next / react-hook-form don't get swept in here.
          if (
            /\/node_modules\/(react|react-dom|scheduler|react-is)\//.test(id)
          ) {
            return 'react-vendor';
          }
          if (id.includes('react-router')) return 'router';
          if (id.includes('@tanstack')) return 'tanstack';
          if (id.includes('@fullcalendar/')) return 'fullcalendar';
          // Analytics is initialized after the application has rendered. Keep
          // its SDK out of the catch-all vendor chunk so it is not preloaded
          // on public routes before analytics is configured.
          if (id.includes('/node_modules/posthog-js/')) return 'analytics';
          // Let Rollup place icons with their consumers. A manual shared icon
          // chunk pulls icons used only by lazy routes into the initial graph
          // as soon as an eagerly loaded shell component imports any icon.
          if (id.includes('@mui/icons-material')) return;
          if (id.includes('@mui/x-date-pickers')) return 'mui-x';
          // MUI core + its Emotion styling engine + the small runtime helpers
          // MUI/Emotion pull in (clsx, popper, transition-group, etc.). Keep
          // them together so the `mui` chunk has no outgoing edge into the
          // catch-all `vendor` chunk — otherwise Rollup emits a circular
          // chunk (mui -> vendor -> mui) that hurts load ordering.
          if (
            id.includes('@mui/material')
            || id.includes('@mui/system')
            || id.includes('@mui/base')
            || id.includes('@mui/utils')
            || id.includes('@mui/private-theming')
            || id.includes('@mui/styled-engine')
            || id.includes('@emotion/')
            || id.includes('/node_modules/clsx/')
            || id.includes('/node_modules/@popperjs/')
            || id.includes('/node_modules/react-transition-group/')
            || id.includes('/node_modules/dom-helpers/')
            || id.includes('/node_modules/hoist-non-react-statics/')
            // Shared low-level runtime MUI/Emotion lean on. Co-locating here
            // (rather than the catch-all `vendor`) removes the only remaining
            // mui -> vendor edge, breaking the circular chunk. Other chunks
            // that also use these just gain a one-way edge into `mui`, which
            // is loaded on every route anyway.
            || id.includes('/node_modules/@babel/runtime/')
            || id.includes('/node_modules/prop-types/')
            || id.includes('/node_modules/stylis/')
          ) {
            return 'mui';
          }
          // Libraries used only by lazy routes. Left in the catch-all `vendor`
          // chunk they are downloaded on every first visit, including the 404
          // page; named chunks load with the routes that import them.
          if (
            /\/node_modules\/(react-markdown|remark-[^/]+|rehype-[^/]+|micromark[^/]*|mdast-util-[^/]+|hast-util-[^/]+|unist-util-[^/]+|unified|vfile[^/]*|property-information|markdown-table|html-url-attributes|trim-lines|trough|bail|zwitch|longest-streak|ccount|decode-named-character-reference|character-entities[^/]*|space-separated-tokens|comma-separated-tokens|style-to-object|style-to-js|inline-style-parser|estree-util-is-identifier-name)\//.test(id)
          ) {
            return 'markdown';
          }
          if (/\/node_modules\/(react-hook-form|@hookform)\//.test(id)) return 'forms';
          if (id.includes('/node_modules/@stripe/')) return 'stripe';
          if (/\/node_modules\/(react-redux|redux|use-memo-one|raf-schd|css-box-model|tiny-invariant)\//.test(id)) return 'dnd';
          if (id.includes('/node_modules/preact/')) return 'fullcalendar';
          if (id.includes('@hello-pangea/dnd')) return 'dnd';
          if (id.includes('luxon')) return 'luxon';
          if (id.includes('qrcode')) return 'qrcode';
          // The check-in scanner loads its QR decoder on demand; keep it out of `vendor`.
          if (id.includes('/node_modules/jsqr/')) return 'jsqr';
          // Validation belongs to lazy route/API consumers, not the eager shared
          // vendor bundle. Keep the full validators; load them with their routes.
          if (id.includes('/node_modules/zod/')) return 'zod';
          return 'vendor';
        },
      },
    },
  },
  optimizeDeps: {
    include: ['react', 'react-dom'],
  },
  define: {
    __APP_COMMIT__: JSON.stringify(uiCommit),
    __APP_VERSION__: JSON.stringify(uiVersion),
  },
});
