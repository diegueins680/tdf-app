import original from '../../playwright.config.mjs';

const baseURL = 'http://127.0.0.1:4188';

export default {
  ...original,
  testDir: '.',
  testMatch: 'capture.spec.mjs',
  use: { ...original.use, baseURL },
  projects: original.projects.filter(project => ['chromium-desktop', 'chromium-phone'].includes(project.name)),
  webServer: {
    cwd: new URL('../../', import.meta.url).pathname,
    command: 'npm run preview --workspace=tdf-hq-ui -- --host 127.0.0.1 --port 4188 --strictPort',
    url: baseURL + '/inicio',
    reuseExistingServer: false,
  },
};
