import { readFileSync } from 'node:fs';
import { join } from 'node:path';
import {
  buildEventSignupPath,
  buildLoginRedirectPath,
  COMMUNITY_LANDING_PATH,
  defaultLandingPath,
  normalizeOnboardingIntent,
  pickLandingPath,
  buildArtistInvitationLink,
  readArtistInvitation,
  readSafeRedirectPath,
  readOnboardingIntent,
  resolvePostAuthPath,
  sanitizeRedirectPath,
} from './loginRouting';
import { canAccessPath } from './accessControl';

describe('pickLandingPath', () => {
  it('sends interns to the internships panel when the backend session publishes that access', () => {
    expect(pickLandingPath(['Intern'], ['internships'])).toBe('/practicas');
  });

  it('routes strict admins to account management without forcing broader admin-module roles there', () => {
    expect(pickLandingPath(['Admin'], ['admin'])).toBe('/configuracion/roles-permisos');
    expect(pickLandingPath(['Webmaster'], ['admin', 'crm'])).toBe('/crm/contactos');
    expect(pickLandingPath(['customer'], ['internships'])).toBe('/fans');
  });

  it('does not land synthetic school-only sessions on routes the backend would reject', () => {
    expect(pickLandingPath([], ['school'])).toBe('/inicio');
  });

  it('keeps package-only sessions on public destinations', () => {
    expect(pickLandingPath(['customer'], ['packages'])).toBe('/fans');
  });

  it('does not route public music-industry roles into staff panels without explicit modules', () => {
    expect(pickLandingPath(['TourManager'])).toBe('/inicio');
    expect(pickLandingPath(['LabelRep'])).toBe('/inicio');
    expect(pickLandingPath(['TourManager'], ['crm'])).toBe('/crm/contactos');
  });

  it('always returns a route the same session can actually access', () => {
    const rolesUniverse = [
      'admin',
      'manager',
      'studio manager',
      'reception',
      'teacher',
      'artist',
      'artista',
      'maintenance',
      'intern',
      'fan',
      'customer',
      'tourmanager',
      'labelrep',
      'stagemanager',
    ] as const;
    const moduleUniverse = [
      'admin',
      'crm',
      'scheduling',
      'school',
      'invoicing',
      'packages',
      'ops',
      'label',
      'internships',
    ] as const;

    const subsetsUpToTwo = <T,>(values: readonly T[]): T[][] => {
      const combos: T[][] = [[]];
      values.forEach((value, index) => {
        combos.push([value]);
        values.slice(index + 1).forEach((other) => {
          combos.push([value, other]);
        });
      });
      return combos;
    };

    const failures: { roles: string[]; modules: string[]; path: string }[] = [];

    subsetsUpToTwo(rolesUniverse).forEach((roles) => {
      subsetsUpToTwo(moduleUniverse).forEach((modules) => {
        const path = pickLandingPath(roles, modules);
        if (!canAccessPath(path, roles, modules)) {
          failures.push({ roles: [...roles], modules: [...modules], path });
        }
      });
    });

    expect(failures).toEqual([]);
  });
});

describe('Comunidad default landing and return-path intent', () => {
  it.each([
    [['customer'], []],
    [['fan'], []],
    [['artist'], []],
    [[], []],
  ])('lands %j on Comunidad when there is no intent or return path', (roles, modules) => {
    expect(resolvePostAuthPath(null, roles, modules, null)).toBe(COMMUNITY_LANDING_PATH);
    expect(COMMUNITY_LANDING_PATH).toBe('/fans');
  });

  it('lands team accounts on their workspace when there is no intent or return path', () => {
    expect(resolvePostAuthPath(null, ['Admin'], ['admin'], null)).toBe('/configuracion/roles-permisos');
    expect(resolvePostAuthPath(null, ['Manager'], ['scheduling', 'crm'], null)).toBe('/estudio/calendario');
    expect(resolvePostAuthPath(null, ['Accounting'], ['invoicing'], null)).toBe('/finanzas/pagos');
    // A team role with no workspace it can open stays signed-in territory, not the guest start page.
    expect(pickLandingPath(['Teacher'], [])).toBe('/inicio');
    expect(defaultLandingPath(['Teacher'], [])).toBe('/fans');
    expect(defaultLandingPath(['Customer', 'Fan'], ['scheduling'])).toBe('/fans');
    expect(defaultLandingPath(undefined)).toBe('/fans');
  });

  it('keeps a safe return path ahead of the team workspace', () => {
    expect(resolvePostAuthPath(null, ['Admin'], ['admin'], '/marketplace?listing=12')).toBe('/marketplace?listing=12');
    expect(resolvePostAuthPath(null, ['Admin'], ['admin'], '//evil.example')).toBe('/configuracion/roles-permisos');
  });

  it('returns to the interrupted public action instead of Comunidad', () => {
    expect(resolvePostAuthPath(null, ['customer'], [], '/curso/produccion-musical?inscribirme=1'))
      .toBe('/curso/produccion-musical?inscribirme=1');
    expect(resolvePostAuthPath(null, ['customer'], [], '/marketplace?listing=12')).toBe('/marketplace?listing=12');
    expect(resolvePostAuthPath(null, ['customer'], [], '/eventos/141')).toBe('/eventos/141');
  });

  it.each([
    'https://evil.example/phish',
    '//evil.example/phish',
    '/\\evil.example',
    'javascript:alert(1)',
    '/login?redirect=/fans',
    ' ',
  ])('rejects unsafe return path %j and falls back to Comunidad', (target) => {
    expect(resolvePostAuthPath(null, ['customer'], [], target)).toBe(COMMUNITY_LANDING_PATH);
  });

  it('reads returnTo as an alias of redirect with the same validation', () => {
    expect(readSafeRedirectPath('?returnTo=%2Fcurso%2Fx%3Finscribirme%3D1')).toBe('/curso/x?inscribirme=1');
    expect(readSafeRedirectPath('?returnTo=https%3A%2F%2Fevil.example')).toBeNull();
    expect(readSafeRedirectPath('?redirect=%2Ffans&returnTo=%2Fmarketplace')).toBe('/fans');
  });
});

describe('onboarding intent routing', () => {
  it('accepts explicit intents and legacy role campaign links without treating them as permissions', () => {
    expect(readOnboardingIntent('?intent=artist_profile')).toBe('artist_profile');
    expect(readOnboardingIntent('?roles=Fan')).toBe('follow_artists');
    expect(normalizeOnboardingIntent('Intern')).toBe('internships');
    expect(normalizeOnboardingIntent('Admin')).toBeNull();
  });

  it('reads only a personal invitation token, never a public campaign name', () => {
    const token = '3f2504e0-4f89-41d3-9a0c-0305e82c3301';
    expect(readArtistInvitation(`?intent=artist&invite=${token.toUpperCase()}`)).toBe(token);
    expect(readArtistInvitation(
      '?intent=artist&roles=Artista&utm_source=instagram&utm_medium=dm&utm_campaign=tu_escena_conectada_piloto',
    )).toBeNull();
    expect(readArtistInvitation('?intent=artist&invite=tu_escena_conectada_piloto')).toBeNull();
    expect(readArtistInvitation('?invite=00000000-0000-0000-0000-000000000000')).toBeNull();
    expect(readArtistInvitation('?invite=')).toBeNull();
  });

  it('builds a personal invitation link that round-trips its token', () => {
    const token = '3f2504e0-4f89-41d3-9a0c-0305e82c3301';
    const link = buildArtistInvitationLink('https://www.tdfrecords.net', token, 'tu_escena_conectada_piloto');
    const url = new URL(link);
    expect(url.pathname).toBe('/login');
    expect(url.searchParams.get('intent')).toBe('artist');
    expect(url.searchParams.get('utm_campaign')).toBe('tu_escena_conectada_piloto');
    expect(readArtistInvitation(url.search)).toBe(token);
  });

  it('honors a redirect only when the returned session can access it', () => {
    expect(resolvePostAuthPath('follow_artists', ['Customer'], [], '/fans')).toBe('/fans');
    expect(resolvePostAuthPath('follow_artists', ['Customer'], [], '/practicas')).toBe('/fans');
    expect(resolvePostAuthPath('events', ['Customer'], [], '/eventos/42')).toBe('/eventos/42');
  });

  it('routes artist intent to immediate creation and keeps internship requests', () => {
    expect(resolvePostAuthPath('artist_profile', ['Customer'])).toBe(
      '/artista/crear',
    );
    expect(resolvePostAuthPath('internships', ['Customer'])).toBe(
      '/solicitudes-acceso/nueva?feature=internships&action=view',
    );
    expect(resolvePostAuthPath('internships', ['Intern'], ['Internships'])).toBe('/practicas');
  });

  it('lands public learning and professional intents on a concrete first action', () => {
    const learningPath = resolvePostAuthPath('learning', ['Customer']);
    const professionalPath = resolvePostAuthPath('professional_tools', ['Customer']);

    expect(learningPath).toBe('/trials');
    expect(professionalPath).toBe('/herramientas/creador-musical');
    expect(canAccessPath(learningPath, ['Customer'], [])).toBe(true);
    expect(canAccessPath(professionalPath, ['Customer'], [])).toBe(true);
  });

  it('preserves an accessible task-specific redirect ahead of the professional fallback', () => {
    expect(resolvePostAuthPath(
      'professional_tools',
      ['Customer'],
      [],
      '/directorio/ana?resume=contact&profileId=profile-17',
    )).toBe('/directorio/ana?resume=contact&profileId=profile-17');
  });
});

describe('redirect helpers', () => {
  it('accepts local app paths with search and hash fragments', () => {
    expect(sanitizeRedirectPath('/fans?tab=artists#radio')).toBe('/fans?tab=artists#radio');
    expect(readSafeRedirectPath('?redirect=%2Freservar%3Froom%3Da%23slot-2')).toBe('/reservar?room=a#slot-2');
  });

  it('rejects malformed, external, and self-loop redirects', () => {
    expect(sanitizeRedirectPath(null)).toBeNull();
    expect(sanitizeRedirectPath('https://example.com')).toBeNull();
    expect(sanitizeRedirectPath('//example.com')).toBeNull();
    expect(sanitizeRedirectPath('/\\example.com')).toBeNull();
    expect(sanitizeRedirectPath('/eventos/42\nhttps://example.com')).toBeNull();
    expect(sanitizeRedirectPath('/eventos/42?token=secret&partyId=7')).toBe('/eventos/42');
    expect(sanitizeRedirectPath('/login?signup=1')).toBeNull();
    expect(readSafeRedirectPath('?redirect=%2Flogin%3Fsignup%3D1')).toBeNull();
  });

  it('builds login links that preserve a valid return path and drops invalid ones', () => {
    expect(buildLoginRedirectPath('/fans?tab=artists#radio')).toBe(
      '/login?redirect=%2Ffans%3Ftab%3Dartists%23radio',
    );
    expect(buildLoginRedirectPath('/login')).toBe('/login');
  });

  it('builds event invitation signup links that return to the public event', () => {
    expect(buildEventSignupPath(211)).toBe('/login?signup=1&intent=events&redirect=%2Feventos%2F211');
    expect(buildEventSignupPath('42')).toBe('/login?signup=1&intent=events&redirect=%2Feventos%2F42');
    expect(buildEventSignupPath('42?token=secret')).toBe('/login?signup=1&intent=events&redirect=%2Feventos%2F42');
  });
});

 it('defaults authentication to Comunidad while preserving safe deep links', () => {
   expect(resolvePostAuthPath(null, ['Admin'], ['admin'])).toBe('/configuracion/roles-permisos');
   expect(resolvePostAuthPath(null, ['Customer'], [], '/artista/42#music')).toBe('/artista/42#music');
   expect(resolvePostAuthPath(null, ['Customer'], [], '//evil.example')).toBe('/fans');
 });

it('never carries an administrator invitation fragment into a login URL for a public event', () => {
  const token = 'ab'.repeat(32);
  expect(sanitizeRedirectPath(`/eventos/141#admin=${token}`)).toBe('/eventos/141');
  expect(buildLoginRedirectPath(`/eventos/141#admin=${token}`)).toBe('/login?redirect=%2Feventos%2F141');
  // A just-created account without workspace modules still returns to the event page.
  expect(resolvePostAuthPath(null, ['Fan', 'Customer'], [], '/eventos/141')).toBe('/eventos/141');
});

// The exact query strings sent in "Tu Escena Conectada" invitations between
// August and November 2026. A just-created account holds only public roles, so
// each link must still land on a page that account can use.
describe('Tu Escena Conectada campaign links', () => {
  const UTM = '&utm_source=instagram&utm_medium=dm&utm_campaign=tu_escena_conectada_piloto&utm_content=artista_a';
  const NEW_ACCOUNT_ROLES = ['Customer'];
  const landing = (search: string, roles: readonly string[] = NEW_ACCOUNT_ROLES) =>
    resolvePostAuthPath(readOnboardingIntent(search), roles, [], readSafeRedirectPath(search));

  it.each([
    ['current artist link', `?signup=1&intent=artist_profile&roles=Artista&redirect=%2Fmi-artista${UTM}`],
    ['August artist link (pages.dev)', `?signup=1&intent=artist&roles=Artista&redirect=%2Fmi-artista${UTM}`],
    [
      'artist link with the underscores Instagram percent-encodes',
      '?signup=1&intent=artist%5Fprofile&roles=Artista&redirect=%2Fmi-artista'
        + '&utm%5Fsource=instagram&utm%5Fmedium=dm&utm%5Fcampaign=tu%5Fescena%5Fconectada%5Fpiloto&utm%5Fcontent=%5Fsedabe%5F',
    ],
  ])('takes a new account from the %s to artist profile creation', (_name, search) => {
    expect(readOnboardingIntent(search)).toBe('artist_profile');
    expect(landing(search)).toBe('/artista/crear');
    expect(canAccessPath(landing(search), NEW_ACCOUNT_ROLES, [])).toBe(true);
  });

  it('takes an account that already has the artist role to its profile editor', () => {
    const search = `?signup=1&intent=artist_profile&roles=Artista&redirect=%2Fmi-artista${UTM}`;
    expect(landing(search, ['Customer', 'Artist'])).toBe('/mi-artista');
  });

  it.each([
    ['general link', `?signup=1&redirect=%2Ffans${UTM}`],
    ['fan link', `?signup=1&intent=follow_artists&roles=Fan&redirect=%2Ffans${UTM}`],
    ['August fan link', `?signup=1&roles=Fan&redirect=%2Ffans${UTM}`],
    ['DJ link', `?signup=1&intent=professional_tools&roles=DJ&redirect=%2Ffans${UTM}`],
    ['producer link', `?signup=1&intent=professional_tools&roles=Producer&redirect=%2Ffans${UTM}`],
    ['August promoter link', `?signup=1&roles=Promotor&redirect=%2Ffans${UTM}`],
    ['August publicist link', `?signup=1&roles=Publicist&redirect=%2Ffans${UTM}`],
    ['August photographer link', `?signup=1&roles=Photographer&redirect=%2Ffans${UTM}`],
  ])('takes a new account from the %s to the community page', (_name, search) => {
    expect(landing(search)).toBe('/fans');
  });

  it('takes a new organiser account straight to event creation', () => {
    const search = `?signup=1&redirect=%2Fsocial%2Feventos%2Fnuevo${UTM}`;
    expect(readOnboardingIntent(search)).toBeNull();
    expect(landing(search)).toBe('/social/eventos/nuevo');
    expect(canAccessPath('/social/eventos/nuevo', NEW_ACCOUNT_ROLES, [])).toBe(true);
  });

  it('treats the roles parameter as a hint about intent, never as a role grant', () => {
    expect(readOnboardingIntent('?signup=1&roles=DJ')).toBe('professional_tools');
    expect(readOnboardingIntent('?signup=1&roles=Artista|DJ')).toBeNull();
  });

  // The addresses the campaign may send are published by the offer rules
  // (ops/hetzner/tu_escena_offer.py) together with the page each one promises.
  const published = JSON.parse(
    readFileSync(join(process.cwd(), '..', 'formal', 'campaign', 'offer-links.json'), 'utf8'),
  ) as { campaign: string; links: { name: string; label: string; address: string; landing: string }[] };

  it('publishes every segment of the offer', () => {
    expect(published.campaign).toBe('tu_escena_conectada_piloto');
    expect([...new Set(published.links.map((entry) => entry.name))].sort()).toEqual(
      ['aliado', 'artista', 'batalla', 'dj_productor', 'fan', 'historial_app', 'historial_cuenta', 'musico'],
    );
  });

  // The app guide and the contest page are public pages, not sign-up addresses.
  const publicPages = ['historial_app', 'batalla'];

  it.each(published.links.filter((entry) => !publicPages.includes(entry.name)).map((entry) => [entry.label, entry]))(
    'takes a new account from the published %s link to the page it was offered',
    (_label, entry) => {
      const url = new URL(entry.address);
      expect(`${url.origin}${url.pathname}`).toBe('https://www.tdfrecords.net/login');
      expect(url.searchParams.get('signup')).toBe('1');
      expect(landing(url.search)).toBe(entry.landing);
      expect(canAccessPath(entry.landing, NEW_ACCOUNT_ROLES, [])).toBe(true);
    },
  );

  it.each(published.links.filter((entry) => entry.name === 'batalla').map((entry) => [entry.label, entry]))(
    'opens the contest page from the published %s link and returns there after signing in',
    (_label, entry) => {
      const url = new URL(entry.address);
      expect(`${url.origin}${url.pathname}`).toBe('https://www.tdfrecords.net/concursos/batalla-de-bandas-2027');
      expect(url.pathname).toBe(entry.landing);
      expect([...url.searchParams.keys()]).toEqual(['utm_source', 'utm_medium', 'utm_campaign', 'utm_content']);
      expect(url.searchParams.get('utm_campaign')).toBe('batalla_de_bandas_2027');
      // The contest page offers its own login, which carries the page as the return path.
      expect(landing(`?redirect=${encodeURIComponent(entry.landing)}`)).toBe(entry.landing);
      expect(canAccessPath(entry.landing, NEW_ACCOUNT_ROLES, [])).toBe(true);
    },
  );

  it('takes a venue, collective or media outlet to the page where it creates its profile', () => {
    const ally = published.links.find((entry) => entry.name === 'aliado');
    expect(ally?.landing).toBe('/mis-clasificados');
    expect(readOnboardingIntent(new URL(ally?.address ?? '').search)).toBeNull();
  });
});
