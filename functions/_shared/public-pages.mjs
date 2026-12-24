// Static pages in tdf-hq-ui/public. Every fixed page links them in the HTML that is
// readable without JavaScript: payment processors review a shop for its terms,
// its privacy policy and a way to contact it.
export const LEGAL_LINKS = [
  { path: '/terminos-y-condiciones', label: 'Términos y Condiciones' },
  { path: '/politica-de-privacidad', label: 'Política de Privacidad' },
  { path: '/contacto', label: 'Contacto' },
];

// Titles match what each page sets for itself in the browser.
const home = {
  title: 'Conciertos, artistas y música en Ecuador',
  description: 'Agenda de conciertos, perfiles de artistas, estudios y servicios musicales en Ecuador. Compra entradas, descubre música y publica tu perfil en TDF Records.',
  path: '/inicio',
  structuredData: {
    '@context': 'https://schema.org',
    '@graph': [
      {
        '@type': 'Organization',
        '@id': 'https://www.tdfrecords.net/#organization',
        name: 'TDF Records',
        url: 'https://www.tdfrecords.net/inicio',
        logo: 'https://www.tdfrecords.net/tdf-app-icon-1024.png',
        sameAs: ['https://www.instagram.com/tdf.records.label/'],
        email: 'info@tdfrecords.net',
        address: { '@type': 'PostalAddress', streetAddress: 'Félix Oralabal N45-55', addressLocality: 'Quito', addressCountry: 'EC' },
        contactPoint: { '@type': 'ContactPoint', contactType: 'customer service', email: 'info@tdfrecords.net', telephone: '+593984755301', availableLanguage: ['es', 'en'] },
      },
      {
        '@type': 'WebSite',
        name: 'TDF Records',
        url: 'https://www.tdfrecords.net/',
        inLanguage: 'es',
        publisher: { '@id': 'https://www.tdfrecords.net/#organization' },
      },
    ],
  },
  links: [
    { path: '/social/eventos', label: 'Próximos eventos' },
    { path: '/jams', label: 'Circuito de Jams' },
    { path: '/buscar', label: 'Directorio musical' },
    { path: '/tdf', label: 'TDF Records: estudio, escuela y comunidad' },
    { path: '/reservar', label: 'Reservar el estudio' },
  ],
};

const pages = {
  '/': home,
  '/inicio': home,
  '/buscar': {
    title: 'Directorio y clasificados musicales',
    description: 'Encuentra músicos, profesionales, bandas, servicios, eventos, venues y oportunidades por ciudad en Ecuador y Latinoamérica.',
  },
  '/social/eventos': {
    title: 'Próximos eventos',
    description: 'Agenda de conciertos, jams y eventos en Ecuador, con fechas, lugares y entradas. Sin necesidad de crear una cuenta.',
  },
  '/jams': {
    title: 'Circuito de Jams',
    description: 'Próximas jams abiertas a músicos y público. ¿Tienes un espacio? Registra tu jam.',
  },
  '/tdf': {
    title: 'Estudio, escuela y comunidad',
    description: 'Conoce TDF Records: estudio de grabación en Quito, escuela de música y comunidad de artistas.',
  },
  '/comercio': {
    title: 'Servicios TDF',
    description: 'Servicios de TDF Records para proyectos musicales: qué puedes comprar hoy, qué requiere cotización y qué sigue en piloto.',
  },
  '/distribucion': {
    title: 'Distribución musical',
    description: 'Piloto de distribución musical de TDF Records: prepara los metadatos, los archivos y los derechos de tu lanzamiento.',
  },
  '/reservar': {
    title: 'Reservar una sesión',
    description: 'Reserva una sesión de estudio, clase o servicio en TDF Records.',
  },
  '/mezcla-mastering': {
    title: 'Mezcla y Masterización',
    description: 'Servicios profesionales de mezcla y masterización en TDF Records.',
  },
  '/trials': {
    title: 'Clase de prueba',
    description: 'Solicita una clase de prueba en la Escuela TDF: elige la materia y un horario, y te contactamos para agendar.',
  },
  '/records': {
    title: 'Lanzamientos y sesiones',
    description: 'Lanzamientos, videos y sesiones en vivo de TDF Records.',
  },
  '/marketplace': {
    title: 'Marketplace',
    description: 'Descubre equipos, instrumentos y servicios disponibles en TDF Records.',
  },
  '/fans': {
    title: 'Comunidad',
    description: 'Descubre artistas, síguelos y únete a sus comunidades en TDF Records.',
  },
  '/domo-del-pululahua': {
    title: 'Domo del Pululahua',
    description: 'Solicita una cotización para eventos, música y experiencias en el Domo del Pululahua.',
  },
};

export function publicPage(pathname) {
  const path = pathname === '/' ? pathname : pathname.replace(/\/+$/, '');
  if (!Object.hasOwn(pages, path)) return null;
  const page = pages[path];
  return { path, ...page, links: [...(page.links ?? []), ...LEGAL_LINKS] };
}

// Sign-in, payment, order and token pages: useful to one person, never a search result.
const PRIVATE_PAGE = /^\/(?:login|reset|mis-entradas|mis-clasificados|pagos|reservas|oauth|inventario|apelaciones|cuenta|whatsapp|conversacion|inscripcion)(?:\/|$)|\/(?:orden|entrada|pedido|carrito|cotizaciones)(?:\/|$)|\/pago-datafast\/?$/;

export function isPrivatePage(pathname) {
  return PRIVATE_PAGE.test(pathname);
}
