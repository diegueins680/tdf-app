import type { Project } from '../../api/productions';

// PM-PROJECT-001: music formats need songs; events, contests and other projects may have none.
export const musicFormats = ['Sencillo', 'EP', 'Álbum'];
export const projectFormats = [...musicFormats, 'Evento', 'Concurso', 'Otro'];
// Stages run backwards from the final date: each stage ends where the next one starts.
export const projectTemplates: Record<string, { name: string; days: number }[]> = {
  'Producción musical': [
    { name: 'Preproducción', days: 1 }, { name: 'Grabación', days: 1 }, { name: 'Edición', days: 1 },
    { name: 'Mezcla', days: 1 }, { name: 'Masterización', days: 1 }, { name: 'Entrega', days: 0 },
  ],
  'Batalla de Bandas': [
    { name: 'Postulaciones', days: 30 }, { name: 'Preselección', days: 2 }, { name: 'Competencia de fans', days: 5 },
    { name: 'Anuncio del ganador', days: 4 }, { name: 'Grabación del premio', days: 10 },
  ],
  Evento: [
    { name: 'Confirmación de artistas', days: 14 }, { name: 'Promoción', days: 14 }, { name: 'Producción técnica', days: 7 },
    { name: 'Día del evento', days: 1 }, { name: 'Cierre y pagos', days: 3 },
  ],
};
// Who acts on a task without controlling the plan: the team, and guests on their own tasks.
export const actsOnOwnTasks = (role: Project['role']) => ['engineer', 'staff', 'guest'].includes(role);
