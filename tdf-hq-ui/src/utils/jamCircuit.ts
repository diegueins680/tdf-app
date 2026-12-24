export const jamCircuitPath = '/jams';
export const jamRegistrationPath = '/social/eventos/nuevo?circuito=jams';
export const jamCircuitName = 'Circuito de Jams';
/** Code of the event type a circuit jam starts with, when the catalog offers it. */
export const jamEventTypeCode = 'jam';

export function mentionsJamCircuit(text: string) {
  return /\bcircuito de jams\b/iu.test(text);
}
