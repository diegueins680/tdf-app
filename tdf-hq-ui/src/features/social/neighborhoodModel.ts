import { z } from 'zod';
export type Mode = 'artist' | 'collaborator';
export const preferenceSchema = z.object({
  style: z.string().max(64), offers: z.string().max(64), seeks: z.string().max(64), shareEdges: z.boolean(), useListening: z.boolean(),
});
const nodeSchema = z.object({
  partyId: z.number().int().safe().positive(), displayName: z.string(), edge: z.boolean(),
  fit: z.number().int().min(0).max(5), mutual: z.number().int().nonnegative(), genre: z.boolean(),
  listening: z.boolean(), skill: z.boolean(), following: z.boolean(), revision: z.number().int().safe().nonnegative(),
});
export const neighborhoodSchema = z.object({
  center: z.string(), preferences: preferenceSchema.nullable(), items: z.array(nodeSchema).max(20),
});
export type MusicPreferences = z.infer<typeof preferenceSchema>;
export type MusicNode = z.infer<typeof nodeSchema>;
export type Neighborhood = z.infer<typeof neighborhoodSchema>;
export const emptyPreferences: MusicPreferences = { style: '', seeks: '', offers: '', shareEdges: false, useListening: false };
export const route = (mode: Mode, center?: number) =>
  '/social/v2/neighborhood?mode=' + mode + (center ? '&center=' + center : '');
export function reason(node: MusicNode) {
  const reasons = [];
  if (node.skill) reasons.push('Ofrece el rol que buscas');
  if (node.genre) reasons.push('Coincide con tus estilos musicales');
  if (node.listening) reasons.push('Estilo de artistas que guardaste o escuchaste varias veces');
  if (node.mutual) reasons.push('Perfiles que ambos siguen: ' + node.mutual);
  return reasons.join(' · ') || 'Explora este perfil';
}

// Stable spherical coordinates per account; perspective projects the rotated
// point onto a square viewport. Musical fit sets its world-space radius.
export function project(node: MusicNode, yaw: number) {
  const azimuth = node.partyId * 2.399963229728653 + yaw;
  const height = 2 * ((node.partyId * 0.61803398875) % 1) - 1;
  const radius = 108 - 9 * node.fit;
  const ring = radius * Math.sqrt(1 - height * height);
  const depth = ring * Math.sin(azimuth);
  const scale = 300 / (300 - depth);
  return { x: 144 + ring * Math.cos(azimuth) * scale, y: 144 - radius * height * scale, scale, depth };
}
