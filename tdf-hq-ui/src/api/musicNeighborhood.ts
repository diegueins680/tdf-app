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
export const route = (mode: Mode, center?: number) =>
  '/social/v2/neighborhood?mode=' + mode + (center ? '&center=' + center : '');
