import { z } from 'zod';
export type Mode = 'artist' | 'collaborator';
export const preferenceSchema = z.object({
  style: z.string().max(64), offers: z.string().max(64), seeks: z.string().max(64), shareEdges: z.boolean(), useListening: z.boolean(),
});
const nodeSchema = z.object({
  partyId: z.number().int().safe().positive(), displayName: z.string(), edge: z.boolean(),
  fit: z.number().int().min(0).max(5), mutual: z.number().int().nonnegative(), genre: z.boolean(),
  listening: z.boolean(), skill: z.boolean(), following: z.boolean(), revision: z.number().int().safe().nonnegative(),
  // Absent from a server released before private profiles.
  private: z.boolean().optional(), followRequested: z.boolean().optional(),
});
export const neighborhoodSchema = z.object({
  center: z.string(), preferences: preferenceSchema.nullable(), items: z.array(nodeSchema).max(20),
});
export type MusicPreferences = z.infer<typeof preferenceSchema>;
export type MusicNode = z.infer<typeof nodeSchema>;
export type Neighborhood = z.infer<typeof neighborhoodSchema>;
// A follow of a private profile waits for its owner, so the button says so.
export const followLabel = (node: MusicNode, name: string) =>
  node.following ? `Siguiendo ${name}`
    : node.followRequested ? `Solicitud enviada a ${name}`
    : node.private ? `Solicitar seguir a ${name}` : `Seguir ${name}`;
export const route = (mode: Mode, center?: number) =>
  '/social/v2/neighborhood?mode=' + mode + (center ? '&center=' + center : '');
