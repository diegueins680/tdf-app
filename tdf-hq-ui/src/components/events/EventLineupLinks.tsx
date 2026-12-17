import { Button, Stack, Typography } from '@mui/material';
import { useQuery } from '@tanstack/react-query';

import { Fans } from '../../api/fans';
import { SocialEventsAPI } from '../../api/socialEvents';
import { buildArtistPublicPath, canonicalArtistPartyId } from '../../utils/artistIdentity';

interface Props {
  eventId: string;
  viewer: string;
  english: boolean;
}

/** Resolve the public artist by Party ID. Imported lineup IDs alone are not fan profiles. */
export default function EventLineupLinks({ eventId, viewer, english }: Props) {
  const lineup = useQuery({
    queryKey: ['rsvp-lineup', viewer, eventId],
    retry: false,
    gcTime: 0,
    queryFn: async () => {
      const event = await SocialEventsAPI.getEvent(eventId);
      if (event.eventId !== eventId || !event.eventIsPublic || !event.eventPublicListable || !event.eventRsvpEligible) return [];
      const parties = new Set<number>();
      for (const artist of event.eventArtists) {
        const id = canonicalArtistPartyId(artist.artistPartyId);
        if (id && String(id) !== viewer) parties.add(id);
      }
      // Bound the extra reads even for festival lineups. A missing public
      // profile shouldn't prevent visitors reaching other artists.
      const profiles = await Promise.allSettled([...parties].slice(0, 3).map(async (id) => {
        const profile = await Fans.getPublicArtist(id);
        const href = buildArtistPublicPath(id);
        if (profile.apArtistId !== id || !href || !profile.apDisplayName?.trim()) return null;
        return { href, name: profile.apDisplayName };
      }));
      return profiles.flatMap((item) => item.status === 'fulfilled' && item.value ? [item.value] : []);
    },
  });
  if (!lineup.isSuccess || !lineup.data.length) return null;

  return <Stack spacing={0.5}>
    <Typography variant="subtitle2">{english ? 'Explore artists from this event' : 'Conoce a los artistas del evento'}</Typography>
    <Stack direction="row" gap={1} flexWrap="wrap">
      {lineup.data.map(({ href, name }) => <Button key={href} href={href} variant="outlined" size="small"
        sx={{ overflowWrap: 'anywhere' }}>{name}</Button>)}
    </Stack>
  </Stack>;
}
