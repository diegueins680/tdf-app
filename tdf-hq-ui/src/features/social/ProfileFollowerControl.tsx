import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { Alert, Button, Stack } from '@mui/material';
import { SocialV2 } from '../../api/socialV2';
import { useSession } from '../../session/SessionContext';
import { retryUnlessNotFound } from '../../utils/notFoundError';

// SOCIAL-PRIVATE-PROFILE-001: the owner removes a follower from that follower's
// own profile. The account summary lists only the 50 most recent relationships,
// so an older follower is reached here. Renders nothing where the newer graph is
// off, and for anyone who does not follow the signed-in account.
export default function ProfileFollowerControl({ partyId, displayName }: {
  partyId: number; displayName: string;
}) {
  const { session } = useSession();
  const qc = useQueryClient();
  const root = ['social-v2', session?.partyId];
  const state = useQuery({
    queryKey: [...root, 'relationship', partyId],
    queryFn: () => SocialV2.relationship(partyId),
    enabled: Boolean(session?.partyId) && session?.partyId !== partyId,
    retry: retryUnlessNotFound,
  });
  const revision = state.data?.revision;
  const remove = useMutation({
    mutationFn: () => {
      if (revision === undefined) throw new Error('Relationship not loaded');
      return SocialV2.command(partyId, 'remove', revision, crypto.randomUUID());
    },
    // Removal revokes what the follower could read; drop cached social results.
    onSuccess: () => { void qc.resetQueries({ queryKey: root }); },
    onError: () => { void qc.invalidateQueries({ queryKey: root }); },
  });
  if (!state.data?.followedBy) return null;
  return <Stack spacing={1}>
    {remove.isError && <Alert severity="error">
      No se pudo quitar a este seguidor. Vuelve a intentarlo.
    </Alert>}
    <Button variant="outlined" disabled={remove.isPending} onClick={() => remove.mutate()}
      aria-label={`Quitar seguidor: ${displayName}`}>Quitar seguidor</Button>
  </Stack>;
}
