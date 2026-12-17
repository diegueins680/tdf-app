import { useState } from 'react';
import { useMutation, useQuery } from '@tanstack/react-query';
import { Alert, Button, Stack } from '@mui/material';
import { editorialPublication } from '../../api/eventResearch';
import { getAuthSessionEpoch } from '../../auth/authEvents';

export default function EditorialPublication({ id, scope, onPublished }: { id: string; scope: string; onPublished: () => void }) {
  const [confirmation, setConfirmation] = useState<number | null>(null);
  const approval = useQuery({ queryKey: ['editorial-approval', scope], queryFn: () => editorialPublication.preview(id), retry: false });
  const publish = useMutation({
    mutationFn: () => {
      if (confirmation !== getAuthSessionEpoch()) throw new Error('La sesión cambió.');
      return editorialPublication.publish(id);
    },
    onSuccess: onPublished,
  });
  if (!approval.data) return null;
  return <Stack spacing={1}>
    {publish.isError && <Alert severity="error">No se pudo confirmar la aprobación para esta ficha.</Alert>}
    {confirmation === null
      ? <Button onClick={() => setConfirmation(getAuthSessionEpoch())}>Publicar en la agenda</Button>
      : <><Alert severity="info">Se conservarán el afiche y el vendedor externo. La venta TDF seguirá deshabilitada.</Alert>
        <Button disabled={publish.isPending} onClick={() => publish.mutate()}>Confirmar publicación</Button>
        <Button disabled={publish.isPending} onClick={() => setConfirmation(null)}>Cancelar</Button></>}
  </Stack>;
}
