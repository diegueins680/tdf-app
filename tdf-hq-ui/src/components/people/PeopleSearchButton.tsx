import { lazy, Suspense, useState } from 'react';
import { IconButton, Tooltip } from '@mui/material';
import PersonSearchIcon from '@mui/icons-material/PersonSearch';
import { useSession } from '../../session/SessionContext';

// The search itself loads when it is first opened, so the headers that carry
// this button on every screen stay as light as they were.
const PeopleSearchDialog = lazy(() =>
  import('./PeopleSearch').then((module) => ({ default: module.PeopleSearchDialog })));

/**
 * Header entry to people search (COMMUNITY-PEOPLE-SEARCH-001). Both headers
 * render it, so a signed-in person reaches the search from every screen.
 */
export default function PeopleSearchButton() {
  const { session } = useSession();
  const [open, setOpen] = useState(false);
  if (!session?.partyId) return null;
  return (
    <>
      <Tooltip title="Buscar personas">
        <IconButton
          onClick={() => setOpen(true)}
          aria-label="Buscar personas"
          aria-haspopup="dialog"
          sx={{ minWidth: 44, minHeight: 44 }}
        >
          <PersonSearchIcon />
        </IconButton>
      </Tooltip>
      {open && (
        <Suspense fallback={null}>
          <PeopleSearchDialog viewerPartyId={session.partyId} open onClose={() => setOpen(false)} />
        </Suspense>
      )}
    </>
  );
}
