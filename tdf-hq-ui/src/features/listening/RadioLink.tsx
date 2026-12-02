import { Button } from '@mui/material';
import { Link } from 'react-router-dom';
import { getActiveSession } from '../../session/SessionContext';
import { buildLoginRedirectPath } from '../../utils/loginRouting';

export function RadioLink() {
  const target = '/inicio#radio';
  const signedIn = Boolean(getActiveSession());
  return <Button component={Link} to={signedIn ? target : buildLoginRedirectPath(target)} size="small">
    {signedIn ? 'Abrir radio' : 'Inicia sesión para escuchar la radio'}
  </Button>;
}
