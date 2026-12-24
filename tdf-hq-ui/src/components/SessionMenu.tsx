import { useState } from 'react';
import { Avatar, Divider, IconButton, Menu, MenuItem, Stack, Tooltip, Typography } from '@mui/material';
import LogoutIcon from '@mui/icons-material/Logout';
import type { MouseEvent } from 'react';
import { useNavigate } from 'react-router-dom';
import { useQuery } from '@tanstack/react-query';
import { Fans } from '../api/fans';
import { useSession } from '../session/SessionContext';
import { useTranslation } from 'react-i18next';
import { useMobileTelemetry } from '../mobile/telemetry';
import { useMerchSellerAccess } from '../hooks/useMerchSellerAccess';
import { canAccessPath } from '../utils/accessControl';
import { roleListLabel } from '../utils/accessLabels';
import AccountDialog from './AccountDialog';
import { SELLER_STORE_LABEL, SELLER_STORE_PATH } from './sidebarMenuRules';

export default function SessionMenu() {
  const { session, logout } = useSession();
  const { t } = useTranslation();
  const navigate = useNavigate();
  const [anchorEl, setAnchorEl] = useState<HTMLElement | null>(null);
  const [accountOpen, setAccountOpen] = useState(false);
  const trackMobile = useMobileTelemetry('settings');
  const viewerId = session?.partyId ?? null;
  // The profile API serves Fan and Customer accounts; other accounts keep the initial.
  const hasFanProfileAccess = (session?.roles ?? []).some((role) => role === 'fan' || role === 'customer');
  // Same query as the profile editor, so a saved photo shows here at once. A
  // Google-connected account without a photo gets its Google picture on sign-in.
  const profile = useQuery({
    queryKey: ['fan-profile', viewerId],
    queryFn: Fans.getProfile,
    enabled: viewerId !== null && hasFanProfileAccess,
    staleTime: 60_000,
    retry: false,
  });

  // An account with a merch store or a redeemed merchant invitation keeps a way
  // back to its store on every page, including the public ones without a sidebar.
  const hasSellerStore = useMerchSellerAccess();

  if (!session) {
    return null;
  }

  const handleOpen = (event: MouseEvent<HTMLElement>) => {
    setAnchorEl(event.currentTarget);
  };

  const handleClose = () => {
    setAnchorEl(null);
  };

  const handleLogout = () => {
    logout();
    setAnchorEl(null);
    navigate('/login', { replace: true });
  };

  const initials = session.displayName?.charAt(0).toUpperCase() || session.username.charAt(0).toUpperCase();
  const ownProfile = profile.data?.fpArtistId === viewerId ? profile.data : undefined;
  const avatarUrl = ownProfile?.fpAvatarUrl?.trim() ?? '';
  const roles = Array.isArray(session.roles) ? session.roles : [];
  const rolesLabel = roleListLabel(roles) || t('sessionMenu.noRoles');
  // Help, legal and account pages live here instead of in the sidebar (audit decision D17).
  // The two public pages (WhatsApp preferences, account deletion) are offered to every account.
  const helpLink = (to: string, label: string, publicPage = false) => (
    publicPage || canAccessPath(to, session.roles, session.modules, session.featureFlags) ? [{ to, label }] : []
  );
  const helpLinks = [
    ...helpLink('/manual', 'sessionMenu.manual'),
    ...helpLink('/docs', 'sessionMenu.docs'),
    ...helpLink('/acerca', 'sessionMenu.about'),
    ...helpLink('/seguridad', 'sessionMenu.security'),
    ...helpLink('/whatsapp/consentimiento', 'sessionMenu.whatsapp', true),
    ...helpLink('/cuenta/eliminar', 'sessionMenu.deleteAccount', true),
  ];

  return (
    <>
      <Tooltip title={session.displayName} placement="bottom">
        <IconButton color="inherit" onClick={handleOpen} size="small" aria-label={t('sessionMenu.open')} sx={{ minWidth: 44, minHeight: 44 }}>
          <Avatar
            src={avatarUrl || undefined}
            alt={session.displayName ?? session.username}
            slotProps={{ img: { referrerPolicy: 'no-referrer' } }}
            sx={{ width: 32, height: 32, fontSize: 16 }}
          >
            {initials}
          </Avatar>
        </IconButton>
      </Tooltip>
      <Menu
        anchorEl={anchorEl}
        open={Boolean(anchorEl)}
        onClose={handleClose}
        anchorOrigin={{ vertical: 'bottom', horizontal: 'right' }}
        transformOrigin={{ vertical: 'top', horizontal: 'right' }}
        MenuListProps={{ 'aria-label': 'Menú de sesión' }}
      >
        <MenuItem disabled>
          <Stack spacing={0.5}>
            <Typography variant="subtitle2">{session.displayName}</Typography>
            <Typography variant="body2" color="text.secondary">{rolesLabel}</Typography>
          </Stack>
        </MenuItem>
        <Divider sx={{ my: 0.5 }} />
        <MenuItem onClick={() => { handleClose(); setAccountOpen(true); }}>{t('sessionMenu.account')}</MenuItem>
        {hasSellerStore && canAccessPath(SELLER_STORE_PATH, session.roles, session.modules, session.featureFlags) && (
          <MenuItem onClick={() => { handleClose(); navigate(SELLER_STORE_PATH); }}>{SELLER_STORE_LABEL}</MenuItem>
        )}
        <MenuItem onClick={() => { handleClose(); trackMobile('mobile_testing_interest_clicked'); navigate('/app?surface=settings'); }}>{t('app.menu')}</MenuItem>
        <Divider sx={{ my: 0.5 }} />
        <Typography component="li" role="presentation" variant="caption" color="text.secondary" sx={{ display: 'block', px: 2, py: 0.5 }}>
          {t('sessionMenu.help')}
        </Typography>
        {helpLinks.map((link) => (
          <MenuItem key={link.to} onClick={() => { handleClose(); navigate(link.to); }}>{t(link.label)}</MenuItem>
        ))}
        <Divider sx={{ my: 0.5 }} />
        <MenuItem onClick={handleLogout}>
          <Stack direction="row" spacing={1} alignItems="center">
            <LogoutIcon fontSize="small" />
            <Typography variant="body2">{t('sessionMenu.logout')}</Typography>
          </Stack>
        </MenuItem>
      </Menu>
      <AccountDialog open={accountOpen} onClose={() => setAccountOpen(false)} />
    </>
  );
}
