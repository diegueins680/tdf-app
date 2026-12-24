import { memo, useState } from 'react';
import { useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import { formatEventMoney as formatMoney } from '../utils/eventFinanceMoney';
import { useTicketFunnel } from '../analytics/useTicketFunnel';
import { friendlyErrorMessage } from '../api/errorMessage';
import { ticketOrderStatusLabel, ticketStatusLabel } from '../utils/statusLabels';
import {
  Alert,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  CircularProgress,
  Dialog,
  DialogActions,
  DialogContent,
  DialogContentText,
  DialogTitle,
  Divider,
  MenuItem,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import PersonAddAltIcon from '@mui/icons-material/PersonAddAlt';
import ConfirmationNumberIcon from '@mui/icons-material/ConfirmationNumber';
import SellIcon from '@mui/icons-material/Sell';
import DeleteOutlineIcon from '@mui/icons-material/DeleteOutline';
import { Link as RouterLink, useNavigate } from 'react-router-dom';
import EventFinancePanel from './EventFinancePanel';
import {
  SocialEventsAPI,
  type RefundDTO,
  type SocialEventDTO,
  type SocialInvitationDTO,
  type SocialTicketOrderDTO,
  type SocialTicketTierDTO,
} from '../api/socialEvents';
import {
  getSocialEventCardActionUiState,
  removeDeletedSocialEventQueries,
} from './socialEventsPageState';
import { StripeCheckoutModal } from '../components/StripeCheckoutModal';
import { UserSelector } from '../components/party-selector/PartySelector';
import type { PartySelectorOption } from '../api/partySelector';
import { formatDateForUser } from '../utils/formatters';
import EventManualPaymentsPanel from '../components/events/EventManualPaymentsPanel';
import EventTicketCheckIn from '../components/events/EventTicketCheckIn';
import EventTaxDocumentsPanel from '../components/events/EventTaxDocumentsPanel';
import { RefundManagementPanel } from '../components/RefundManagementPanel';
import { REFUND_APPROVALS_PATH } from '../components/events/RefundQueueBanner';
import RequestTicketRefundDialog, { RefundInProgressNotice, hasRefundInProgress, requestedRefundAmount } from '../components/events/RequestTicketRefundDialog';
import ConfirmDialog from '../components/ConfirmDialog';

interface InvitationState {
  party: PartySelectorOption | null;
  message: string;
}

interface TicketCheckoutState {
  eventId: string;
  eventTitle: string;
  tier: SocialTicketTierDTO;
}

interface PendingEventDeletion {
  eventId: string;
  eventTitle: string;
}

const orderTime = (order: SocialTicketOrderDTO): number => {
  const parsed = Date.parse(order.ticketOrderPurchasedAt ?? order.ticketOrderCreatedAt ?? '');
  return Number.isNaN(parsed) ? 0 : parsed;
};

const formatDate = (iso: string) => formatDateForUser(iso, {
  weekday: 'short',
  day: 'numeric',
  month: 'short',
  hour: '2-digit',
  minute: '2-digit',
});

const ticketCheckoutTotal = (faceValueCents: number) => {
  const platformFee = Math.max(0, Math.floor((faceValueCents * 400) / 10000));
  return faceValueCents + Math.ceil(platformFee / 2);
};

const tierAvailability = (tier: SocialTicketTierDTO) =>
  Math.max(0, tier.ticketTierQuantityTotal - tier.ticketTierQuantitySold);

interface EventActionsProps {
  event: SocialEventDTO;
  eventId: string;
  sessionPartyId: string;
  isOrganizer: boolean;
  hasAdminAccess: boolean;
  tiers: SocialTicketTierDTO[];
  listPath: string;
}

function EventActions({
  event: ev, eventId, sessionPartyId, isOrganizer, hasAdminAccess, tiers, listPath,
}: EventActionsProps) {
  const navigate = useNavigate();
  const actions = getSocialEventCardActionUiState({
    hasSession: true, isOrganizer, hasAdminAccess, rsvpEligible: ev.eventRsvpEligible === true, ticketTierCount: tiers.length,
  });
  const trackFunnel = useTicketFunnel();
  const qc = useQueryClient();
  const [feedback, setFeedback] = useState<{ kind: 'success' | 'error'; message: string } | null>(null);
  const [ticketCheckout, setTicketCheckout] = useState<TicketCheckoutState | null>(null);
  const [pendingEventDeletion, setPendingEventDeletion] = useState<PendingEventDeletion | null>(null);
  const [inviteDraft, setInviteDraft] = useState<InvitationState>({ party: null, message: '' });
  const [tierId, setTierId] = useState('');
  const invitationKey = ['social-invitations', eventId, sessionPartyId] as const;
  const { data: invitationForMe } = useQuery({
    queryKey: invitationKey,
    queryFn: () => SocialEventsAPI.listInvitations(eventId),
    select: (list) => list.find((inv) => String(inv.invitationToPartyId) === sessionPartyId),
    enabled: actions.showInvitationResponse,
  });
  const ticketOrderQuery = useQuery({
    queryKey: ['social-ticket-orders', eventId, isOrganizer ? 'organizer' : 'buyer', sessionPartyId],
    queryFn: () => SocialEventsAPI.listTicketOrders(eventId, isOrganizer ? undefined : { buyerPartyId: sessionPartyId }),
  });
  // An order with an open refund request shows it and offers no second request.
  // Only organizers can read the event's requests; a buyer sees the ticket state.
  const refundsQuery = useQuery({
    queryKey: ['refunds', eventId],
    queryFn: () => SocialEventsAPI.listRefunds(eventId),
    enabled: isOrganizer,
  });
  const openRefundByOrder = new Map<string, RefundDTO>();
  for (const refund of refundsQuery.data ?? []) {
    const refundOrderId = refund.refundOrderId?.trim();
    if (refundOrderId && (refund.refundStatus === 'pending' || refund.refundStatus === 'processing')) {
      openRefundByOrder.set(refundOrderId, refund);
    }
  }
  const availableTiers = tiers.filter(
    (tier) => Boolean(tier.ticketTierId) && tier.ticketTierActive && tierAvailability(tier) > 0,
  );
  const selectedPurchaseTier =
    availableTiers.find((tier) => String(tier.ticketTierId ?? '') === tierId)
    ?? availableTiers[0]
    ?? null;

  const deleteEventMutation = useMutation({
    mutationFn: (target: PendingEventDeletion) => SocialEventsAPI.deleteEvent(target.eventId),
    onSuccess: (_, target) => {
      navigate(listPath, { replace: true });
      removeDeletedSocialEventQueries(qc, target.eventId);
      void qc.invalidateQueries({ queryKey: ['social-events'] });
      void qc.invalidateQueries({ queryKey: ['public-upcoming-events'] });
    },
  });

  const inviteMutation = useMutation({
    mutationFn: () => {
      const toId = inviteDraft.party?.partyId;
      if (!toId) throw new Error('Selecciona una persona para invitar.');
      return SocialEventsAPI.sendInvitation(eventId, {
        invitationToPartyId: String(toId),
        invitationMessage: inviteDraft.message.trim() || null,
      });
    },
    onSuccess: () => {
      setInviteDraft({ party: null, message: '' });
      void qc.invalidateQueries({ queryKey: invitationKey });
      setFeedback({ kind: 'success', message: 'Invitación enviada.' });
    },
    onError: (err: Error) => setFeedback({ kind: 'error', message: friendlyErrorMessage(err) }),
  });

  const respondInvitationMutation = useMutation({
    mutationFn: ({ invitationId, status }: { invitationId: string; status: string }) =>
      SocialEventsAPI.respondInvitation(eventId, invitationId, status),
    onMutate: async ({ invitationId, status }) => {
      await qc.cancelQueries({ queryKey: invitationKey });
      const previousInvitations = qc.getQueryData<SocialInvitationDTO[]>(invitationKey);
      qc.setQueryData<SocialInvitationDTO[]>(invitationKey, (old) =>
        (old ?? []).map((inv) =>
          inv.invitationId === invitationId ? { ...inv, invitationStatus: status } : inv,
        ),
      );
      return { previousInvitations };
    },
    onSuccess: () => {
      setFeedback({ kind: 'success', message: 'Respuesta enviada.' });
    },
    onError: (err: Error, _vars, context) => {
      if (context?.previousInvitations !== undefined) {
        qc.setQueryData(invitationKey, context.previousInvitations);
      }
      setFeedback({ kind: 'error', message: friendlyErrorMessage(err) });
    },
    onSettled: () => {
      void qc.invalidateQueries({ queryKey: invitationKey });
    },
  });

  // Cancelling or refunding a paid order cannot be undone, so each asks first and names the order.
  const [refundRequestFor, setRefundRequestFor] = useState<{ eventId: string; orderId: string; summary: string; asOrganizer: boolean } | null>(null);
  const [pendingOrderAction, setPendingOrderAction] = useState<{ eventId: string; orderId: string; status: 'cancelled' | 'refunded' } | null>(null);
  const updateOrderStatusMutation = useMutation({
    mutationFn: ({ eventId, orderId, status }: { eventId: string; orderId: string; status: 'cancelled' | 'refunded' }) =>
      SocialEventsAPI.updateTicketOrderStatus(eventId, orderId, status),
    onSuccess: (_resp, { eventId, status }) => {
      void qc.invalidateQueries({ queryKey: ['social-ticket-orders', eventId] });
      void qc.invalidateQueries({ queryKey: ['social-event-ticket-tiers', eventId] });
      setFeedback({
        kind: 'success',
        message: status === 'refunded'
          ? 'Orden marcada como reembolsada. Recuerda devolver el pago por el medio en que se cobró.'
          : 'Orden cancelada.',
      });
    },
    onError: (err: Error) => setFeedback({ kind: 'error', message: friendlyErrorMessage(err, 'No se pudo actualizar la orden.') }),
  });

  const renderOrders = (orders: SocialTicketOrderDTO[]) => {
    if (orders.length === 0) {
      return (
        <Typography variant="body2" color="text.secondary">
          Sin órdenes registradas.
        </Typography>
      );
    }
    return (
      <Stack spacing={1}>
        {[...orders].sort((a, b) => orderTime(b) - orderTime(a)).map((order) => {
          const oid = order.ticketOrderId ?? '';
          const buyerName = order.ticketOrderBuyerName?.trim() ?? '';
          const buyerEmail = order.ticketOrderBuyerEmail?.trim() ?? '';
          const buyerLabel = buyerName && buyerEmail
            ? `${buyerName} (${buyerEmail})`
            : buyerName || buyerEmail || `orden ${oid.slice(0, 8)}`;
          const orderAmountLabel = formatMoney(order.ticketOrderAmountCents, order.ticketOrderCurrency);
          const orderTicketCount = order.ticketOrderTickets.length || order.ticketOrderQuantity;
          const openRefund = oid ? openRefundByOrder.get(oid) : undefined;
          const ticketsSuspended = hasRefundInProgress(order.ticketOrderTickets);
          const refundInProgress = ticketsSuspended || Boolean(openRefund);
          const orderedAt = order.ticketOrderPurchasedAt ?? order.ticketOrderCreatedAt ?? null;
          const orderSummary = `${orderAmountLabel} · ${orderTicketCount} ${orderTicketCount === 1 ? 'entrada' : 'entradas'}`;
          return (
            <Box key={oid || `${eventId}-${order.ticketOrderPurchasedAt}`} sx={{ border: '1px solid', borderColor: 'divider', borderRadius: 2, p: 1.25 }}>
              <Typography variant="caption" color="text.secondary" sx={{ display: 'block', mb: 0.25 }}>
                {oid ? `Orden #${oid}` : 'Orden'}{orderedAt ? ` · ${formatDate(orderedAt)}` : ''}
              </Typography>
              {isOrganizer && (buyerName || buyerEmail) && (
                <Typography variant="body2" fontWeight={700} sx={{ mb: 0.5, overflowWrap: 'anywhere' }}>
                  {buyerName || buyerEmail}
                  {buyerName && buyerEmail && (
                    <Typography component="span" variant="body2" color="text.secondary"> · {buyerEmail}</Typography>
                  )}
                </Typography>
              )}
              <Stack direction="row" spacing={1} alignItems="center" flexWrap="wrap">
                <Chip size="small" icon={<SellIcon />} label={`${order.ticketOrderQuantity} ${order.ticketOrderQuantity === 1 ? 'entrada' : 'entradas'}`} />
                <Chip size="small" label={ticketOrderStatusLabel(order.ticketOrderStatusValue)} color={order.ticketOrderStatusValue === 'paid' ? 'success' : 'default'} />
                {refundInProgress && order.ticketOrderStatusValue === 'paid' && (
                  <Chip size="small" color="warning" label="Reembolso solicitado" />
                )}
                <Typography variant="body2" color="text.secondary">
                  {formatMoney(order.ticketOrderAmountCents, order.ticketOrderCurrency)}
                </Typography>
                {order.ticketOrderBuyerPlatformFeeCents > 0 && (
                  <Typography variant="caption" color="text.secondary">
                    Tarifa TDF: {formatMoney(order.ticketOrderBuyerPlatformFeeCents + order.ticketOrderOrganizerPlatformFeeCents, order.ticketOrderCurrency)}
                  </Typography>
                )}
              </Stack>
              {order.ticketOrderTickets.length > 0 && (
                <Stack direction="row" spacing={0.75} flexWrap="wrap" sx={{ mt: 1 }}>
                  {order.ticketOrderTickets.map((ticket) => (
                    <Chip
                      key={ticket.ticketId ?? ticket.ticketCode}
                      size="small"
                      icon={<ConfirmationNumberIcon />}
                      label={`${ticket.ticketCode} · ${ticketStatusLabel(ticket.ticketStatus)}`}
                      variant="outlined"
                    />
                  ))}
                </Stack>
              )}
              {ticketsSuspended && order.ticketOrderStatusValue === 'paid' && <RefundInProgressNotice isOrganizer={isOrganizer} />}
              {!ticketsSuspended && openRefund && order.ticketOrderStatusValue === 'paid' && (
                <Alert
                  severity="info"
                  sx={{ mt: 1 }}
                  action={<Button component={RouterLink} to={REFUND_APPROVALS_PATH} color="inherit" size="small">Ver en Reembolsos</Button>}
                >
                  Reembolso solicitado{openRefund.refundCreatedAt ? ` el ${formatDate(openRefund.refundCreatedAt)}` : ''} por {formatMoney(openRefund.refundAmountCents, openRefund.refundCurrency ?? order.ticketOrderCurrency)}.
                  {' '}Otra persona organizadora o administradora debe aprobarlo o rechazarlo.
                </Alert>
              )}
              {!refundInProgress && !isOrganizer && order.ticketOrderStatusValue === 'paid' && oid
                && order.ticketOrderBuyerPartyId === sessionPartyId && (
                <Stack direction="row" spacing={1} sx={{ mt: 1 }}>
                  <Button
                    size="small"
                    variant="outlined"
                    color="warning"
                    onClick={() => setRefundRequestFor({ eventId, orderId: oid, summary: orderSummary, asOrganizer: false })}
                  >
                    Solicitar reembolso
                  </Button>
                </Stack>
              )}
              {!refundInProgress && isOrganizer && order.ticketOrderStatusValue === 'paid' && oid && (
                <Stack direction="row" spacing={1} sx={{ mt: 1 }} useFlexGap flexWrap="wrap">
                  <Button
                    size="small"
                    variant="contained"
                    color="warning"
                    onClick={() => setRefundRequestFor({ eventId, orderId: oid, summary: `Orden de ${buyerLabel} · ${orderSummary}`, asOrganizer: true })}
                  >
                    Solicitar reembolso
                  </Button>
                  <Button
                    size="small"
                    variant="text"
                    color="inherit"
                    onClick={() => setPendingOrderAction({ eventId, orderId: oid, status: 'cancelled' })}
                    disabled={updateOrderStatusMutation.isPending}
                  >
                    Cancelar orden
                  </Button>
                  <Button
                    size="small"
                    variant="text"
                    color="inherit"
                    onClick={() => setPendingOrderAction({ eventId, orderId: oid, status: 'refunded' })}
                    disabled={updateOrderStatusMutation.isPending}
                  >
                    Marcar reembolsada
                  </Button>
                  {pendingOrderAction?.eventId === eventId && pendingOrderAction.orderId === oid && (
                    <ConfirmDialog
                      open
                      severity="danger"
                      title={pendingOrderAction.status === 'refunded' ? '¿Marcar esta orden como reembolsada?' : '¿Cancelar esta orden?'}
                      description={pendingOrderAction.status === 'refunded'
                        ? `Orden de ${buyerLabel} · ${orderSummary}. Esto solo marca la orden como reembolsada: sus entradas dejan de ser válidas y los cupos vuelven a la venta. No devuelve dinero automáticamente; devuelve ${orderAmountLabel} por el mismo medio en que se cobró. No se puede deshacer.`
                        : `Orden de ${buyerLabel} · ${orderSummary}. Sus entradas dejarán de ser válidas y los cupos volverán a la venta. Cancelar no devuelve dinero. No se puede deshacer.`}
                      confirmLabel={pendingOrderAction.status === 'refunded' ? 'Marcar como reembolsada' : 'Cancelar orden'}
                      cancelLabel="Volver"
                      onClose={() => setPendingOrderAction(null)}
                      onConfirm={() => {
                        updateOrderStatusMutation.mutate(pendingOrderAction);
                        setPendingOrderAction(null);
                      }}
                    />
                  )}
                </Stack>
              )}
            </Box>
          );
        })}
        {refundRequestFor?.eventId === eventId && (
          <RequestTicketRefundDialog
            open
            eventId={refundRequestFor.eventId}
            orderId={refundRequestFor.orderId}
            orderSummary={refundRequestFor.summary}
            asOrganizer={refundRequestFor.asOrganizer}
            onClose={() => setRefundRequestFor(null)}
            onRequested={(refund) => setFeedback({
              kind: 'success',
              message: refundRequestFor.asOrganizer
                ? `Solicitud de reembolso por ${requestedRefundAmount(refund)} creada. Otra persona organizadora o administradora debe aprobarla en Reembolsos.`
                : `Solicitud de reembolso por ${requestedRefundAmount(refund)} enviada. La organización la revisará.`,
            })}
          />
        )}
      </Stack>
    );
  };

  return (
    <Card variant="outlined">
      <CardContent>
        <Stack spacing={2}>
          {feedback && (
            <Alert severity={feedback.kind} onClose={() => setFeedback(null)}>
              {feedback.message}
            </Alert>
          )}
          {actions.showTicketPurchaseForm && selectedPurchaseTier && (
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1}>
              <TextField
                select
                label="Tipo"
                size="small"
                value={selectedPurchaseTier.ticketTierId ?? ''}
                onChange={(e) => setTierId(e.target.value)}
                sx={{ minWidth: 0 }}
              >
                {availableTiers.map((tier) => (
                  <MenuItem
                    key={tier.ticketTierId ?? tier.ticketTierCode}
                    value={tier.ticketTierId ?? ''}
                  >
                    {tier.ticketTierName} ({formatMoney(ticketCheckoutTotal(tier.ticketTierPriceCents), tier.ticketTierCurrency)} final)
                  </MenuItem>
                ))}
              </TextField>
              <Button
                variant="contained"
                size="small"
                startIcon={<SellIcon />}
                onClick={() => setTicketCheckout({ eventId, eventTitle: ev.eventTitle, tier: selectedPurchaseTier })}
              >
                Comprar con tarjeta
              </Button>
            </Stack>
          )}
          {actions.showInvitationResponse && invitationForMe?.invitationStatus && (
            <Stack direction="row" spacing={1} alignItems="center" flexWrap="wrap">
              <Chip label={`Invitación: ${invitationForMe.invitationStatus}`} size="small" color="secondary" sx={{ width: 'fit-content' }} />
              {invitationForMe.invitationId && (
                <>
                  <Button
                    variant="contained"
                    size="small"
                    onClick={() => respondInvitationMutation.mutate({ invitationId: invitationForMe.invitationId!, status: 'Accepted' })}
                    disabled={respondInvitationMutation.isPending}
                  >
                    Aceptar
                  </Button>
                  <Button
                    variant="text"
                    size="small"
                    onClick={() => respondInvitationMutation.mutate({ invitationId: invitationForMe.invitationId!, status: 'Declined' })}
                    disabled={respondInvitationMutation.isPending}
                  >
                    Rechazar
                  </Button>
                </>
              )}
            </Stack>
          )}
          <Stack spacing={1}>
            <Typography variant="subtitle2" fontWeight={700}>Invitar</Typography>
            <Stack direction={{ xs: 'column', sm: 'row' }} spacing={1} alignItems={{ sm: 'flex-start' }}>
              <Box sx={{ flex: 1, minWidth: 0 }}>
                <UserSelector
                  field={{ label: 'Persona a invitar', helperText: 'Busca por nombre o @username.' }}
                  value={inviteDraft.party}
                  onChange={(party) => setInviteDraft({ ...inviteDraft, party })}
                  search={{ context: 'event_invitation', excludedPartyIds: [Number(sessionPartyId)] }}
                />
              </Box>
              <TextField
                label="Mensaje (opcional)"
                size="small"
                value={inviteDraft.message}
                onChange={(e) => setInviteDraft({ ...inviteDraft, message: e.target.value })}
                sx={{ flex: 2 }}
              />
              <Button
                variant="contained"
                size="small"
                startIcon={<PersonAddAltIcon />}
                onClick={() => inviteMutation.mutate()}
                disabled={inviteMutation.isPending || !inviteDraft.party}
              >
                Enviar
              </Button>
            </Stack>
          </Stack>
          <Divider />

          <Stack spacing={1}>
            <Typography variant="subtitle2" fontWeight={700}>
              {isOrganizer ? 'Órdenes del evento' : 'Mis órdenes'}
            </Typography>
            {ticketOrderQuery.isLoading ? (
              <Typography variant="body2" color="text.secondary">Cargando órdenes...</Typography>
            ) : ticketOrderQuery.error ? (
              <Alert severity="warning">No se pudieron cargar las órdenes de entradas.</Alert>
            ) : (
              renderOrders(ticketOrderQuery.data ?? [])
            )}
          </Stack>
          {actions.showOrganizerTools && (
            <>
              <Divider />
              <Typography variant="h6">Gestión de entradas</Typography>
              <EventTicketCheckIn
                eventId={eventId}
                onCheckedIn={(ticket) => {
                  void qc.invalidateQueries({ queryKey: ['social-ticket-orders', eventId] });
                  if (ticket.ticketId && ticket.ticketStatus === 'checked_in' && ticket.ticketCheckedInAt) {
                    trackFunnel('check_in', { eventId: Number(eventId), quantity: 1, privateScope: `ticket:${ticket.ticketId}` });
                  }
                  setFeedback({ kind: 'success', message: 'Ingreso registrado.' });
                }}
                onError={(message) => setFeedback({ kind: 'error', message })}
              />

              <EventManualPaymentsPanel eventId={eventId} formatMoney={formatMoney} formatDate={formatDate} />

              <EventTaxDocumentsPanel eventId={eventId} formatMoney={formatMoney} formatDate={formatDate} />

              <Stack spacing={1}>
                <Stack direction="row" spacing={1} alignItems="center" justifyContent="space-between">
                  <Typography variant="subtitle2" fontWeight={700}>Reembolsos</Typography>
                  <Button component={RouterLink} to={REFUND_APPROVALS_PATH} size="small">Todos los reembolsos</Button>
                </Stack>
                <RefundManagementPanel eventId={eventId} />
              </Stack>

              <Divider />
              <EventFinancePanel event={ev} eventId={eventId} sessionPartyId={sessionPartyId} />
            </>
          )}
          {actions.showDeleteAction && (
            <Button color="error" sx={{ alignSelf: 'flex-start' }} startIcon={<DeleteOutlineIcon />}
              onClick={() => {
                deleteEventMutation.reset();
                setPendingEventDeletion({ eventId, eventTitle: ev.eventTitle });
              }}>
              Eliminar evento
            </Button>
          )}
        </Stack>
      </CardContent>
      <Dialog
        open={pendingEventDeletion !== null}
        onClose={() => {
          if (!deleteEventMutation.isPending) setPendingEventDeletion(null);
        }}
        aria-labelledby="delete-event-dialog-title"
        aria-describedby="delete-event-dialog-description"
      >
        <DialogTitle id="delete-event-dialog-title">Eliminar evento</DialogTitle>
        <DialogContent>
          <DialogContentText id="delete-event-dialog-description">
            {pendingEventDeletion
              ? `¿Eliminar “${pendingEventDeletion.eventTitle}”? El evento dejará de estar disponible para nuevas ventas. Según su origen, sus datos se eliminarán permanentemente o se conservarán ocultos para impedir que una importación vuelva a publicarlo. Esta acción no se puede deshacer desde aquí.`
              : ''}
          </DialogContentText>
          {deleteEventMutation.isError && (
            <Alert severity="error" sx={{ mt: 2 }}>
              {deleteEventMutation.error instanceof Error
                ? friendlyErrorMessage(deleteEventMutation.error)
                : 'No se pudo eliminar el evento.'}
            </Alert>
          )}
        </DialogContent>
        <DialogActions>
          <Button
            onClick={() => setPendingEventDeletion(null)}
            disabled={deleteEventMutation.isPending}
          >
            Cancelar
          </Button>
          <Button
            color="error"
            variant="contained"
            startIcon={deleteEventMutation.isPending ? <CircularProgress size={18} color="inherit" /> : <DeleteOutlineIcon />}
            onClick={() => {
              if (pendingEventDeletion) deleteEventMutation.mutate(pendingEventDeletion);
            }}
            disabled={!pendingEventDeletion || deleteEventMutation.isPending}
          >
            {deleteEventMutation.isPending ? 'Eliminando…' : 'Eliminar evento'}
          </Button>
        </DialogActions>
      </Dialog>
      {ticketCheckout && (
        <StripeCheckoutModal
          open
          eventId={ticketCheckout.eventId}
          eventTitle={ticketCheckout.eventTitle}
          tier={ticketCheckout.tier}
          onClose={() => setTicketCheckout(null)}
          onSuccess={(orderId) => {
            void qc.invalidateQueries({ queryKey: ['social-event-ticket-tiers', ticketCheckout.eventId] });
            void qc.invalidateQueries({ queryKey: ['social-ticket-orders', ticketCheckout.eventId] });
            setFeedback({ kind: 'success', message: `Pago aprobado. Orden ${orderId}.` });
          }}
        />
      )}
    </Card>
  );
}

// Editing the event or composing a memory should not rerender the order and finance forms.
export default memo(EventActions);
