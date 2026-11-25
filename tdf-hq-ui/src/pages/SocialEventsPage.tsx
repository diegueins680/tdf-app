import RecentEventMoments from '../components/events/RecentEventMoments';
import { QuitoStadiumAgendaLink } from './QuitoStadiumAgendaLink';
import { Taxonomy } from '../api/taxonomy';
import TaxonomyFilterBar from '../components/taxonomyFilters/TaxonomyFilterBar';
import { isTaxonomySelectionEmpty } from '../components/taxonomyFilters/taxonomyFilterModel';
import { useProfileCityDefault } from '../components/taxonomyFilters/useProfileCityDefault';
import { useSurfaceTaxonomyFilters, useTaxonomyFilterOptions } from '../components/taxonomyFilters/useTaxonomyFilters';
import { useEffect, useMemo, useState } from 'react';
import { useQuery, useQueries } from '@tanstack/react-query';
import ArrowForwardIcon from '@mui/icons-material/ArrowForward';
import PlaceOutlinedIcon from '@mui/icons-material/PlaceOutlined';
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
  DialogTitle,
  Grid,
  FormControlLabel,
  Switch,
  MenuItem,
  Stack,
  TextField,
  Typography,
} from '@mui/material';
import CalendarMonthIcon from '@mui/icons-material/CalendarMonth';
import AddIcon from '@mui/icons-material/Add';
import RefreshIcon from '@mui/icons-material/Refresh';
import { DateCalendar } from '@mui/x-date-pickers/DateCalendar';
import { LocalizationProvider } from '@mui/x-date-pickers/LocalizationProvider';
import { AdapterLuxon } from '@mui/x-date-pickers/AdapterLuxon';
import { useDocumentTitle } from '../hooks/useDocumentTitle';
import { DateTime } from 'luxon';
import { Link as RouterLink, useSearchParams } from 'react-router-dom';
import {
  SocialEventsAPI,
  type SocialEventDTO,
} from '../api/socialEvents';
import { Catalogs } from '../api/catalogs';
import { useSession } from '../session/SessionContext';
import { useLocalePreferences } from '../contexts/LocalePreferencesContext';
import {
  getSocialEventsCreateUiState,
  getSocialEventsOverviewUiState,
} from './socialEventsPageState';
import { formatDateForUser } from '../utils/formatters';
import { hasStrictAdminAccess } from '../utils/accessControl';
import EventTicketSaleRequestsQueue from '../components/events/EventTicketSaleRequestsQueue';
import RefundQueueBanner, { REFUND_APPROVALS_PATH } from '../components/events/RefundQueueBanner';
import EventArtistSelector from '../components/events/EventArtistSelector';
import { EVENT_PAGE_SIZE, eventArtistIds, eventForYouOrder, eventHasNextPage, eventPage, eventPageLimit, isPastEvent } from './eventDiscoveryFilters';
import { isEventAffinityOrderEnabled } from '../config/eventAffinityRollout';

const formatDate = (iso: string) => formatDateForUser(iso, {
  weekday: 'short',
  day: 'numeric',
  month: 'short',
  year: 'numeric',
  hour: '2-digit',
  minute: '2-digit',
});

const dateKeyFromIso = (iso: string) => DateTime.fromISO(iso).toISODate() ?? '';

export default function SocialEventsPage() {
  useDocumentTitle('Social / Eventos');
  const { session } = useSession();
  const { locale } = useLocalePreferences();
  const [searchParams, setSearchParams] = useSearchParams();
  const city = searchParams.get('city') ?? '';
  const eventTypeFilter = searchParams.get('type') ?? '';
  const eventWorkflowStateFilter = searchParams.get('state') ?? '';
  const artistIds = eventArtistIds(searchParams.get('artists'));
  const includePast = searchParams.get('past') === '1';
  const page = eventPage(searchParams.get('page'));
  const [cityFilter, setCityFilter] = useState(city.trim());
  useEffect(() => {
    const timeout = window.setTimeout(() => setCityFilter(city.trim()), 350);
    return () => window.clearTimeout(timeout);
  }, [city]);
  const updateFilter = (key: string, value: string) => setSearchParams(previous => {
    const next = new URLSearchParams(previous);
    if (value) next.set(key, value); else next.delete(key);
    if (key !== 'page') next.delete('page');
    return next;
  }, { replace: key === 'city' });
  const [activityOpen, setActivityOpen] = useState(false);
  const listState = { eventFilters: searchParams.toString() };
  const [selectedCalendarDate, setSelectedCalendarDate] = useState<string>(() => DateTime.local().toISODate() ?? '');
  const sessionPartyId = session?.partyId != null ? String(session.partyId) : null;
  const hasSession = Boolean(sessionPartyId);
  const forYouAvailable = isEventAffinityOrderEnabled() && hasSession;
  const forYou = eventForYouOrder(searchParams.get('order'), isEventAffinityOrderEnabled(), hasSession);
  // TAX-FILTER-001: events follow the shared location (venue) and genre
  // (lineup) filters; the free-text city search above stays as it was.
  const taxonomyOptions = useTaxonomyFilterOptions();
  const profileCity = useProfileCityDefault(taxonomyOptions.data);
  const taxonomyFilters = useSurfaceTaxonomyFilters({ urlBacked: true });
  const taxonomySelection = taxonomyFilters.selection;
  const taxonomyKey = JSON.stringify(taxonomySelection);
  const eventsQueryKey = ['social-events', sessionPartyId, cityFilter, eventTypeFilter, eventWorkflowStateFilter, artistIds.join(','), includePast, page, forYou, taxonomyKey] as const;

  const eventsQuery = useQuery({
    queryKey: eventsQueryKey,
    queryFn: ({ signal }) =>
      SocialEventsAPI.listEvents({
        city: cityFilter || undefined,
        eventTypeId: eventTypeFilter || undefined,
        workflowStateId: eventWorkflowStateFilter || undefined,
        artistIds,
        startAfter: includePast ? undefined : new Date().toISOString(),
        limit: eventPageLimit(forYou),
        offset: (page - 1) * EVENT_PAGE_SIZE,
        forYou,
        signal,
        taxonomy: taxonomySelection,
      }),
    enabled: city.trim() === cityFilter,
    // This page already exposes an explicit refresh action. Retrying a failed
    // request with the app-wide defaults (up to three additional 30s requests)
    // leaves the page looking stuck for well over a minute when the API is
    // restarting or the user's connection briefly drops.
    retry: false,
  });

  const eventTypesQuery = useQuery({
    queryKey: ['catalog', 'event-types', 'social-events', locale],
    queryFn: () => Catalogs.listItems('event-types', {
      locale,
      page: 1,
      pageSize: 500,
      includeInactive: true,
    }),
    staleTime: 5 * 60 * 1000,
  });
  const eventWorkflowStatesQuery = useQuery({
    queryKey: ['catalog', 'workflow-states', 'social-event-lifecycle', locale],
    queryFn: () => Catalogs.getPublicWorkflowStates('social-event-lifecycle', locale),
    staleTime: 5 * 60 * 1000,
  });
  const eventTypeById = useMemo(
    () => new Map((eventTypesQuery.data?.items ?? []).map((item) => [item.id, item])),
    [eventTypesQuery.data?.items],
  );
  const selectableEventTypes = useMemo(
    () => (eventTypesQuery.data?.items ?? []).filter(
      (item) => item.active && item.workflowState === 'published' && !item.deprecatedAt,
    ),
    [eventTypesQuery.data?.items],
  );

  const events = useMemo(() => (eventsQuery.data ?? []).slice(0, EVENT_PAGE_SIZE), [eventsQuery.data]);

  // Resolve only the displayed page, deduplicating shared venues. Catalog
  // ordering, city and list pagination must never affect event venue names.
  const venueIds = useMemo(
    () => Array.from(new Set(events.flatMap((event) => event.eventVenueId ? [event.eventVenueId] : []))),
    [events],
  );
  const venueQueries = useQueries({
    queries: venueIds.map((venueId) => ({
      queryKey: ['social-venue', sessionPartyId, venueId],
      queryFn: ({ signal }: { signal: AbortSignal }) => SocialEventsAPI.getVenue(venueId, signal),
      retry: false,
      staleTime: 5 * 60 * 1000,
    })),
  });
  const venueLabelById = new Map(venueIds.map((venueId, index) => [
    venueId,
    venueQueries[index]?.data?.venueName
      ?? (venueQueries[index]?.isError ? 'No se pudo cargar la sede' : 'Cargando sede…'),
  ]));
  const venueCityById = new Map(venueIds.map((id, index) => [id, venueQueries[index]?.data?.venueCity]));
  const hasVenueError = venueQueries.some((query) => query.isError);

  const hasNextPage = eventHasNextPage(forYou, eventsQuery.data?.length ?? 0);
  const eventFiltersActive = city.trim().length > 0 || eventTypeFilter !== '' || eventWorkflowStateFilter !== '' || artistIds.length > 0 || includePast || forYou || page > 1
    || !isTaxonomySelectionEmpty(taxonomySelection);
  const eventFacets = useQuery({
    queryKey: ['social-events', 'facets', sessionPartyId, cityFilter, eventTypeFilter, eventWorkflowStateFilter, artistIds.join(','), includePast, taxonomyKey],
    queryFn: ({ signal }) => Taxonomy.eventFacets(taxonomySelection, {
      city: cityFilter || undefined,
      eventTypeId: eventTypeFilter || undefined,
      workflowStateId: eventWorkflowStateFilter || undefined,
      artistIds,
      startAfter: includePast ? undefined : new Date().toISOString(),
    }, signal),
    enabled: hasSession && city.trim() === cityFilter,
    retry: false,
    staleTime: 60_000,
  });
  const eventOverviewUiState = getSocialEventsOverviewUiState({
    canCreateEvent: hasSession,
    eventCount: events.length,
    filtersActive: eventFiltersActive,
  });
  const eventCreateUiState = getSocialEventsCreateUiState({
    canCreateEvent: hasSession,
    eventCount: events.length,
    filtersActive: eventFiltersActive,
    listLoadSucceeded: eventsQuery.isSuccess,
  });
  const showRefreshAction = eventOverviewUiState.showRefreshAction || eventsQuery.isError || hasVenueError;

  const eventsByDate = useMemo(() => {
    const grouped = new Map<string, SocialEventDTO[]>();
    events.forEach((event) => {
      const key = dateKeyFromIso(event.eventStart);
      if (!key) return;
      if (!grouped.has(key)) grouped.set(key, []);
      grouped.get(key)?.push(event);
    });
    grouped.forEach((dayEvents) => {
      dayEvents.sort((a, b) => a.eventStart.localeCompare(b.eventStart));
    });
    return grouped;
  }, [events]);

  const calendarDateOptions = useMemo(
    () => Array.from(eventsByDate.keys()).sort((a, b) => a.localeCompare(b)),
    [eventsByDate],
  );

  const selectedCalendarEvents = useMemo(
    () => (selectedCalendarDate ? eventsByDate.get(selectedCalendarDate) ?? [] : []),
    [eventsByDate, selectedCalendarDate],
  );

  const selectedCalendarValue = useMemo(() => {
    const parsed = DateTime.fromISO(selectedCalendarDate);
    return parsed.isValid ? parsed : DateTime.local();
  }, [selectedCalendarDate]);

  const selectedCalendarLabel = useMemo(() => {
    const parsed = DateTime.fromISO(selectedCalendarDate);
    if (!parsed.isValid) return 'Selecciona una fecha';
    return parsed.setLocale('es').toFormat('cccc d LLL yyyy');
  }, [selectedCalendarDate]);

  // Re-anchor the calendar only when the loaded results change (new filters,
  // page or refetch). A date the person picks explicitly is kept even when it
  // has no events, so the empty-date explanation and its shortcut stay usable.
  useEffect(() => {
    setSelectedCalendarDate((current) => {
      if (calendarDateOptions.includes(current)) return current;
      return calendarDateOptions[0] ?? DateTime.local().toISODate() ?? '';
    });
  }, [calendarDateOptions]);

  return (
    <Box>
      <Stack spacing={2} sx={{ mb: 3 }}>
        <Stack direction="row" justifyContent="space-between" alignItems="center" spacing={1}>
          <Typography variant="h4" fontWeight={800}>Eventos</Typography>
          {session && <Button onClick={() => setActivityOpen(true)}>Actividad y solicitudes</Button>}
        </Stack>
        {session && (
          <Dialog open={activityOpen} onClose={() => setActivityOpen(false)} fullWidth maxWidth="md" aria-labelledby="event-activity">
            <DialogTitle id="event-activity">Actividad y solicitudes</DialogTitle>
            <DialogContent>
              <Stack spacing={2}>
                {hasStrictAdminAccess(session.roles, session.modules) && <EventTicketSaleRequestsQueue />}
                <RefundQueueBanner />
                <RecentEventMoments account={String(session.partyId ?? session.username)} />
                <Button component={RouterLink} to={REFUND_APPROVALS_PATH}>Ver reembolsos</Button>
              </Stack>
            </DialogContent>
            <DialogActions><Button onClick={() => setActivityOpen(false)}>Cerrar</Button></DialogActions>
          </Dialog>
        )}
        <Stack direction={{ xs: 'column', md: 'row' }} useFlexGap flexWrap="wrap" spacing={1} alignItems={{ xs: 'stretch', md: 'flex-start' }}>
          {(
            <>
              <TextField
                label="Ciudad"
                size="small"
                value={city}
                onChange={(e) => updateFilter('city', e.target.value)}
                sx={{ minWidth: 0, width: { xs: '100%', md: 220 } }}
              />
              <Box sx={{ width: { xs: '100%', md: 330 }, minWidth: 0 }}>
                <EventArtistSelector artistIds={artistIds} onChange={ids => updateFilter('artists', ids.join(','))} />
              </Box>
              <TextField
                select
                label="Tipo"
                size="small"
                value={eventTypeFilter}
                onChange={(e) => updateFilter('type', e.target.value)}
                sx={{ minWidth: 150 }}
              >
                <MenuItem value="">Todos</MenuItem>
                {selectableEventTypes.map((item) => (
                  <MenuItem key={item.id} value={item.id}>{item.name}</MenuItem>
                ))}
              </TextField>
              <TextField
                select
                label="Estado"
                size="small"
                value={eventWorkflowStateFilter}
                onChange={(e) => updateFilter('state', e.target.value)}
                sx={{ minWidth: 150 }}
              >
                <MenuItem value="">Todos</MenuItem>
                {(eventWorkflowStatesQuery.data?.states ?? []).map((state) => (
                  <MenuItem key={state.id} value={state.id}>{state.name}</MenuItem>
                ))}
              </TextField>
            </>
          )}
          <FormControlLabel label="Incluir eventos pasados" control={
            <Switch checked={includePast} onChange={(_event, checked) => updateFilter('past', checked ? '1' : '')} />
          } />
          {forYouAvailable && (
            <FormControlLabel label="Ordenar según mis artistas" control={
              <Switch checked={forYou} onChange={(_event, checked) => updateFilter('order', checked ? 'for_you' : '')} />
            } />
          )}
          {eventFiltersActive && (
            <Button
              sx={{ width: { xs: '100%', md: 'auto' } }}
              onClick={() => taxonomyFilters.clearAll(['city', 'type', 'state', 'artists', 'past', 'order'])}
            >
              Limpiar filtros
            </Button>
          )}
          {showRefreshAction && (
            <Button
              variant="outlined"
              startIcon={<RefreshIcon />}
              onClick={() => {
                void eventsQuery.refetch();
                venueQueries.forEach((query) => { void query.refetch(); });
              }}
              disabled={eventsQuery.isFetching}
            >
              Refrescar
            </Button>
          )}
          {eventCreateUiState.showCreateToolbarAction && (
            <Button
              component={RouterLink}
              to="/social/eventos/nuevo"
              variant="contained"
              startIcon={<AddIcon />}
            >
              Nuevo evento
            </Button>
          )}
          {!hasSession && (
            <Alert severity="info" sx={{ m: 0, py: 0.5 }}>
              Inicia sesión para RSVP, invitaciones, tickets y gestión financiera.
            </Alert>
          )}
        </Stack>
        <TaxonomyFilterBar profileCity={profileCity} idPrefix="events" filters={taxonomyFilters} options={taxonomyOptions.data} optionsError={taxonomyOptions.isError}
          facets={eventFacets.data} />
        {eventCreateUiState.showCreateWelcome && (
          <Card
            variant="outlined"
            sx={{
              borderColor: 'primary.main',
              background: (theme) =>
                `linear-gradient(135deg, ${theme.palette.primary.main}12, transparent 65%)`,
            }}
          >
            <CardContent>
              <Stack
                direction={{ xs: 'column', md: 'row' }}
                spacing={2}
                alignItems={{ md: 'center' }}
                justifyContent="space-between"
              >
                <Box>
                  <Typography variant="h5" fontWeight={800}>
                    Crea el primer evento con tu equipo
                  </Typography>
                  <Typography variant="body2" color="text.secondary" sx={{ mt: 0.5 }}>
                    {eventCreateUiState.createWelcomeDescription}
                  </Typography>
                </Box>
                <Button
                  component={RouterLink}
                  to="/social/eventos/nuevo"
                  variant="contained"
                  startIcon={<AddIcon />}
                  sx={{ flexShrink: 0 }}
                >
                  Empezar
                </Button>
              </Stack>
            </CardContent>
          </Card>
        )}
        {!hasSession && (
          <Alert severity="info">Inicia sesión para crear eventos.</Alert>
        )}
        {eventOverviewUiState.showCalendar && (
        <Card variant="outlined">
          <CardContent>
            <Stack spacing={1.5}>
              <Stack direction="row" alignItems="center" spacing={1} justifyContent="space-between">
                <Typography variant="h6" fontWeight={700}>Calendario de eventos</Typography>
                <Chip size="small" label={`${events.length} evento${events.length === 1 ? '' : 's'} en esta página`} />
              </Stack>
              <Grid container spacing={2}>
                <Grid item xs={12} md={5}>
                  <LocalizationProvider dateAdapter={AdapterLuxon} adapterLocale="es">
                    <DateCalendar
                      sx={{ width: '100%', maxWidth: 320, '& .MuiDayCalendar-header, & .MuiDayCalendar-weekContainer': { justifyContent: 'space-around' }, '& .MuiPickersDay-root': { width: 30, height: 30, mx: 0 } }}
                      slotProps={{ day: owner => {
                        const count = eventsByDate.get(owner.day.toISODate() ?? '')?.length ?? 0;
                        return count ? { title: `${count} eventos`, sx: { fontWeight: 800, textDecoration: 'underline', textUnderlineOffset: '4px' } } : {};
                      } }}
                      value={selectedCalendarValue}
                      onChange={(value: DateTime | null) => {
                        const nextDate = value?.toISODate();
                        if (!nextDate) return;
                        setSelectedCalendarDate(nextDate);
                      }}
                    />
                  </LocalizationProvider>
                </Grid>
                <Grid item xs={12} md={7}>
                  <Stack spacing={1}>
                    <Typography variant="subtitle2" fontWeight={700}>
                      {selectedCalendarLabel}
                    </Typography>
                    {selectedCalendarEvents.length === 0 ? (
                      <Typography variant="body2" color="text.secondary">
                        Sin eventos programados para esta fecha. La lista inferior muestra todos los resultados de esta página.
                      </Typography>
                    ) : (
                      <Stack spacing={1}>
                        {selectedCalendarEvents.map((event) => (
                          <Box
                            key={event.eventId ?? `${event.eventTitle}-${event.eventStart}`}
                            sx={{
                              border: '1px solid',
                              borderColor: 'divider',
                              borderRadius: 2,
                              p: 1.25,
                            }}
                          >
                            <Typography variant="subtitle2" fontWeight={700}>
                              {event.eventId ? (
                                <Box component={RouterLink} to={`/social/eventos/${encodeURIComponent(event.eventId)}`} state={listState}
                                  sx={{ color: 'inherit', textDecoration: 'none', '&:hover': { textDecoration: 'underline' } }}>
                                  {event.eventTitle}
                                </Box>
                              ) : event.eventTitle}
                            </Typography>
                            <Typography variant="caption" color="text.secondary">
                              {formatDate(event.eventStart)}
                              {event.eventEnd ? ` - ${formatDate(event.eventEnd)}` : ' · fin por confirmar'}
                            </Typography>
                            {event.eventVenueId && (
                              <Typography variant="caption" color="text.secondary" display="block">
                                {venueLabelById.get(event.eventVenueId)}
                              </Typography>
                            )}
                          </Box>
                        ))}
                      </Stack>
                    )}
                    {selectedCalendarEvents.length === 0 && calendarDateOptions.length > 0 && <Button onClick={() => setSelectedCalendarDate(calendarDateOptions[0] ?? '')}>Ver una fecha con eventos</Button>}
                    {calendarDateOptions.length === 0 && (
                      <Typography variant="caption" color="text.secondary">
                        Aún no hay eventos para mostrar en el calendario.
                      </Typography>
                    )}
                  </Stack>
                </Grid>
              </Grid>
            </Stack>
          </CardContent>
        </Card>
        )}
      </Stack>

      <QuitoStadiumAgendaLink city={cityFilter} />
      {eventsQuery.error ? (
        <Alert severity="error">No pudimos cargar los eventos. Intenta de nuevo.</Alert>
      ) : eventsQuery.isLoading || city.trim() !== cityFilter ? (
        <Stack direction="row" spacing={1.5} alignItems="center">
          <CircularProgress size={18} />
          <Typography>Cargando eventos...</Typography>
        </Stack>
      ) : events.length === 0 ? (
        <Alert severity="info" action={!includePast ? <Button onClick={() => updateFilter('past', '1')}>Incluir pasados</Button> : undefined}>
          No hay eventos que coincidan con los filtros de esta página. Ajusta ciudad, artistas, tipo o estado.
          {page > 1 && <Button onClick={() => updateFilter('page', '')}>Volver a la primera página</Button>}
        </Alert>
      ) : (
        <Grid container spacing={2}>
          {events.map((event) => {
            const poster = (event.eventImageUrl ?? '').trim();
            const venueCity = event.eventVenueId && venueCityById.get(event.eventVenueId);
            const type = event.eventTypeId && eventTypeById.get(event.eventTypeId)?.name;
            const content = (
              <Stack direction="row" spacing={{ xs: 1.5, sm: 2 }} alignItems="center" sx={{ p: 1.5, height: '100%' }}>
                <Box
                  component="img"
                  loading="lazy"
                  src={poster || '/event-fallback.svg'}
                  alt={poster ? `Afiche de ${event.eventTitle}` : ''}
                  onError={(e) => {
                    if (e.currentTarget.getAttribute('src') !== '/event-fallback.svg') e.currentTarget.src = '/event-fallback.svg';
                  }}
                  sx={{ width: { xs: '32%', sm: 136 }, flexShrink: 0, aspectRatio: '4 / 5', objectFit: 'contain', bgcolor: 'action.hover', borderRadius: 2 }}
                />
                <Stack spacing={0.75} sx={{ minWidth: 0, overflowWrap: 'anywhere' }}>
                  <Stack direction="row" alignItems="center" spacing={0.75} color="text.secondary">
                    <CalendarMonthIcon fontSize="small" />
                    <Typography component="time" dateTime={event.eventStart} variant="body2">{formatDate(event.eventStart)}</Typography>
                  </Stack>
                  <Typography variant="h6" component="h2" fontWeight={800} lineHeight={1.25}>{event.eventTitle}</Typography>
                  {event.eventVenueId && (
                    <Stack direction="row" alignItems="center" spacing={0.75} color="text.secondary">
                      <PlaceOutlinedIcon fontSize="small" />
                      <Box>
                        <Typography variant="body2">{venueLabelById.get(event.eventVenueId)}</Typography>
                        {venueCity && <Typography variant="caption">{venueCity}</Typography>}
                      </Box>
                    </Stack>
                  )}
                  <Stack direction="row" spacing={0.75} useFlexGap flexWrap="wrap" alignItems="center">
                    {type && <Chip size="small" label={type} variant="outlined" />}
                    {isPastEvent(event, Date.now()) && <Chip size="small" label="Evento pasado" />}
                    {event.eventId && (
                      <Typography variant="button" color="primary" sx={{ display: 'inline-flex', alignItems: 'center', gap: 0.5 }}>
                        Ver evento <ArrowForwardIcon fontSize="small" />
                      </Typography>
                    )}
                  </Stack>
                </Stack>
              </Stack>
            );
            return (
              <Grid key={event.eventId ?? `${event.eventTitle}-${event.eventStart}`} item xs={12} md={6} sx={{ minWidth: 0 }}>
                <Card variant="outlined" sx={{ height: '100%', borderRadius: 3 }}>
                  {event.eventId ? (
                    <Box component={RouterLink} to={`/social/eventos/${encodeURIComponent(event.eventId)}`} state={listState}
                      aria-label={`Ver evento ${event.eventTitle}`}
                      sx={{ display: 'block', height: '100%', color: 'inherit', textDecoration: 'none',
                        '&:hover': { bgcolor: 'action.hover' },
                        '&:focus-visible': { outline: '3px solid', outlineColor: 'primary.main', outlineOffset: -3 } }}>
                      {content}
                    </Box>
                  ) : content}
                </Card>
              </Grid>
            );
          })}
        </Grid>
      )}
      {(page > 1 || hasNextPage) && <Stack direction="row" spacing={1} alignItems="center" justifyContent="center" sx={{ my: 2 }}>
        <Button disabled={page === 1 || eventsQuery.isFetching} onClick={() => updateFilter('page', String(page - 1))}>Anterior</Button>
        <Typography>Página {page}</Typography>
        <Button disabled={!hasNextPage || page === 501 || eventsQuery.isFetching} onClick={() => updateFilter('page', String(page + 1))}>Siguiente</Button>
      </Stack>}
      {page === 501 && hasNextPage && <Alert severity="info">Hay más resultados. Refina los filtros para consultar otros eventos.</Alert>}
    </Box>
  );
}
