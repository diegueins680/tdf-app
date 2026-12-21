import { useTranslation } from 'react-i18next';
import appI18n from '../../i18n';
import en from '../../i18n/locales/experienceReviews.en';
import es from '../../i18n/locales/experienceReviews.es';
import UserProfileLink from '../UserProfileLink';
import MarkdownText from '../MarkdownText';
import { useMemo, useRef, useState } from 'react';
import { useInfiniteQuery, useMutation, useQuery, useQueryClient } from '@tanstack/react-query';
import FlagOutlinedIcon from '@mui/icons-material/FlagOutlined';
import VerifiedIcon from '@mui/icons-material/Verified';
import {
  Alert,
  Avatar,
  Box,
  Button,
  Card,
  CardContent,
  Chip,
  CircularProgress,
  Divider,
  IconButton,
  Rating,
  Stack,
  TextField,
  Tooltip,
  Typography,
} from '@mui/material';
import { Directory } from '../../api/directory';
import {
  Reviews,
  type ExperienceReviewTargetKind,
} from '../../api/reviews';
import { useSession } from '../../session/SessionContext';
import { friendlyErrorMessage } from '../../api/errorMessage';

appI18n.addResourceBundle('en', 'experienceReviews', en);
appI18n.addResourceBundle('es', 'experienceReviews', es);

interface Props {
  targetKind: ExperienceReviewTargetKind;
  targetId: string;
  title?: string;
}

export default function ExperienceReviews({ targetKind, targetId, title }: Props) {
  const { t, i18n } = useTranslation('experienceReviews', { i18n: appI18n });
  const { session } = useSession();
  const queryClient = useQueryClient();
  const [rating, setRating] = useState<number | null>(null);
  const [body, setBody] = useState('');
  const createAttempt = useRef<{ fingerprint: string; key: string } | null>(null);

  const reviewsQuery = useInfiniteQuery({
    queryKey: ['experience-reviews', targetKind, targetId],
    queryFn: ({ pageParam }) => Reviews.list(targetKind, targetId, pageParam),
    initialPageParam: undefined as string | undefined,
    getNextPageParam: (page) => page.nextCursor ?? undefined,
    enabled: Boolean(targetId),
  });
  const eligibilityQuery = useQuery({
    queryKey: ['experience-review-eligibility', targetKind, targetId],
    queryFn: () => Reviews.eligibility(targetKind, targetId),
    enabled: Boolean(session && targetId),
  });
  const eligibility = eligibilityQuery.data?.[0];
  const normalizedBody = body.trim();
  const bodyValid = normalizedBody.length === 0 || normalizedBody.length >= 10;

  const createMutation = useMutation({
    mutationFn: () => {
      if (!eligibility || !rating) throw new Error(t('ineligible'));
      const request = {
        targetKind,
        targetId,
        sourceKind: eligibility.sourceKind,
        sourceId: eligibility.sourceId,
        rating,
        body: normalizedBody || undefined,
      };
      const fingerprint = JSON.stringify(request);
      if (createAttempt.current?.fingerprint !== fingerprint) {
        createAttempt.current = { fingerprint, key: crypto.randomUUID() };
      }
      return Reviews.create(request, createAttempt.current.key);
    },
    onSuccess: async () => {
      createAttempt.current = null;
      setRating(null);
      setBody('');
      await Promise.all([
        queryClient.invalidateQueries({ queryKey: ['experience-reviews', targetKind, targetId] }),
        queryClient.invalidateQueries({ queryKey: ['experience-review-eligibility', targetKind, targetId] }),
      ]);
    },
  });

  const reportMutation = useMutation({
    mutationFn: (reviewId: string) => Directory.report({
      targetKind: 'review',
      targetId: reviewId,
      reasonCode: 'inappropriate_content',
    }),
  });

  const reviews = reviewsQuery.data?.pages.flatMap((page) => page.items) ?? [];
  const summary = reviewsQuery.data?.pages[0]?.summary;
  const summaryLabel = useMemo(() => {
    if (!summary || summary.count === 0) return t('empty');
    return t('summary', { average: Number(summary.average ?? 0).toFixed(1), count: summary.count });
  }, [summary, t]);

  return (
    <Card variant="outlined" component="section" aria-labelledby={`reviews-${targetKind}-${targetId}`}>
      <CardContent>
        <Stack spacing={2}>
          <Box>
            <Typography id={`reviews-${targetKind}-${targetId}`} variant="h5" fontWeight={800}>{title ?? t('title')}</Typography>
            <Stack direction="row" spacing={1} alignItems="center" mt={0.5}>
              <Rating value={summary?.average ?? 0} precision={0.1} readOnly aria-label={summaryLabel} />
              <Typography variant="body2" color="text.secondary">{summaryLabel}</Typography>
            </Stack>
          </Box>

          {session && eligibility && (
            <Stack spacing={1.25} sx={{ p: 2, borderRadius: 2, bgcolor: 'action.hover' }}>
              <Stack direction="row" spacing={1} alignItems="center">
                <VerifiedIcon color="success" fontSize="small" />
                <Typography fontWeight={700}>{t(`sources.${eligibility.sourceKind}`)}</Typography>
              </Stack>
              <Rating
                value={rating}
                onChange={(_, value) => setRating(value)}
                size="large"
                getLabelText={value => t('rate', { count: value })}
                aria-label={t('rating')}
              />
              <TextField
                label={t('comment')}
                value={body}
                onChange={(event) => setBody(event.target.value)}
                multiline
                minRows={3}
                inputProps={{ minLength: 10, maxLength: 2000 }}
                error={!bodyValid}
                helperText={!bodyValid ? t('commentLength') : `${normalizedBody.length}/2000`}
              />
              {createMutation.error && <Alert severity="error">{i18n.resolvedLanguage === 'es'
                ? friendlyErrorMessage(createMutation.error, t('publishFailed'))
                : createMutation.error instanceof Error ? createMutation.error.message : t('publishFailed')}</Alert>}
              <Button
                variant="contained"
                onClick={() => createMutation.mutate()}
                disabled={!rating || !bodyValid || createMutation.isPending}
                sx={{ alignSelf: 'flex-start' }}
              >
                {createMutation.isPending ? <CircularProgress size={20} color="inherit" /> : t('publish')}
              </Button>
            </Stack>
          )}

          {session && eligibilityQuery.isSuccess && !eligibility && (
            <Alert severity="info">{t('eligibility')}</Alert>
          )}
          {!session && <Alert severity="info">{t('signIn')}</Alert>}
          {reviewsQuery.isLoading && <CircularProgress size={24} />}
          {reviewsQuery.error && <Alert severity="error">{t('loadFailed')}</Alert>}

          {reviews.map((review, index) => (
            <Box key={review.id}>
              {index > 0 && <Divider sx={{ mb: 2 }} />}
              <Stack direction="row" spacing={1.25} alignItems="flex-start">
                <UserProfileLink partyId={review.author.partyId} label={review.author.name}><Avatar src={review.author.avatarUrl ?? undefined}>{review.author.name.slice(0, 1).toUpperCase()}</Avatar></UserProfileLink>
                <Box sx={{ flex: 1, minWidth: 0 }}>
                  <Stack direction={{ xs: 'column', sm: 'row' }} spacing={0.75} alignItems={{ sm: 'center' }}>
                    <UserProfileLink partyId={review.author.partyId}><Typography fontWeight={700}>{review.author.name}</Typography></UserProfileLink>
                    <Chip icon={<VerifiedIcon />} label={t('verified')} size="small" color="success" variant="outlined" />
                  </Stack>
                  <Rating value={review.rating} readOnly size="small" aria-label={t('stars', { value: review.rating })} />
                  {review.body && <MarkdownText sx={{ mt: 0.5, }}>{review.body}</MarkdownText>}
                  <Typography variant="caption" color="text.secondary">
                    {new Date(review.createdAt).toLocaleDateString(i18n.resolvedLanguage)}
                  </Typography>
                </Box>
                {session && (
                  <Tooltip title={t('report')}>
                    <IconButton
                      size="small"
                      aria-label={t('reportAuthor', { name: review.author.name })}
                      onClick={() => reportMutation.mutate(review.id)}
                      disabled={reportMutation.isPending}
                    >
                      <FlagOutlinedIcon fontSize="small" />
                    </IconButton>
                  </Tooltip>
                )}
              </Stack>
            </Box>
          ))}
          {reviewsQuery.hasNextPage && (
            <Button
              variant="outlined"
              onClick={() => { void reviewsQuery.fetchNextPage(); }}
              disabled={reviewsQuery.isFetchingNextPage}
              sx={{ alignSelf: 'flex-start' }}
            >
              {reviewsQuery.isFetchingNextPage ? t('loading') : t('more')}
            </Button>
          )}
          {reportMutation.isSuccess && <Alert severity="success">{t('reported')}</Alert>}
        </Stack>
      </CardContent>
    </Card>
  );
}
