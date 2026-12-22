import { useState } from 'react';
import { Alert, Button, Link, Stack, Typography } from '@mui/material';
import { useQuery } from '@tanstack/react-query';
import { useTranslation } from 'react-i18next';
import { serializeCsvCell } from '../utils/csv';
import { get } from '../api/client';
import type { components } from '../api/generated/types';

type ArtistSocialPost = components['schemas']['ArtistSocialPost'];

function validPublicPost(post: ArtistSocialPost): boolean {
  if (!post || typeof post.permalink !== 'string' || typeof post.platform !== 'string'
      || (post.summary !== undefined && typeof post.summary !== 'string')) return false;
  try {
    const url = new URL(post.permalink);
    const allowed = ['instagram', 'facebook', 'linkedin', 'tiktok'].includes(post.platform)
      && (url.hostname === post.platform + '.com' || url.hostname.endsWith('.' + post.platform + '.com')
        || (post.platform === 'facebook' && url.hostname === 'fb.watch'));
    return allowed && url.protocol === 'https:' && !url.username && !url.password && !url.port && !url.hash && !url.search && url.pathname !== '/';
  } catch {
    return false;
  }
}

export default function ArtistSocialPosts({ artistId }: { artistId: number }) {
  const { t } = useTranslation();
  const [platform, setPlatform] = useState('');
  const [copyStatus, setCopyStatus] = useState<'copied' | 'copyError' | null>(null);
  const posts = useQuery({
    queryKey: ['artist-public-social-posts', artistId],
    refetchInterval: 5 * 60_000,
    queryFn: async ({ signal }) => {
      const rows = await get<ArtistSocialPost[]>(`/artists/${artistId}/social-posts`, { signal });
      if (!Array.isArray(rows) || !rows.every(validPublicPost)) throw new Error('Invalid artist social feed');
      return rows;
    },
  });
  if (posts.isError) return <Alert severity="warning">{t('artistSocial.loadError')}</Alert>;
  if (!posts.data?.length) return null;
  const platforms = Array.from(new Set(posts.data.map(post => post.platform)));
  const selected = platforms.some(item => item === platform) ? platform : '';
  const visible = posts.data.filter(post => !selected || post.platform === selected);
  const latest = visible.slice(0, 30);
  function download(format: 'csv' | 'json') {
    const fields = ['platform', 'permalink', 'summary', 'postedAt'] as const;
    const content = format === 'json' ? JSON.stringify(latest, null, 2)
      : [fields.join(','), ...latest.map(post => fields.map(field => serializeCsvCell(post[field])).join(','))].join('\r\n');
    const url = URL.createObjectURL(new Blob([content], { type: format === 'csv' ? 'text/csv;charset=utf-8' : 'application/json' }));
    const anchor = document.createElement('a');
    anchor.href = url;
    anchor.download = `artist-${artistId}-posts.${format}`;
    anchor.click();
    setTimeout(() => URL.revokeObjectURL(url), 1000);
  }
  async function copyLinks() {
    try {
      await navigator.clipboard.writeText(latest.map(post => post.permalink).join('\n'));
      setCopyStatus('copied');
    } catch {
      setCopyStatus('copyError');
    }
  }
  return (
    <Stack component="section" spacing={1} aria-label={t('artistSocial.heading')}>
      <Typography component="h2" variant="h6">{t('artistSocial.heading')}</Typography>
      {platforms.length > 1 && <label>{t('artistSocial.platform')}{' '}
        <select value={selected} onChange={event => { setPlatform(event.target.value); setCopyStatus(null); }}>
          <option value="">{t('artistSocial.allPlatforms')}</option>
          {platforms.map(item => <option value={item} key={item}>{item}</option>)}
        </select>
      </label>}
      {visible.map((post, index) => (
        <Link key={`${post.permalink}-${index}`} href={post.permalink} target="_blank" rel="noopener noreferrer">
          {post.summary ? `${post.summary} · ${post.platform}` : t('artistSocial.openPost', { platform: post.platform })}
        </Link>
      ))}
      <Stack direction="row" flexWrap="wrap" aria-label={t('artistSocial.exports')}>
        <Button onClick={() => download('csv')}>CSV</Button>
        <Button onClick={() => download('json')}>JSON</Button>
        <Button onClick={() => void copyLinks()}>{t('artistSocial.copyLinks')}</Button>
      </Stack>
      {copyStatus && <Typography role="status">{t(`artistSocial.${copyStatus}`)}</Typography>}
    </Stack>
  );
}
