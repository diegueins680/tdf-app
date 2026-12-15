import { Box, Button, type BoxProps } from '@mui/material';
import { useEffect, useRef, useState } from 'react';
import { claimMedia, releaseMedia } from '../player/mediaPlayback';

// Cross-origin providers cannot reliably be paused by their parent. Only mount
// their browsing context while it holds the shared playback slot.
export default function MediaFrame({ src, title, sx, ...props }: BoxProps<'iframe'>) {
  const owner = useRef({});
  const frame = useRef<HTMLIFrameElement>(null);
  const [open, setOpen] = useState(false);
  useEffect(() => {
    const token = owner.current;
    return () => releaseMedia(token);
  }, []);
  if (open) return <Box component="iframe" ref={frame} src={src} title={title} sx={sx} {...props} />;
  return <Box sx={sx} display="grid" alignItems="center" justifyContent="center">
    <Button onClick={() => {
      claimMedia(owner.current, () => {
        if (frame.current) frame.current.src = 'about:blank';
        setOpen(false);
      });
      setOpen(true);
    }}>Reproducir {title}</Button>
  </Box>;
}
