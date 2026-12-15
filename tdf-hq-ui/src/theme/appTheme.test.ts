import { getContrastRatio } from '@mui/material';
import { createAppTheme } from './appTheme';

const light = createAppTheme('light');
const dark = createAppTheme('dark');

function forBothModes(check: (theme: typeof light) => void) {
  check(light);
  check(dark);
}

it('keeps captions in sentence case and gives short labels the uppercase overline style', () => {
  forBothModes((theme) => {
    expect(theme.typography.caption.textTransform).toBeUndefined();
    expect(theme.typography.caption.letterSpacing).not.toBe('0.06em');
    expect(theme.typography.caption.fontWeight).not.toBe(600);
    expect(theme.typography.overline).toMatchObject({ textTransform: 'uppercase', fontWeight: 600, letterSpacing: '0.06em' });
  });
});

it('gives contained error and success buttons readable labels in both modes', () => {
  forBothModes((theme) => {
    expect(getContrastRatio(theme.palette.error.main, theme.palette.error.contrastText)).toBeGreaterThanOrEqual(4.5);
    expect(getContrastRatio(theme.palette.error.dark, theme.palette.error.contrastText)).toBeGreaterThanOrEqual(4.5);
    expect(getContrastRatio(theme.palette.success.main, theme.palette.success.contrastText)).toBeGreaterThanOrEqual(4.5);
    // Error text (alerts, field errors) is read on the page and paper backgrounds too.
    expect(getContrastRatio(theme.palette.error.main, theme.palette.background.paper)).toBeGreaterThanOrEqual(4.5);
  });
});

it('asks touch devices for 44px targets on buttons and icon buttons, small ones included', () => {
  forBothModes((theme) => {
    const coarse = '@media (pointer: coarse)';
    expect(theme.components?.MuiButton?.styleOverrides?.root).toMatchObject({ [coarse]: { minHeight: 44 } });
    expect(theme.components?.MuiIconButton?.styleOverrides?.root).toMatchObject({ [coarse]: { minWidth: 44, minHeight: 44 } });
    expect(theme.components?.MuiIconButton?.styleOverrides?.sizeSmall).toMatchObject({ [coarse]: { minWidth: 44, minHeight: 44 } });
  });
});

it('draws the resting field outline at 0.42 alpha and names no font that is not loaded', () => {
  expect(light.components?.MuiOutlinedInput?.styleOverrides?.root).toMatchObject({
    '& .MuiOutlinedInput-notchedOutline': { borderColor: 'rgba(0,0,0,0.42)' },
  });
  expect(dark.components?.MuiOutlinedInput?.styleOverrides?.root).toMatchObject({
    '& .MuiOutlinedInput-notchedOutline': { borderColor: 'rgba(255,255,255,0.42)' },
  });
  expect(String(light.typography.fontFamily)).not.toContain('Inter');
  expect(String(light.typography.fontFamily)).toMatch(/^system-ui/);
});
