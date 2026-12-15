import { act, fireEvent, render, screen } from '@testing-library/react';
import MediaFrame from './MediaFrame';
import { claimMedia, releaseMedia } from '../player/mediaPlayback';

it('unloads one embedded provider before another provider or a native source can play', () => {
  const view = render(<><MediaFrame title="Sesión A" src="about:blank" /><MediaFrame title="Sesión B" src="about:blank" /></>);
  fireEvent.click(screen.getByRole('button', { name: 'Reproducir Sesión A' }));
  expect(view.container.querySelectorAll('iframe')).toHaveLength(1);
  expect(screen.getByTitle('Sesión A')).toBeTruthy();
  fireEvent.click(screen.getByRole('button', { name: 'Reproducir Sesión B' }));
  expect(view.container.querySelectorAll('iframe')).toHaveLength(1);
  expect(screen.getByTitle('Sesión B')).toBeTruthy();
  const native = {};
  act(() => claimMedia(native, () => undefined));
  expect(view.container.querySelectorAll('iframe')).toHaveLength(0);
  releaseMedia(native);
});
