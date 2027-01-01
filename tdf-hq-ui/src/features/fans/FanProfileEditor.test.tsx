import { jest } from '@jest/globals';
import { useState } from 'react';
import { fireEvent, render, screen } from '@testing-library/react';
import type { FanProfileUpdate } from '../../api/types';
import { FanProfileEditor } from './FanProfileEditor';

const profileDraft: FanProfileUpdate = {
  fpuDisplayName: 'Ada Fan',
  fpuAvatarUrl: 'https://cdn.example.com/avatar.jpg',
  fpuFavoriteGenreIds: ['genre-soul', 'genre-indie'],
  fpuBio: 'Always at the front row.',
  fpuCity: 'Quito',
};

function FanProfileEditorHarness({
  genreCatalogError = false,
  genreCatalogReady = true,
  onSave = () => undefined,
}: {
  genreCatalogError?: boolean;
  genreCatalogReady?: boolean;
  onSave?: () => void;
}) {
  const [draft, setDraft] = useState<FanProfileUpdate>(profileDraft);

  return (
    <FanProfileEditor
      displayNameFallback="Ada"
      genreCatalogError={genreCatalogError}
      genreCatalogReady={genreCatalogReady}
      genreOptions={[
        { id: 'genre-soul', name: 'Soul' },
        { id: 'genre-indie', name: 'Indie' },
      ]}
      profileReady
      profileDraft={draft}
      saving={false}
      setProfileDraft={setDraft}
      onPhotoSaved={() => undefined}
      onSave={onSave}
    />
  );
}

describe('FanProfileEditor', () => {
  it('edits profile fields and calls save', () => {
    const onSave = jest.fn();

    render(<FanProfileEditorHarness onSave={onSave} />);

    const displayNameInput = screen.getByLabelText('Nombre público');
    fireEvent.change(displayNameInput, { target: { value: 'Ada Club' } });
    fireEvent.click(screen.getByRole('button', { name: 'Guardar perfil' }));

    expect(displayNameInput.value).toBe('Ada Club');
    expect(onSave).toHaveBeenCalledTimes(1);
  });

  it('removes the photo from the draft', () => {
    render(<FanProfileEditorHarness />);

    expect(screen.getByRole('button', { name: 'Cambiar foto' })).toBeTruthy();
    fireEvent.click(screen.getByRole('button', { name: 'Quitar' }));

    expect(screen.queryByRole('button', { name: 'Quitar' })).toBeNull();
    expect(screen.getByRole('button', { name: 'Agregar foto' })).toBeTruthy();
    expect(screen.queryByRole('img')).toBeNull();
  });

  it('opens the photo editor instead of taking pasted links', () => {
    render(<FanProfileEditorHarness />);

    expect(screen.queryByPlaceholderText('https://...')).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Cambiar foto de perfil' }));

    expect(screen.getByRole('dialog')).toBeTruthy();
  });

  it('blocks profile writes when the canonical genre catalog is unavailable', () => {
    const onSave = jest.fn();
    render(
      <FanProfileEditorHarness
        genreCatalogError
        genreCatalogReady={false}
        onSave={onSave}
      />,
    );

    const saveButton = screen.getByRole('button', { name: 'Guardar perfil' });
    expect(saveButton.hasAttribute('disabled')).toBe(true);
    expect(screen.getByText('No se pudo cargar el catálogo de géneros. Intenta nuevamente antes de guardar.'))
      .not.toBeNull();
    fireEvent.click(saveButton);
    expect(onSave).not.toHaveBeenCalled();
  });
});
