import { jest } from '@jest/globals';
import { useState } from 'react';
import { Dialog, TextField, Button } from '@mui/material';
import { fireEvent, render, screen } from '@testing-library/react';
import { useDiscardChangesGuard } from './useDiscardChangesGuard';

function Harness({ onClose }: { onClose: () => void }) {
  const [name, setName] = useState('Ana');
  const guard = useDiscardChangesGuard({ open: true, snapshot: JSON.stringify({ name }), onClose });
  return (
    <>
      <Dialog open onClose={guard.handleDialogClose} {...guard.interactionProps}>
        <TextField label="Nombre" value={name} onChange={(event) => setName(event.target.value)} />
        <Button onClick={guard.requestClose}>Cancelar</Button>
      </Dialog>
      {guard.discardDialog}
    </>
  );
}

describe('useDiscardChangesGuard', () => {
  it('closes straight away while the form is untouched', () => {
    const onClose = jest.fn();
    render(<Harness onClose={onClose} />);
    fireEvent.click(screen.getByRole('button', { name: 'Cancelar' }));
    expect(onClose).toHaveBeenCalledTimes(1);
    expect(screen.queryByText('¿Descartar los cambios?')).toBeNull();
  });

  it('ignores the backdrop and asks before discarding a dirty form', () => {
    const onClose = jest.fn();
    render(<Harness onClose={onClose} />);
    fireEvent.change(screen.getByLabelText('Nombre'), { target: { value: 'Ana María' } });

    const backdrop = document.querySelector('.MuiBackdrop-root');
    expect(backdrop).not.toBeNull();
    fireEvent.click(backdrop!);
    expect(onClose).not.toHaveBeenCalled();
    expect(screen.queryByText('¿Descartar los cambios?')).toBeNull();

    fireEvent.click(screen.getByRole('button', { name: 'Cancelar' }));
    expect(onClose).not.toHaveBeenCalled();
    expect(screen.getByText('¿Descartar los cambios?')).toBeTruthy();

    fireEvent.click(screen.getByRole('button', { name: 'Seguir editando' }));
    expect(onClose).not.toHaveBeenCalled();

    // The confirmation is still fading out, so the form behind it is momentarily aria-hidden.
    fireEvent.click(screen.getByRole('button', { name: 'Cancelar', hidden: true }));
    fireEvent.click(screen.getByRole('button', { name: 'Descartar' }));
    expect(onClose).toHaveBeenCalledTimes(1);
  });

  it('is clean again when the person restores the original value', () => {
    const onClose = jest.fn();
    render(<Harness onClose={onClose} />);
    fireEvent.change(screen.getByLabelText('Nombre'), { target: { value: 'Otra' } });
    fireEvent.change(screen.getByLabelText('Nombre'), { target: { value: 'Ana' } });
    fireEvent.click(screen.getByRole('button', { name: 'Cancelar' }));
    expect(onClose).toHaveBeenCalledTimes(1);
  });
});
