import { useState } from 'react';
import { useMutation } from '@tanstack/react-query';
import { Alert, Button, MenuItem, Paper, Stack, TextField, Typography } from '@mui/material';
import AddIcon from '@mui/icons-material/Add';
import { Merch, createMerchIdempotencyKey, type MerchProduct, type MerchProductRequest } from '../../api/merch';
import { merchCategoryLabel, readMerchIntegerInput, readMerchMoneyInput } from '../../utils/merch';
import { merchSellerErrorMessage } from '../../services/merchSellerMessages';
import { draftFromProduct, emptyVariant, initialProduct, preorderReleaseAtFromDay, preorderReleaseDay, preorderReleaseMissing, readProductDraft, resolvedVariantName, type ProductDraft, type VariantDraft } from './productDraft';

const CATEGORIES = ['apparel', 'vinyl', 'cd', 'cassette', 'poster', 'accessory', 'limited_edition', 'bundle'] as const;

interface Props {
  storeId: string;
  language: 'es' | 'en';
  /** A saved product to correct. Without it the form creates a new draft. */
  product?: MerchProduct;
  onSaved: () => void;
  onCancel?: () => void;
}

/**
 * MKT-MERCH-GALLERY-001. Creates a product draft or corrects a saved one. Size
 * and colour are asked per variant because that is what a buyer chooses between.
 */
export default function MerchProductForm({ storeId, language, product, onSaved, onCancel }: Props) {
  const en = language === 'en';
  const editing = Boolean(product);
  const [draft, setDraft] = useState<ProductDraft>(() => (product ? draftFromProduct(product) : initialProduct()));
  const [createKey, setCreateKey] = useState(() => createMerchIdempotencyKey('product'));
  const madeToOrder = draft.availabilityMode === 'made_to_order';
  const setVariant = (index: number, change: Partial<VariantDraft>) => {
    const variants = [...draft.variants];
    variants[index] = { ...variants[index]!, ...change };
    setDraft({ ...draft, variants });
  };
  const prices = draft.variants.map((variant) => readMerchMoneyInput(variant.price, language, { required: true, positive: true }));
  const integers = draft.variants.map((variant) => ({
    weight: readMerchIntegerInput(variant.weightGrams, language, 1, 100000),
    stock: madeToOrder && !variant.stockLocked ? { value: 0, error: null } : readMerchIntegerInput(variant.stockOnHand, language),
  }));
  const leadTime = madeToOrder && draft.leadTimeDays.trim() ? readMerchIntegerInput(draft.leadTimeDays, language, 1, 180) : { value: null, error: null };
  const unnamed = draft.variants.some((variant) => !resolvedVariantName(variant, draft.variants.length));
  const preorder = draft.availabilityMode === 'preorder';
  const releaseMissing = preorderReleaseMissing(draft);
  const invalid = unnamed || releaseMissing || Boolean(leadTime.error) || prices.some((amount) => Boolean(amount.error))
    || integers.some((fields) => Boolean(fields.weight.error ?? fields.stock.error));

  const save = useMutation({
    mutationFn: () => {
      const read = readProductDraft(draft, language);
      if (!read.request) throw new Error(read.problems[0]?.message ?? 'Invalid product');
      const request: MerchProductRequest = read.request;
      return product ? Merch.updateProduct(storeId, product.id, request) : Merch.createProduct(storeId, request, createKey);
    },
    onSuccess: () => {
      if (!product) { setDraft(initialProduct()); setCreateKey(createMerchIdempotencyKey('product')); }
      onSaved();
    },
  });

  return (
    <Paper component="form" variant="outlined" sx={{ p: { xs: 2, sm: 3 }, borderRadius: 3 }} onSubmit={(event) => { event.preventDefault(); save.mutate(); }}>
      <Stack spacing={2}>
        <Typography component="h2" variant="h5" fontWeight={800}>
          {editing ? (en ? `Edit ${product!.name}` : `Editar ${product!.name}`) : (en ? 'New product draft' : 'Nuevo borrador de producto')}
        </Typography>
        <TextField required label={en ? 'Product name' : 'Nombre del producto'} value={draft.name} onChange={(event) => setDraft({ ...draft, name: event.target.value })} />
        <TextField required label="Slug" value={draft.slug} helperText={en ? 'The end of the product link. Lower case, digits and hyphens.' : 'El final del enlace del producto. Minúsculas, números y guiones.'} onChange={(event) => setDraft({ ...draft, slug: event.target.value.toLowerCase().replace(/[^a-z0-9-]/g, '-') })} />
        <TextField required multiline minRows={3} label={en ? 'Description' : 'Descripción'} value={draft.description} onChange={(event) => setDraft({ ...draft, description: event.target.value })} />
        <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
          <TextField select fullWidth label={en ? 'Category' : 'Categoría'} value={draft.category} onChange={(event) => setDraft({ ...draft, category: event.target.value as MerchProductRequest['category'] })}>
            {CATEGORIES.map((category) => <MenuItem key={category} value={category}>{merchCategoryLabel(category, language)}</MenuItem>)}
          </TextField>
          <TextField select fullWidth label={en ? 'Availability' : 'Disponibilidad'} value={draft.availabilityMode} onChange={(event) => setDraft({ ...draft, availabilityMode: event.target.value as MerchProductRequest['availabilityMode'] })}>
            <MenuItem value="in_stock">{en ? 'In stock' : 'En stock'}</MenuItem>
            <MenuItem value="preorder">{en ? 'Preorder' : 'Preventa'}</MenuItem>
            <MenuItem value="made_to_order">{en ? 'Made to order' : 'Bajo pedido'}</MenuItem>
          </TextField>
        </Stack>
        {preorder && <TextField
          required
          type="date"
          InputLabelProps={{ shrink: true }}
          label={en ? 'Day the preorder ships' : 'Día en que se entrega la preventa'}
          value={preorderReleaseDay(draft.preorderReleaseAt)}
          helperText={en ? 'Buyers see this day before paying.' : 'Quien compra ve este día antes de pagar.'}
          onChange={(event) => setDraft({ ...draft, preorderReleaseAt: preorderReleaseAtFromDay(event.target.value) })}
        />}
        {madeToOrder && <TextField
          inputProps={{ inputMode: 'numeric' }}
          label={en ? 'Days you need to make it (optional)' : 'Días que necesitas para hacerlo (opcional)'}
          value={draft.leadTimeDays}
          error={Boolean(leadTime.error)}
          helperText={leadTime.error ?? (en ? 'Buyers see this before paying. Delivery time is added on top.' : 'Quien compra lo ve antes de pagar. El tiempo de entrega se suma aparte.')}
          onChange={(event) => setDraft({ ...draft, leadTimeDays: event.target.value })}
        />}
        {draft.variants.map((variant, index) => (
          <Paper key={variant.id ?? `new-${index}`} variant="outlined" sx={{ p: 2 }}>
            <Stack direction="row" justifyContent="space-between" alignItems="center">
              <Typography fontWeight={800}>{en ? `Variant ${index + 1}` : `Variante ${index + 1}`}</Typography>
              {!variant.id && draft.variants.length > 1 && <Button size="small" onClick={() => setDraft({ ...draft, variants: draft.variants.filter((_item, position) => position !== index) })}>{en ? 'Remove' : 'Quitar'}</Button>}
            </Stack>
            <Stack spacing={2} mt={1}>
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
                <TextField fullWidth inputProps={{ maxLength: 80 }} label={en ? 'Size (optional)' : 'Talla (opcional)'} value={variant.size} onChange={(event) => setVariant(index, { size: event.target.value })} />
                <TextField fullWidth inputProps={{ maxLength: 80 }} label={en ? 'Colour (optional)' : 'Color (opcional)'} value={variant.color} onChange={(event) => setVariant(index, { color: event.target.value })} />
              </Stack>
              <TextField required label="SKU" helperText={en ? 'Your own short code for this variant, e.g. TEE-BLK-M.' : 'Tu propio código corto para esta variante, por ejemplo CAMI-NEG-M.'} value={variant.sku} onChange={(event) => setVariant(index, { sku: event.target.value })} />
              <TextField label={en ? 'Variant name' : 'Nombre de variante'} placeholder={resolvedVariantName({ ...variant, name: '' }, draft.variants.length)} helperText={en ? 'Leave empty to use size and colour.' : 'Déjalo vacío para usar la talla y el color.'} value={variant.name} onChange={(event) => setVariant(index, { name: event.target.value })} />
              <Stack direction={{ xs: 'column', sm: 'row' }} spacing={2}>
                <TextField required fullWidth inputProps={{ inputMode: 'decimal', maxLength: 32 }} error={Boolean(prices[index]?.error)} helperText={prices[index]?.error ?? (en ? 'Up to two decimals, e.g. 25.50.' : 'Hasta dos decimales, por ejemplo 25,50.')} label={en ? `Price (${variant.currency})` : `Precio (${variant.currency})`} value={variant.price} onChange={(event) => setVariant(index, { price: event.target.value })} />
                <TextField required fullWidth inputProps={{ inputMode: 'numeric' }} error={Boolean(integers[index]?.weight.error)} helperText={integers[index]?.weight.error ?? (en ? 'Whole grams, from 1 to 100000.' : 'Gramos enteros, de 1 a 100000.')} label={en ? 'Weight (grams)' : 'Peso (gramos)'} value={variant.weightGrams} onChange={(event) => setVariant(index, { weightGrams: event.target.value })} />
                {(!madeToOrder || variant.stockLocked) && <TextField required fullWidth disabled={variant.stockLocked} inputProps={{ inputMode: 'numeric' }} error={Boolean(integers[index]?.stock.error)} helperText={variant.stockLocked ? (en ? 'Already has orders: change it in Stock control.' : 'Ya tiene pedidos: cámbialo en Control de stock.') : (integers[index]?.stock.error ?? (en ? 'Whole units; enter 0 for none.' : 'Unidades enteras; usa 0 si no hay existencias.'))} label="Stock" value={variant.stockOnHand} onChange={(event) => setVariant(index, { stockOnHand: event.target.value })} />}
              </Stack>
            </Stack>
          </Paper>
        ))}
        <Button startIcon={<AddIcon />} sx={{ alignSelf: 'flex-start' }} onClick={() => setDraft({ ...draft, variants: [...draft.variants, { ...emptyVariant(), price: draft.variants[0]?.price ?? '10.00', weightGrams: draft.variants[0]?.weightGrams ?? '200', color: draft.variants[0]?.color ?? '' }] })}>
          {en ? 'Add variant' : 'Agregar variante'}
        </Button>
        <Typography variant="caption" color="text.secondary">{en ? 'One variant per size or colour you sell.' : 'Una variante por cada talla o color que vendes.'}</Typography>
        {unnamed && <Alert severity="info">{en ? 'Give each variant a size, a colour or a name.' : 'Pon a cada variante una talla, un color o un nombre.'}</Alert>}
        {save.isError && <Alert severity="error">{merchSellerErrorMessage(save.error, language, ['No pudimos guardar el producto. Revisa los datos e inténtalo de nuevo.', 'We could not save the product. Check the details and try again.'])}</Alert>}
        <Stack direction="row" spacing={1}>
          <Button type="submit" variant="contained" disabled={save.isPending || invalid}>{editing ? (en ? 'Save changes' : 'Guardar cambios') : (en ? 'Save draft' : 'Guardar borrador')}</Button>
          {onCancel && <Button onClick={onCancel} disabled={save.isPending}>{en ? 'Cancel' : 'Cancelar'}</Button>}
        </Stack>
        {!editing && <Typography variant="caption" color="text.secondary">{en ? 'After saving, upload at least one photo before submitting for review.' : 'Después de guardar, sube al menos una foto antes de enviarlo a revisión.'}</Typography>}
      </Stack>
    </Paper>
  );
}
