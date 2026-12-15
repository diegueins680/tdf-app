// Run with Node >= 24. Check the production decision against a relational specification.
import assert from 'node:assert/strict';
import { bookingTrackingMethods, bookingTransferAction } from '../../tdf-hq-ui/src/utils/bookingTransferAction.ts';

const admitted = [
  ['absent', 'select'],
  ['bank_transfer/awaiting_evidence', 'submit'],
  ['bank_transfer/rejected', 'submit'],
];
const now = Date.UTC(2026, 0, 1);
let checked = 0;
for (const paymentStatus of ['awaiting_payment', 'failed', 'processing', 'paid', 'other']) {
  for (const deadline of [now - 1, now, now + 1, NaN]) {
    for (const offered of [false, true]) {
      const evidence = [null];
      for (const paymentMethod of ['bank_transfer', 'cash', 'pos', 'unknown']) {
        for (const status of ['awaiting_evidence', 'rejected', 'submitted', 'under_review', 'approved', 'other']) {
          evidence.push({ paymentMethod, status });
        }
      }
      for (const manualPayment of evidence) {
        const row = manualPayment ? manualPayment.paymentMethod + '/' + manualPayment.status : 'absent';
        const allowed = offered && deadline > now && ['awaiting_payment', 'failed'].includes(paymentStatus);
        const expected = allowed ? admitted.find(([key]) => key === row)?.[1] ?? null : null;
        const order = { paymentStatus, manualPayment, paymentMethods: offered ? ['bank_transfer'] : [],
          holdExpiresAt: Number.isFinite(deadline) ? new Date(deadline).toISOString() : 'invalid' };
        assert.equal(bookingTransferAction(order, now), expected, JSON.stringify(order));
        checked++;
      }
    }
  }
}
console.log('Verified ' + checked + ' decisions');

const catalog = ['datafast', 'paypal', 'bank_transfer', 'placetopay_card', 'placetopay_bank_redirect',
  'placetopay_deuna_qr', 'payphone_card', 'payphone_wallet'];
let offersChecked = 0;
for (let mask = 0; mask < 2 ** catalog.length; mask++) {
  const offered = catalog.filter((_, bit) => (mask & (1 << bit)) !== 0);
  for (const configured of [false, true]) {
    for (const paymentStatus of ['awaiting_payment', 'failed', 'other']) {
      for (const active of [false, true]) {
        for (const status of [null, 'awaiting_evidence', 'rejected', 'submitted', 'under_review', 'approved']) {
          const order = { paymentStatus, holdExpiresAt: new Date(now + Number(active)).toISOString(),
            manualPayment: status && { paymentMethod: 'bank_transfer', status }, paymentMethods: [...offered, 'unknown'] };
          const open = paymentStatus !== 'other' && active && [null, 'awaiting_evidence', 'rejected'].includes(status);
          const expected = open ? offered.filter(method => configured || method !== 'paypal') : [];
          const menu = bookingTrackingMethods(order, now, configured);
          assert.deepEqual(menu, expected, JSON.stringify(order));
          const filteredOrder = { ...order, paymentMethods: menu };
          assert.deepEqual(bookingTrackingMethods(filteredOrder, now, configured), menu, JSON.stringify(order));
          offersChecked++;
        }
      }
    }
  }
}
console.log('Verified ' + offersChecked + ' recovery menus');
