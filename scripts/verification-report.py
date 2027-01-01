#!/usr/bin/env python3
"""Exact-candidate assurance report. No test/model-to-implementation promotion."""
import argparse
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from datetime import datetime, timezone
import hashlib
import json
import os
from pathlib import Path
import subprocess
import sys

ROOT = Path(__file__).resolve().parent.parent
STATUSES = ('PROVEN', 'REFUTED', 'UNPROVEN', 'NOT_APPLICABLE')
ARITHMETIC_EXPECTATIONS = {
    f'{name}-{kind}': expected
    for name in ('capture', 'refund')
    for kind, expected in (('safety', 'unsat'), ('admission', 'unsat'),
                           ('witness-0', 'sat'), ('witness-1', 'sat'),
                           ('legacy-counterexample', 'sat'),
                           ('caller-precondition', 'unsat'), ('caller-witness', 'sat'),
                           ('caller-control', 'sat'))
}

# These inventories are defined by the consumer, independently of producer labels.
AUTHORIZATION_CLAIMS = ('strict-admin', 'module-access', 'ingestion-admission')
AUTHORIZATION_LEMMAS = ('cardinality-nonnegative', 'cardinality-zero', 'cardinality-sum')
RECOVERY_CLAIMS = ('window-equivalence', 'schema-correspondence',
                   'issuance-admission', 'issuance-exact')
OVERLAP_CLAIMS = ('overlap-equivalence', 'overlap-symmetry')
NUMERIC_WIRE_CLAIMS = ('numeric-exact', 'sql-agreement')
DEPOSIT_POLICY_CLAIMS = ('policy-validation', 'deposit-admission', 'deposit-bounds')
DOMO_CANCEL_CLAIMS = ('policy-validation', 'retention-rate', 'refund-exact',
                      'refund-within-collected', 'balance-refunded')
CART_AMOUNT_CLAIMS = ('subtotal-admission', 'subtotal-exact', 'narrow-exact')
PAYMENT_AUTHORIZATION_CLAIMS = ('lifecycle-validation', 'authorize-contract', 'void-admission', 'void-release')
TIP_FEE_CLAIMS = ('fee-exact', 'fee-bounds')
AGREEMENT_FEE_CLAIMS = ('fee-admission', 'fee-exact', 'fee-bounds')
AGREEMENT_SPLIT_CLAIMS = ('split-admission', 'split-parts', 'split-provider-bears-fee', 'split-platform-bears-fee')
AGREEMENT_COMMISSION_CLAIMS = ('due-on-deposit', 'due-on-balance', 'due-bounds', 'due-total')
AGREEMENT_AMOUNTS_CLAIMS = ('amounts-admission', 'amounts-commission', 'amounts-deposit', 'amounts-bounds')
CLASSIFIED_SLOTS_CLAIMS = ('accept-admission', 'accept-consumes-one', 'release-returns-one', 'accept-then-release')
NEGOTIATION_ROUNDS_CLAIMS = ('round-limit', 'counter-rounds', 'acceptance-fits')
OFFER_AMOUNT_CLAIMS = ('fixed-exact', 'negotiable-non-negative', 'accepted-amount-bounds')
AGREEMENT_COMPLETION_CLAIMS = ('completion-waits-for-balance', 'completion-completes-otherwise', 'cancel-rule')
NEGOTIATION_TURN_CLAIMS = ('accept-turn', 'counter-turn', 'one-side-at-a-time', 'last-mover-waits', 'closed-offers-refuse')
SUITE_PATHS = ('scripts/lib/smt_suite.py', 'scripts/lib/haskell_expr.py', 'scripts/lib/function_contract.py', 'scripts/lib/unicode_tables.json',
          'tdf-hq/stack.yaml', 'scripts/test-function-suites.py',
               'formal/system/function-contracts.md')
# Requirements whose whole normative content is the contract of one recognized
# pure function or guard expression, with the complete set of source-derived
# obligations that discharges it. The register must declare the same set; a
# requirement outside this consumer inventory can never be PROVEN here.
FUNCTION_CONTRACTS = {
    'AUTH-PREDICATE-STRICT-ADMIN-001': ('AUTH-ARTIST-INVITE-001:strict-admin',),
    'AUTH-PREDICATE-MODULE-ACCESS-001': ('AUTH-REGISTRY-001:module-access',),
    'AUTH-PREDICATE-INGESTION-GUARD-001': ('AUTH-REGISTRY-001:ingestion-admission',),
    'PAY-ARITHMETIC-CAPTURE-001': tuple('SYS-MONEY-001:' + kind for kind in
                                        ('safety', 'admission', 'caller-precondition')),
    'PAY-ARITHMETIC-REFUND-001': tuple('SYS-MONEY-002:' + kind for kind in
                                       ('safety', 'admission', 'caller-precondition')),
    'ID-RECOVERY-WINDOW-ARITHMETIC-001': tuple('ID-SESSION-003:' + claim for claim in RECOVERY_CLAIMS),
    'SCHOOL-SLOT-OVERLAP-PREDICATE-001': tuple('SCHOOL-SLOT-OVERLAP-PREDICATE-001:' + claim
                                               for claim in OVERLAP_CLAIMS),
    'PAY-MUSIC-NUMERIC-WIRE-001': tuple('PAY-MUSIC-NUMERIC-WIRE-001:' + claim
                                        for claim in NUMERIC_WIRE_CLAIMS),
    'PAY-DEPOSIT-POLICY-FUNCTION-001': tuple('PAY-DEPOSIT-POLICY-FUNCTION-001:' + claim
                                             for claim in DEPOSIT_POLICY_CLAIMS),
    'PAY-DOMO-CANCEL-REFUND-FUNCTION-001': tuple('PAY-DOMO-CANCEL-REFUND-FUNCTION-001:' + claim
                                                 for claim in DOMO_CANCEL_CLAIMS),
    'PAY-CART-SUBTOTAL-FUNCTION-001': tuple('PAY-CART-SUBTOTAL-FUNCTION-001:' + claim
                                            for claim in CART_AMOUNT_CLAIMS),
    'PAY-AUTHORIZATION-VOID-FUNCTION-001': tuple('PAY-AUTHORIZATION-VOID-FUNCTION-001:' + claim
                                                 for claim in PAYMENT_AUTHORIZATION_CLAIMS),
    'PAY-TIP-PLATFORM-FEE-FUNCTION-001': tuple('PAY-TIP-PLATFORM-FEE-FUNCTION-001:' + claim
                                               for claim in TIP_FEE_CLAIMS),
    'MKT-AGREEMENT-PROCESSING-FEE-FUNCTION-001': tuple('MKT-AGREEMENT-PROCESSING-FEE-FUNCTION-001:' + claim
                                                       for claim in AGREEMENT_FEE_CLAIMS),
    'MKT-AGREEMENT-PAYMENT-SPLIT-FUNCTION-001': tuple('MKT-AGREEMENT-PAYMENT-SPLIT-FUNCTION-001:' + claim
                                                      for claim in AGREEMENT_SPLIT_CLAIMS),
    'MKT-AGREEMENT-COMMISSION-DUE-FUNCTION-001': tuple('MKT-AGREEMENT-COMMISSION-DUE-FUNCTION-001:' + claim
                                                       for claim in AGREEMENT_COMMISSION_CLAIMS),
    'MKT-AGREEMENT-AMOUNTS-FUNCTION-001': tuple('MKT-AGREEMENT-AMOUNTS-FUNCTION-001:' + claim
                                                for claim in AGREEMENT_AMOUNTS_CLAIMS),
    'MKT-CLASSIFIED-SLOTS-FUNCTION-001': tuple('MKT-CLASSIFIED-SLOTS-FUNCTION-001:' + claim
                                               for claim in CLASSIFIED_SLOTS_CLAIMS),
    'MKT-NEGOTIATION-ROUNDS-FUNCTION-001': tuple('MKT-NEGOTIATION-ROUNDS-FUNCTION-001:' + claim
                                                 for claim in NEGOTIATION_ROUNDS_CLAIMS),
    'MKT-OFFER-AMOUNT-FUNCTION-001': tuple('MKT-OFFER-AMOUNT-FUNCTION-001:' + claim
                                           for claim in OFFER_AMOUNT_CLAIMS),
    'MKT-AGREEMENT-COMPLETION-FUNCTION-001': tuple('MKT-AGREEMENT-COMPLETION-FUNCTION-001:' + claim
                                                   for claim in AGREEMENT_COMPLETION_CLAIMS),
    'MKT-NEGOTIATION-TURN-FUNCTION-001': tuple('MKT-NEGOTIATION-TURN-FUNCTION-001:' + claim
                                               for claim in NEGOTIATION_TURN_CLAIMS),
}
ARITHMETIC_SOURCE = 'tdf-hq/src/TDF/Commerce/StateMachine.hs'
SUITES = {
    'authorization': {
        'contract': 'formal/system/auth-predicates.json',
        'script': 'scripts/verify-auth-predicates.py',
        'claims': AUTHORIZATION_CLAIMS, 'lemmas': AUTHORIZATION_LEMMAS,
        'expectations': {
            **{identity: 'unsat' for identity in AUTHORIZATION_CLAIMS + AUTHORIZATION_LEMMAS},
            **{f'{identity}-witness-{value}': 'sat' for identity in AUTHORIZATION_CLAIMS
               for value in ('true', 'false')},
            **{'control-' + identity: 'sat' for identity in
               ('drop-coherence', 'admit-operational-role', 'allow-zero-identity',
                'drop-module-grant', 'module-implies-admin')},
        },
    },
    'recovery': {
        'contract': 'formal/system/recovery-expiry-arithmetic.json',
        'script': 'scripts/verify-recovery-expiry.py',
        'claims': RECOVERY_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in RECOVERY_CLAIMS},
            **{f'witness-{issued}-{offset}': 'sat' for issued in (0, 2**63 - 1 - 900)
               for offset in (0, 899)},
            'witness-overflow-rejection': 'sat',
            **{'control-' + identity: 'sat' for identity in
               ('inclusive-deadline', 'future-issuance', 'validator-lifetime',
                'database-lifetime', 'issuance-lifetime')},
        },
    },
    'overlap': {
        'contract': 'formal/system/interval-overlap.json',
        'script': 'scripts/verify-interval-overlap.py',
        'paths': SUITE_PATHS,
        'claims': OVERLAP_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in OVERLAP_CLAIMS},
            'witness-overlapping': 'sat', 'witness-touching': 'sat',
            'control-closed-comparison': 'sat', 'control-one-sided': 'sat',
        },
    },
    'numericwire': {
        'contract': 'formal/system/music-numeric-wire.json',
        'script': 'scripts/verify-music-numeric-wire.py',
        'paths': SUITE_PATHS,
        'claims': NUMERIC_WIRE_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in NUMERIC_WIRE_CLAIMS},
            'witness-upper-bound': 'sat', 'witness-lower-bound': 'sat', 'witness-text-branch': 'sat',
            'control-wider-bound': 'sat', 'control-no-lower-guard': 'sat', 'control-database-bound': 'sat',
        },
    },
    'depositpolicy': {
        'contract': 'formal/system/deposit-policy-function.json',
        'script': 'scripts/verify-deposit-policy.py',
        'paths': SUITE_PATHS, 'claims': DEPOSIT_POLICY_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in DEPOSIT_POLICY_CLAIMS},
            'witness-deposit-raised-to-minimum': 'sat', 'witness-share-exceeded': 'sat',
            **{'control-' + identity: 'sat' for identity in
               ('floor-zero', 'deposit-may-equal-total', 'share-inclusive', 'validator-rejects-zero-minimum')},
        },
    },
    'domocancel': {
        'contract': 'formal/system/domo-cancellation-refund-function.json',
        'script': 'scripts/verify-domo-cancellation-refund.py',
        'paths': SUITE_PATHS, 'claims': DOMO_CANCEL_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in DOMO_CANCEL_CLAIMS},
            'witness-partial-window': 'sat', 'witness-tdf-refunds-all': 'sat',
            'witness-unrepresentable-total-wraps': 'sat',
            **{'control-' + identity: 'sat' for identity in
               ('round-down', 'full-refund-threshold-exclusive', 'negative-deposit-kept',
                'balance-withheld', 'validator-admits-10001')},
        },
    },
    'cartamount': {
        'contract': 'formal/system/cart-amount-function.json',
        'script': 'scripts/verify-cart-amount.py',
        'paths': SUITE_PATHS, 'claims': CART_AMOUNT_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in CART_AMOUNT_CLAIMS},
            'witness-large-subtotal-accepted': 'sat', 'witness-overflow-rejected': 'sat',
            'witness-narrow-below-minimum-wraps': 'sat',
            **{'control-' + identity: 'sat' for identity in
               ('zero-quantity', 'zero-price-rejected', 'maximum-rejected', 'narrow-before-multiplying')},
        },
    },
    'paymentauthorization': {
        'contract': 'formal/system/payment-authorization-function.json',
        'script': 'scripts/verify-payment-authorization.py',
        'paths': SUITE_PATHS, 'claims': PAYMENT_AUTHORIZATION_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in PAYMENT_AUTHORIZATION_CLAIMS},
            'witness-full-void': 'sat', 'witness-void-after-partial-capture': 'sat',
            'witness-partial-authorization': 'sat', 'witness-unvalidated-void-wraps': 'sat',
            **{'control-' + identity: 'sat' for identity in
               ('authorization-below-amount-only', 'partial-void', 'authorization-kept-after-void',
                'void-always-voided', 'authorized-above-amount-accepted')},
        },
    },
    'tipfee': {
        'contract': 'formal/system/artist-tip-fee-function.json',
        'script': 'scripts/verify-artist-tip-fee.py',
        'paths': SUITE_PATHS, 'claims': TIP_FEE_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in TIP_FEE_CLAIMS},
            'witness-rounds-down': 'sat', 'witness-exact-tenth': 'sat', 'witness-unsafe-amount-wraps': 'sat',
            **{'control-' + identity: 'sat' for identity in
               ('higher-rate', 'whole-amount-as-fee', 'rounded-up')},
        },
    },
    'agreementfee': {
        'contract': 'formal/system/agreement-processing-fee-function.json',
        'script': 'scripts/verify-agreement-processing-fee.py',
        'paths': SUITE_PATHS, 'claims': AGREEMENT_FEE_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in AGREEMENT_FEE_CLAIMS},
            **{'witness-' + identity: 'sat' for identity in
               ('rounds-up', 'fixed-part-added', 'capped-at-amount', 'zero-fee', 'largest-inputs')},
            **{'control-' + identity: 'sat' for identity in
               ('zero-amount-admitted', 'rate-above-whole-admitted', 'negative-fixed-admitted',
                'rounded-down', 'fixed-part-dropped', 'cap-removed')},
        },
    },
    'agreementsplit': {
        'contract': 'formal/system/agreement-payment-split-function.json',
        'script': 'scripts/verify-agreement-payment-split.py',
        'paths': SUITE_PATHS, 'claims': AGREEMENT_SPLIT_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in AGREEMENT_SPLIT_CLAIMS},
            **{'witness-' + identity: 'sat' for identity in
               ('three-positive-parts', 'payer-changes-provider-part', 'platform-absorbs-fee',
                'fee-above-commission', 'fee-takes-whole-charge', 'largest-inputs')},
            **{'control-' + identity: 'sat' for identity in
               ('zero-amount-admitted', 'negative-commission-admitted', 'fee-not-capped', 'commission-not-capped',
                'provider-gets-remainder-before-commission', 'platform-keeps-full-commission',
                'provider-spared-the-fee')},
        },
    },
    'agreementcommission': {
        'contract': 'formal/system/agreement-commission-due-function.json',
        'script': 'scripts/verify-agreement-commission-due.py',
        'paths': SUITE_PATHS, 'claims': AGREEMENT_COMMISSION_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in AGREEMENT_COMMISSION_CLAIMS},
            **{'witness-' + identity: 'sat' for identity in
               ('deposit-covers-commission', 'deposit-below-commission', 'shortfall-carried-to-balance',
                'nothing-left-for-balance', 'largest-inputs', 'negative-commission-wraps')},
            **{'control-' + identity: 'sat' for identity in
               ('deposit-due-not-capped', 'negative-deposit-due', 'balance-ignores-collected',
                'negative-collected-raises-due', 'balance-due-below-zero', 'balance-assumes-nominal-deposit')},
        },
    },
    'agreementamounts': {
        'contract': 'formal/system/agreement-amounts-function.json',
        'script': 'scripts/verify-agreement-amounts.py',
        'paths': SUITE_PATHS, 'claims': AGREEMENT_AMOUNTS_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in AGREEMENT_AMOUNTS_CLAIMS},
            **{'witness-' + identity: 'sat' for identity in
               ('commission-rounds-down', 'deposit-rounds-up', 'deposit-rounds-down', 'half-goes-up',
                'no-deposit', 'largest-inputs')},
            **{'control-' + identity: 'sat' for identity in
               ('zero-amount-admitted', 'commission-rate-above-whole-admitted', 'negative-deposit-rate-admitted',
                'commission-rounded-up', 'deposit-rounded-down', 'balance-is-whole-amount')},
        },
    },
    'classifiedslots': {
        'contract': 'formal/system/classified-slots-function.json',
        'script': 'scripts/verify-classified-slots.py',
        'paths': SUITE_PATHS, 'claims': CLASSIFIED_SLOTS_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in CLASSIFIED_SLOTS_CLAIMS},
            **{'witness-' + identity: 'sat' for identity in
               ('last-slot-accepted', 'no-slot-left', 'release-below-total', 'release-capped-at-total',
                'largest-count-wraps')},
            **{'control-' + identity: 'sat' for identity in
               ('accept-with-no-slot', 'accept-consumes-nothing', 'accept-consumes-two', 'release-not-capped',
                'release-returns-nothing', 'release-refills-all')},
        },
    },
    'negotiationrounds': {
        'contract': 'formal/system/negotiation-rounds-function.json',
        'script': 'scripts/verify-negotiation-rounds.py',
        'paths': SUITE_PATHS, 'claims': NEGOTIATION_ROUNDS_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in NEGOTIATION_ROUNDS_CLAIMS},
            **{'witness-' + identity: 'sat' for identity in
               ('first-counter', 'last-counter', 'initial-round-refused', 'final-round-refused')},
            **{'control-' + identity: 'sat' for identity in
               ('eleven-rounds', 'counter-in-final-round', 'counter-as-first-round', 'no-upper-limit')},
        },
    },
    'agreementcompletion': {
        'contract': 'formal/system/agreement-completion-function.json',
        'script': 'scripts/verify-agreement-completion.py',
        'paths': SUITE_PATHS, 'claims': AGREEMENT_COMPLETION_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in AGREEMENT_COMPLETION_CLAIMS},
            **{'witness-' + identity: 'sat' for identity in
               ('balance-owed-on-platform', 'nothing-owed-on-platform', 'off-platform-completes',
                'cancel-before-deposit', 'cancel-refused-after-deposit')},
            **{'control-' + identity: 'sat' for identity in
               ('off-platform-waits-for-balance', 'zero-balance-waits', 'owed-balance-completes',
                'owed-balance-goes-elsewhere', 'cancel-after-deposit', 'cancel-refused-off-platform')},
        },
    },
    'negotiationturn': {
        'contract': 'formal/system/negotiation-turn-function.json',
        'script': 'scripts/verify-negotiation-turn.py',
        'paths': SUITE_PATHS, 'claims': NEGOTIATION_TURN_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in NEGOTIATION_TURN_CLAIMS},
            **{'witness-' + identity: 'sat' for identity in
               ('author-accepts-first-offer', 'author-counters-first-offer', 'applicant-accepts-counter',
                'applicant-counters-back', 'accepted-offer-refuses')},
            **{'control-' + identity: 'sat' for identity in
               ('author-accepts-own-counter', 'shortlisted-offer-not-acceptable', 'applicant-accepts-own-offer',
                'author-counters-accepted-offer', 'viewed-offer-not-counterable',
                'applicant-counters-any-open-offer')},
        },
    },
    'offeramount': {
        'contract': 'formal/system/offer-amount-function.json',
        'script': 'scripts/verify-offer-amount.py',
        'paths': SUITE_PATHS, 'claims': OFFER_AMOUNT_CLAIMS, 'lemmas': (),
        'expectations': {
            **{identity: 'unsat' for identity in OFFER_AMOUNT_CLAIMS},
            **{'witness-' + identity: 'sat' for identity in
               ('fixed-exact-amount', 'fixed-other-amount', 'fixed-without-reference',
                'negotiable-below-reference', 'negotiable-without-amount', 'negative-fixed-reference')},
            **{'control-' + identity: 'sat' for identity in
               ('fixed-without-reference', 'fixed-any-amount', 'suggested-treated-as-fixed',
                'negotiable-refuses-zero', 'negotiable-requires-amount', 'negotiable-negative-amount')},
        },
    },
}
# Function contracts whose producer is built on scripts/lib/function_contract.py. One row per
# requirement: suite name -> (requirement, file name stem, claims, witnesses, controls). The stem
# names formal/system/<stem>-function.json and scripts/verify-<stem>.py.
GENERIC_FUNCTION_SUITES = {
    'coursebasispoints': ('PAY-COURSE-BASIS-POINTS-FUNCTION-001', 'course-basis-points',
        ('rounding', 'whole-and-nothing', 'bounds'),
        ('half-rounds-up', 'below-half-rounds-down', 'fifteen-percent', 'negative-half-rounds-up'),
        ('truncates', 'rounds-up', 'per-mille', 'above-the-amount')),
    'domobasispoints': ('PAY-DOMO-BASIS-POINTS-FUNCTION-001', 'domo-basis-points',
        ('rounding', 'whole-and-nothing', 'bounds'),
        ('half-rounds-up', 'below-half-rounds-down', 'fifteen-percent', 'negative-half-rounds-up'),
        ('truncates', 'rounds-up', 'per-mille', 'above-the-amount')),
    'ticketbasispoints': ('EVT-TICKET-BASIS-POINTS-FUNCTION-001', 'ticket-basis-points',
        ('rounding', 'whole-and-nothing', 'bounds'),
        ('half-rounds-up', 'below-half-rounds-down', 'fifteen-percent', 'negative-half-rounds-up'),
        ('truncates', 'rounds-up', 'per-mille', 'above-the-amount')),
    'servicebasispoints': ('BOOK-SERVICE-BASIS-POINTS-FUNCTION-001', 'service-basis-points',
        ('rounding', 'whole-and-nothing', 'bounds'),
        ('half-rounds-up', 'below-half-rounds-down', 'fifteen-percent', 'negative-half-rounds-up'),
        ('truncates', 'rounds-up', 'per-mille', 'above-the-amount')),
    'merchsettlementnet': ('MKT-MERCH-SETTLEMENT-NET-FUNCTION-001', 'merch-settlement-net',
        ('net-exact', 'net-sign'),
        ('refund-beyond-the-net', 'no-refund', 'beyond-64-bits'),
        ('refund-added', 'adjustment-dropped', 'computed-in-64-bits')),
    'opssafeid': ('EVT-OPERATIONS-SAFE-ID-FUNCTION-001', 'operations-safe-id',
        ('safe-range',),
        ('largest-safe', 'first-unsafe', 'zero-refused'),
        ('zero-accepted', 'two-to-the-53-accepted', 'no-upper-limit')),
    'tournamentthirdplace': ('EVT-TOURNAMENT-THIRD-PLACE-FUNCTION-001', 'tournament-third-place',
        ('requested-with-four-pairs', 'never-below-four-pairs'),
        ('four-pairs-requested', 'three-pairs-requested', 'not-requested'),
        ('three-pairs-enough', 'request-ignored', 'five-pairs-needed')),
    'tournamentside': ('EVT-TOURNAMENT-SIDE-FUNCTION-001', 'tournament-side',
        ('even-on-side-a', 'only-two-sides', 'neighbours-on-opposite-sides'),
        ('position-zero-on-a', 'position-one-on-b', 'negative-odd-on-b'),
        ('sides-swapped', 'everyone-on-a', 'odd-on-a')),
    'similarityplaypoints': ('COMMUNITY-SIMILARITY-PLAY-POINTS-FUNCTION-001', 'similarity-play-points',
        ('points-table', 'saturates-at-three', 'never-fewer-for-more'),
        ('ten-plays', 'three-plays', 'one-play', 'no-play'),
        ('four-points', 'two-plays-count-as-three', 'bands-out-of-order')),
    'invoiceprovince': ('EVT-INVOICE-PROVINCE-FUNCTION-001', 'invoice-province',
        ('province-codes', 'gap-refused'),
        ('first-province', 'last-province', 'issued-abroad', 'zero-refused'),
        ('twenty-five-accepted', 'abroad-refused', 'zero-accepted')),
    'reputationconfidence': ('REP-CONFIDENCE-FUNCTION-001', 'reputation-confidence',
        ('confidence-bands', 'never-lower-for-more'),
        ('two-ratings-forming', 'three-ratings-low', 'eight-ratings-moderate', 'twenty-five-ratings-high'),
        ('low-from-two', 'high-from-twenty', 'bands-out-of-order')),
    'payphoneconfirmationready': ('PAY-PAYPHONE-CONFIRMATION-READY-FUNCTION-001', 'payphone-confirmation-ready',
        ('all-four-parts', 'any-missing-part-blocks'),
        ('everything-available', 'worker-missing', 'key-missing'),
        ('worker-not-needed', 'key-not-needed', 'either-intake-part')),
    'socialdeliveryeligible': ('AUTH-SOCIAL-DELIVERY-ELIGIBLE-FUNCTION-001', 'social-delivery-eligible',
        ('all-three-conditions', 'undesignated-never-delivers'),
        ('designated-connected-with-token', 'disconnected', 'no-token'),
        ('designation-not-needed', 'token-not-needed', 'connected-or-token')),
    'discoverpromotedcount': ('SOCIAL-DISCOVER-PROMOTED-COUNT-FUNCTION-001', 'discover-promoted-count',
        ('at-most-half-a-page', 'half-rounded-down'),
        ('page-of-twenty', 'page-of-seven', 'page-of-one', 'negative-page-size'),
        ('rounded-up', 'negative-size-kept', 'a-third')),
    'discoveraffinitygate': ('SOCIAL-DISCOVER-AFFINITY-GATE-FUNCTION-001', 'discover-affinity-gate',
        ('gate-and-installation', 'gate-off-never-runs'),
        ('gate-on-and-installed', 'not-installed', 'gate-off'),
        ('gate-ignored', 'installation-ignored', 'either-is-enough')),
    'discoverevidenceunits': ('SOCIAL-DISCOVER-EVIDENCE-UNITS-FUNCTION-001', 'discover-evidence-units',
        ('cap-and-weight', 'capped-weighted-sum', 'unit-bounds'),
        ('capped', 'reply-counts-twice', 'negative-counts-ignored', 'huge-reply-count-wraps'),
        ('uncapped', 'replies-unweighted', 'negative-reactions-subtract', 'cap-of-thirty')),
    'negotiationnextactor': ('MKT-NEGOTIATION-NEXT-ACTOR-FUNCTION-001', 'negotiation-next-actor',
        ('other-participant', 'turn-returns-after-two-rounds'),
        ('author-follows-applicant', 'applicant-follows-author'),
        ('applicant-moves-twice', 'author-moves-twice')),
    'classifiedclosesoffers': ('MKT-CLASSIFIED-CLOSES-OFFERS-FUNCTION-001', 'classified-closes-offers',
        ('closing-states', 'open-states-keep-offers', 'every-state-decided'),
        ('filled-closes', 'paused-keeps', 'published-keeps'),
        ('pausing-closes', 'expired-keeps', 'tenth-state')),
    'profiletransition': ('DIR-PROFILE-TRANSITION-FUNCTION-001', 'profile-transition',
        ('listed-moves', 'final-states-stay', 'same-state-allowed'),
        ('listed-move-allowed', 'reverse-move-refused', 'final-state-kept'),
        ('move-reversed', 'final-state-left', 'same-state-refused')),
    'classifiedtransition': ('DIR-CLASSIFIED-TRANSITION-FUNCTION-001', 'classified-transition',
        ('listed-moves', 'final-states-stay', 'same-state-allowed'),
        ('listed-move-allowed', 'reverse-move-refused', 'final-state-kept'),
        ('move-reversed', 'final-state-left', 'same-state-refused')),
    'agreementtransition': ('MKT-AGREEMENT-TRANSITION-FUNCTION-001', 'agreement-transition',
        ('listed-moves', 'final-states-stay', 'same-state-allowed'),
        ('listed-move-allowed', 'reverse-move-refused', 'final-state-kept'),
        ('move-reversed', 'final-state-left', 'same-state-refused')),
    'agreementpaymenttransition': ('MKT-AGREEMENT-PAYMENT-TRANSITION-FUNCTION-001', 'agreement-payment-transition',
        ('listed-moves', 'final-states-stay', 'same-state-allowed'),
        ('listed-move-allowed', 'reverse-move-refused', 'final-state-kept'),
        ('move-reversed', 'final-state-left', 'same-state-refused')),
    'applicationtransition': ('MKT-APPLICATION-TRANSITION-FUNCTION-001', 'application-transition',
        ('listed-moves', 'final-states-stay', 'same-state-allowed'),
        ('listed-move-allowed', 'reverse-move-refused', 'final-state-kept'),
        ('move-reversed', 'final-state-left', 'same-state-refused')),
    'invitationtransition': ('DIR-INVITATION-TRANSITION-FUNCTION-001', 'invitation-transition',
        ('listed-moves', 'final-states-stay', 'same-state-allowed'),
        ('listed-move-allowed', 'reverse-move-refused', 'final-state-kept'),
        ('move-reversed', 'final-state-left', 'same-state-refused')),
    'pricemodetext': ('MKT-PRICE-MODE-TEXT-FUNCTION-001', 'price-mode-text',
        ('wire-values', 'distinct-values'),
        ('price-open-written', 'price-fixed-written'),
        ('two-values-share-a-text', 'text-changed')),
    'opslifecycletext': ('EVT-OPERATIONS-LIFECYCLE-TEXT-FUNCTION-001', 'operations-lifecycle-text',
        ('wire-values', 'distinct-values'),
        ('draft-written', 'cancelled-written'),
        ('two-values-share-a-text', 'text-changed')),
    'opstaskstatustext': ('EVT-OPERATIONS-TASK-STATUS-TEXT-FUNCTION-001', 'operations-task-status-text',
        ('wire-values', 'distinct-values'),
        ('task-planned-written', 'task-cancelled-written'),
        ('two-values-share-a-text', 'text-changed')),
    'opsracitext': ('EVT-OPERATIONS-RACI-ROLE-TEXT-FUNCTION-001', 'operations-raci-role-text',
        ('wire-values', 'distinct-values'),
        ('raci-responsible-written', 'raci-informed-written'),
        ('two-values-share-a-text', 'text-changed')),
    'ernreleasekindtext': ('MEDIA-DDEX-RELEASE-KIND-TEXT-FUNCTION-001', 'ern-release-kind-text',
        ('wire-values', 'distinct-values'),
        ('ern-single-written', 'ern-album-written'),
        ('two-values-share-a-text', 'text-changed')),
    'loudnessflagtext': ('MEDIA-LOUDNESS-FLAG-TEXT-FUNCTION-001', 'loudness-flag-text',
        ('wire-values', 'distinct-values'),
        ('too-loud-written', 'true-peak-over-written'),
        ('two-values-share-a-text', 'text-changed')),
    'loudnessstatetext': ('MEDIA-LOUDNESS-MEASUREMENT-STATE-TEXT-FUNCTION-001', 'loudness-measurement-state-text',
        ('wire-values', 'distinct-values'),
        ('pending-written', 'superseded-written'),
        ('two-values-share-a-text', 'text-changed')),
    'loudnesschecktext': ('MEDIA-LOUDNESS-CHECK-STATUS-TEXT-FUNCTION-001', 'loudness-check-status-text',
        ('wire-values', 'distinct-values'),
        ('check-pass-written', 'check-not-measured-written'),
        ('two-values-share-a-text', 'text-changed')),
    'workstatustext': ('OPS-WORK-STATUS-TEXT-FUNCTION-001', 'work-status-text',
        ('wire-values', 'distinct-values'),
        ('work-new-written', 'work-archived-written'),
        ('two-values-share-a-text', 'text-changed')),
    'workprioritytext': ('OPS-WORK-PRIORITY-TEXT-FUNCTION-001', 'work-priority-text',
        ('wire-values', 'distinct-values'),
        ('urgent-written', 'low-written'),
        ('two-values-share-a-text', 'text-changed')),
    'incentiveactioncode': ('EVT-INCENTIVE-ACTION-CODE-FUNCTION-001', 'incentive-action-code',
        ('wire-values', 'distinct-values'),
        ('account-action-written', 'moment-action-written'),
        ('two-values-share-a-text', 'text-changed')),
    'ddexfamilytext': ('REC-DDEX-FAMILY-TEXT-FUNCTION-001', 'ddex-family-text',
        ('wire-values', 'distinct-values'),
        ('family-e-r-n-written', 'family-m-e-a-d-written'),
        ('two-values-share-a-text', 'text-changed')),
    'ddexfamilyparse': ('REC-DDEX-FAMILY-PARSE-FUNCTION-001', 'ddex-family-parse',
        ('parse-table', 'round-trip'),
        ('ern-read', 'lower-case-refused', 'empty-text-refused'),
        ('rin-read-as-ern', 'everything-read', 'writer-in-lower-case')),
    'ernexplicittext': ('MEDIA-DDEX-EXPLICIT-TEXT-FUNCTION-001', 'ern-explicit-text',
        ('explicit-values', 'distinct-values'),
        ('explicit-written', 'not-explicit-written'),
        ('both-not-explicit', 'spaced-text')),
    'applicationopen': ('MKT-APPLICATION-OPEN-FUNCTION-001', 'application-open',
        ('open-states', 'decided-states-not-open', 'every-state-decided'),
        ('submitted-open', 'countered-open', 'accepted-not-open'),
        ('counter-by-applicant-closed', 'accepted-open', 'twelfth-state')),
    'agreementpartytransition': ('MKT-AGREEMENT-PARTY-TRANSITION-FUNCTION-001', 'agreement-party-transition',
        ('party-moves', 'within-agreement-moves', 'administrator-only-resolves-disputes',
         'provider-starts-buyer-completes'),
        ('provider-starts-work', 'buyer-completes', 'administrator-resolves-dispute',
         'buyer-cannot-start-work'),
        ('buyer-starts-work', 'administrator-acts-anywhere', 'balance-dispute-refused',
         'agreement-moves-not-checked')),
    'claimtransition': ('ID-CLAIM-TRANSITION-FUNCTION-001', 'claim-transition',
        ('claim-moves', 'unknown-states-refused', 'final-states-stay', 'approved-only-revoked'),
        ('draft-submitted', 'approved-revoked', 'revoked-stays-revoked',
         'unknown-state-refused-against-itself'),
        ('revocation-reversed', 'rejected-approved-directly', 'unknown-state-kept', 'approved-resubmitted')),
    'publicsearcheligible': ('DIR-PUBLIC-SEARCH-ELIGIBLE-FUNCTION-001', 'public-search-eligible',
        ('all-four-conditions', 'unpublished-never-listed', 'moderated-never-listed'),
        ('published-public-allowed-current', 'draft-kept-out', 'capitalized-text-kept-out',
         'stale-record-kept-out'),
        ('lifecycle-ignored', 'currency-ignored', 'moderation-ignored')),
    'ageassurancegate': ('DIR-AGE-ASSURANCE-GATE-FUNCTION-001', 'age-assurance-gate',
        ('accepted-assurances', 'missing-assurance-refused'),
        ('guardian-approved-accepted', 'adult-attested-accepted', 'empty-value-refused'),
        ('guardian-approval-not-accepted', 'pending-guardian-accepted', 'empty-value-accepted')),
    'providerfallbacksafe': ('PAY-PROVIDER-FALLBACK-SAFE-FUNCTION-001', 'provider-fallback-safe',
        ('safe-outcomes', 'possible-charge-never-retried'),
        ('not-contacted-safe', 'ambiguous-not-safe', 'succeeded-not-safe'),
        ('ambiguous-retried', 'confirmed-no-charge-blocked')),
    'loudnessstep': ('MEDIA-LOUDNESS-MEASUREMENT-STEP-FUNCTION-001', 'loudness-measurement-step',
        ('measurement-steps', 'superseded-is-final', 'result-recorded-once'),
        ('pending-measured', 'failed-superseded', 'measured-not-measured-again'),
        ('superseded-reopened', 'failure-recorded-anywhere', 'superseding-marks-failed')),
    'refundexecutionstep': ('MKT-MERCH-REFUND-EXECUTION-STEP-FUNCTION-001', 'refund-execution-step',
        ('execution-steps', 'succeeded-is-final', 'success-needs-verification', 'never-back-to-executing'),
        ('provider-named-refund', 'readback-verified', 'readback-does-not-become-unknown'),
        ('unlisted-steps-restart', 'named-refund-counts-as-success', 'succeeded-verified-again')),
    'googletokensegmentchar': ('ID-GOOGLE-TOKEN-SEGMENT-CHAR-FUNCTION-001', 'google-token-segment-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'authemaillocalchar': ('AUTH-EMAIL-LOCAL-CHAR-FUNCTION-001', 'auth-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'authemaildomainchar': ('AUTH-EMAIL-DOMAIN-CHAR-FUNCTION-001', 'auth-email-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'tournamentdigitchar': ('EVT-TOURNAMENT-DIGIT-CHAR-FUNCTION-001', 'tournament-digit-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'contractemaillocalchar': ('CONTRACT-EMAIL-LOCAL-CHAR-FUNCTION-001', 'contract-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'contractemaildomainchar': ('CONTRACT-EMAIL-DOMAIN-CHAR-FUNCTION-001', 'contract-email-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'releasealphanumericchar': ('MEDIA-RELEASE-ALPHANUMERIC-CHAR-FUNCTION-001', 'release-alphanumeric-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'artistslugchar': ('ART-PROFILE-SLUG-CHAR-FUNCTION-001', 'artist-slug-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'academyslugchar': ('ACADEMY-SLUG-CHAR-FUNCTION-001', 'academy-slug-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'academyemaillocalchar': ('ACADEMY-EMAIL-LOCAL-CHAR-FUNCTION-001', 'academy-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'academyemaildomainchar': ('ACADEMY-EMAIL-DOMAIN-CHAR-FUNCTION-001', 'academy-email-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'socialsynclabelchar': ('SOCIAL-SYNC-LABEL-CHAR-FUNCTION-001', 'social-sync-label-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'feedbackcontenttypekeychar': ('FEEDBACK-CONTENT-TYPE-KEY-CHAR-FUNCTION-001', 'feedback-content-type-key-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'feedbackpathseparatorchar': ('FEEDBACK-PATH-SEPARATOR-CHAR-FUNCTION-001', 'feedback-path-separator-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'feedbackemaillocalchar': ('FEEDBACK-EMAIL-LOCAL-CHAR-FUNCTION-001', 'feedback-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'feedbackemaildomainchar': ('FEEDBACK-EMAIL-DOMAIN-CHAR-FUNCTION-001', 'feedback-email-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'facebookgraphidchar': ('AUTH-FACEBOOK-GRAPH-ID-CHAR-FUNCTION-001', 'facebook-graph-id-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'instagramusernamechar': ('AUTH-INSTAGRAM-USERNAME-CHAR-FUNCTION-001', 'instagram-username-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'proposalemaillocalchar': ('PROPOSAL-EMAIL-LOCAL-CHAR-FUNCTION-001', 'proposal-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'proposalemaildomainchar': ('PROPOSAL-EMAIL-DOMAIN-CHAR-FUNCTION-001', 'proposal-email-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'schoolemaillocalchar': ('SCHOOL-EMAIL-LOCAL-CHAR-FUNCTION-001', 'school-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'schoolemaildomainchar': ('SCHOOL-EMAIL-DOMAIN-CHAR-FUNCTION-001', 'school-email-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'inventorypathseparatorchar': ('INV-UPLOAD-PATH-SEPARATOR-CHAR-FUNCTION-001', 'inventory-path-separator-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'inventoryurldelimiterchar': ('INV-UPLOAD-URL-DELIMITER-CHAR-FUNCTION-001', 'inventory-url-delimiter-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'inventorybasenamechar': ('INV-UPLOAD-BASE-NAME-CHAR-FUNCTION-001', 'inventory-base-name-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'adminemaillocalchar': ('ADMIN-EMAIL-LOCAL-CHAR-FUNCTION-001', 'admin-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'adminemaildomainchar': ('ADMIN-EMAIL-DOMAIN-CHAR-FUNCTION-001', 'admin-email-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-accepted', 'space-refused', 'accented-letter-refused'),
        ('listed-character-refused', 'accented-letter-accepted')),
    'academynonvisiblechar': ('ACADEMY-NON-VISIBLE-CHAR-FUNCTION-001', 'academy-non-visible-char',
        ('outside-visible-ascii', 'visible-ascii-passes'),
        ('space-flagged', 'delete-flagged', 'accented-letter-flagged', 'tilde-passes'),
        ('space-passes', 'tilde-flagged')),
    'throttlelimit': ('AUTH-THROTTLE-LIMIT-FUNCTION-001', 'throttle-limit',
        ('listed-limits', 'limits-positive'),
        ('ten-failed-logins', 'five-sign-ups'),
        ('hundred-failed-logins', 'no-sign-ups')),
    'throttlewindow': ('AUTH-THROTTLE-WINDOW-FUNCTION-001', 'throttle-window',
        ('listed-windows', 'window-bounds'),
        ('quarter-hour-for-logins', 'hour-for-resets'),
        ('minute-and-a-half-for-logins', 'half-hour-for-sign-ups')),
    'throttlelockedout': ('AUTH-THROTTLE-LOCKED-OUT-FUNCTION-001', 'throttle-locked-out',
        ('locked-at-the-limit', 'not-locked-below-five'),
        ('tenth-failed-login-locks', 'ninth-failed-login-does-not', 'fifth-sign-up-locks'),
        ('one-attempt-more', 'three-sign-ups')),
    'throttleoverlimit': ('AUTH-THROTTLE-OVER-LIMIT-FUNCTION-001', 'throttle-over-limit',
        ('over-beyond-the-limit', 'limit-itself-served'),
        ('sixth-sign-up-refused', 'fifth-sign-up-served', 'tenth-failed-login-served'),
        ('limit-itself-refused', 'twenty-failed-logins')),
    'logincounterlimit': ('AUTH-LOGIN-COUNTER-LIMIT-FUNCTION-001', 'login-counter-limit',
        ('listed-limits', 'wider-counter-not-lower'),
        ('ten-for-identifier-at-address', 'hundred-for-identifier'),
        ('address-below-pair', 'thousand-for-identifier')),
    'apicalendariscalendaridurldelimiter': ('INTEG-API-CALENDAR-IS-CALENDAR-ID-URL-DELIMITER-FUNCTION-001', 'api-calendar-is-calendar-id-url-delimiter',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apisocialeventsapiispathseparator': ('EVT-API-SOCIAL-EVENTS-API-IS-PATH-SEPARATOR-FUNCTION-001', 'api-social-events-api-is-path-separator',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apisocialeventsapiisurldelimiteruploadnamechar': ('EVT-API-SOCIAL-EVENTS-API-IS-URL-DELIMITER-UPLOAD-NAME-CHAR-FUNCTION-001', 'api-social-events-api-is-url-delimiter-upload-name-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesismetareplygraphnodeidchar': ('AUTH-API-TYPES-IS-META-REPLY-GRAPH-NODE-ID-CHAR-FUNCTION-001', 'api-types-is-meta-reply-graph-node-id-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesismetareplygraphnodeidatom': ('AUTH-API-TYPES-IS-META-REPLY-GRAPH-NODE-ID-ATOM-FUNCTION-001', 'api-types-is-meta-reply-graph-node-id-atom',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesisasciimetareplyidentifierchar': ('AUTH-API-TYPES-IS-ASCII-META-REPLY-IDENTIFIER-CHAR-FUNCTION-001', 'api-types-is-ascii-meta-reply-identifier-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesisunsupportedmetareplycontrol': ('AUTH-API-TYPES-IS-UNSUPPORTED-META-REPLY-CONTROL-FUNCTION-001', 'api-types-is-unsupported-meta-reply-control',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apitypesismarketplacephonedigit': ('AUTH-API-TYPES-IS-MARKETPLACE-PHONE-DIGIT-FUNCTION-001', 'api-types-is-marketplace-phone-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesisvalidmarketplaceemaillocalchar': ('AUTH-API-TYPES-IS-VALID-MARKETPLACE-EMAIL-LOCAL-CHAR-FUNCTION-001', 'api-types-is-valid-marketplace-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesisvalidmarketplaceemaildomainchar': ('AUTH-API-TYPES-IS-VALID-MARKETPLACE-EMAIL-DOMAIN-CHAR-FUNCTION-001', 'api-types-is-valid-marketplace-email-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesispaypalcapturepaypalidatom': ('AUTH-API-TYPES-IS-PAY-PAL-CAPTURE-PAYPAL-ID-ATOM-FUNCTION-001', 'api-types-is-pay-pal-capture-paypal-id-atom',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesispaypalcapturepaypalidchar': ('AUTH-API-TYPES-IS-PAY-PAL-CAPTURE-PAYPAL-ID-CHAR-FUNCTION-001', 'api-types-is-pay-pal-capture-paypal-id-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesisasciidigitchar': ('AUTH-API-TYPES-IS-ASCII-DIGIT-CHAR-FUNCTION-001', 'api-types-is-ascii-digit-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apiwhatsappisvalidemaillocalchar': ('PRIV-API-WHATS-APP-IS-VALID-EMAIL-LOCAL-CHAR-FUNCTION-001', 'api-whats-app-is-valid-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'configisasciidigit': ('AUTH-CONFIG-IS-ASCII-DIGIT-FUNCTION-001', 'config-is-ascii-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'coursephoneisasciidigit': ('COURSE-COURSE-PHONE-IS-ASCII-DIGIT-FUNCTION-001', 'course-phone-is-ascii-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'coursesmetadataisasciiphonedigit': ('COURSE-COURSES-METADATA-IS-ASCII-PHONE-DIGIT-FUNCTION-001', 'courses-metadata-is-ascii-phone-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'coursespublicmetadataisasciiphonedigit': ('PRIV-COURSES-PUBLIC-METADATA-IS-ASCII-PHONE-DIGIT-FUNCTION-001', 'courses-public-metadata-is-ascii-phone-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'dtosocialeventsdtoisasciidigittext': ('EVT-DTO-SOCIAL-EVENTS-DTO-IS-ASCII-DIGIT-TEXT-FUNCTION-001', 'dto-social-events-dto-is-ascii-digit-text',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'profilesartistisartistprofileslugchar': ('AUTH-PROFILES-ARTIST-IS-ARTIST-PROFILE-SLUG-CHAR-FUNCTION-001', 'profiles-artist-is-artist-profile-slug-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'publicurlisvalidemaildomainchar': ('PRIV-PUBLIC-URL-IS-VALID-EMAIL-DOMAIN-CHAR-FUNCTION-001', 'public-url-is-valid-email-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'routesacademyisacademyslugchar': ('AUTH-ROUTES-ACADEMY-IS-ACADEMY-SLUG-CHAR-FUNCTION-001', 'routes-academy-is-academy-slug-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servermusicreleasecommerceisasciiupper': ('PAY-SERVER-MUSIC-RELEASE-COMMERCE-IS-ASCII-UPPER-FUNCTION-001', 'server-music-release-commerce-is-ascii-upper',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'serverauthisasciiphonedigit': ('ID-SERVER-AUTH-IS-ASCII-PHONE-DIGIT-FUNCTION-001', 'server-auth-is-ascii-phone-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'serverextraisvalidcheckoutholderemaillocalchar': ('PRIV-SERVER-EXTRA-IS-VALID-CHECKOUT-HOLDER-EMAIL-LOCAL-CHAR-FUNCTION-001', 'server-extra-is-valid-checkout-holder-email-local-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'serverextraisvalidcheckoutholderdomainchar': ('PRIV-SERVER-EXTRA-IS-VALID-CHECKOUT-HOLDER-DOMAIN-CHAR-FUNCTION-001', 'server-extra-is-valid-checkout-holder-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'serverextraisunsupportedmessagecontrol': ('PRIV-SERVER-EXTRA-IS-UNSUPPORTED-MESSAGE-CONTROL-FUNCTION-001', 'server-extra-is-unsupported-message-control',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisgraphnodeidchar': ('PRIV-SERVER-EXTRA-IS-GRAPH-NODE-ID-CHAR-FUNCTION-001', 'server-extra-is-graph-node-id-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'serverinstagramoauthisinstagramusernamechar': ('AUTH-SERVER-INSTAGRAM-O-AUTH-IS-INSTAGRAM-USERNAME-CHAR-FUNCTION-001', 'server-instagram-o-auth-is-instagram-username-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'serverinstagramoauthisasciidigit': ('AUTH-SERVER-INSTAGRAM-O-AUTH-IS-ASCII-DIGIT-FUNCTION-001', 'server-instagram-o-auth-is-ascii-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'serverlivesessionsispathseparator': ('MEDIA-SERVER-LIVE-SESSIONS-IS-PATH-SEPARATOR-FUNCTION-001', 'server-live-sessions-is-path-separator',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servicesfacebookmessaginginvalidheadertextchar': ('MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-HEADER-TEXT-CHAR-FUNCTION-001', 'services-facebook-messaging-invalid-header-text-char',
        ('character-set', 'upper-range-whole'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-excluded')),
    'servicesfacebookmessaginginvalidmessagebodycontrolchar': ('MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-MESSAGE-BODY-CONTROL-CHAR-FUNCTION-001', 'services-facebook-messaging-invalid-message-body-control-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesfacebookmessagingisgraphnodeidchar': ('MSG-SERVICES-FACEBOOK-MESSAGING-IS-GRAPH-NODE-ID-CHAR-FUNCTION-001', 'services-facebook-messaging-is-graph-node-id-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servicesinstagrammessaginginvalidmessagebodycontrolchar': ('MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-MESSAGE-BODY-CONTROL-CHAR-FUNCTION-001', 'services-instagram-messaging-invalid-message-body-control-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesinstagrammessagingisgraphnodeidchar': ('MSG-SERVICES-INSTAGRAM-MESSAGING-IS-GRAPH-NODE-ID-CHAR-FUNCTION-001', 'services-instagram-messaging-is-graph-node-id-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servicesinstagramsyncisvisibleasciitokenchar': ('SOCIAL-SERVICES-INSTAGRAM-SYNC-IS-VISIBLE-ASCII-TOKEN-CHAR-FUNCTION-001', 'services-instagram-sync-is-visible-ascii-token-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servicesstripeisstripeidchar': ('AUTH-SERVICES-STRIPE-IS-STRIPE-ID-CHAR-FUNCTION-001', 'services-stripe-is-stripe-id-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servicesstripeisasciilowerchar': ('AUTH-SERVICES-STRIPE-IS-ASCII-LOWER-CHAR-FUNCTION-001', 'services-stripe-is-ascii-lower-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servicesstripeisasciiupperchar': ('AUTH-SERVICES-STRIPE-IS-ASCII-UPPER-CHAR-FUNCTION-001', 'services-stripe-is-ascii-upper-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servicesstripeisasciidigitchar': ('AUTH-SERVICES-STRIPE-IS-ASCII-DIGIT-CHAR-FUNCTION-001', 'services-stripe-is-ascii-digit-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'whatsappclientinvalidmessagebodycontrolchar': ('MSG-WHATS-APP-CLIENT-INVALID-MESSAGE-BODY-CONTROL-CHAR-FUNCTION-001', 'whats-app-client-invalid-message-body-control-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'whatsappclientisasciidigit': ('MSG-WHATS-APP-CLIENT-IS-ASCII-DIGIT-FUNCTION-001', 'whats-app-client-is-ascii-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'whatsappclientisvisibleasciiheaderchar': ('MSG-WHATS-APP-CLIENT-IS-VISIBLE-ASCII-HEADER-CHAR-FUNCTION-001', 'whats-app-client-is-visible-ascii-header-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'whatsapphistoryisasciidigit': ('MSG-WHATS-APP-HISTORY-IS-ASCII-DIGIT-FUNCTION-001', 'whats-app-history-is-ascii-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'whatsapphistoryiswhatsappdeliverystatuschar': ('MSG-WHATS-APP-HISTORY-IS-WHATS-APP-DELIVERY-STATUS-CHAR-FUNCTION-001', 'whats-app-history-is-whats-app-delivery-status-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'whatsapphistoryisasciilower': ('MSG-WHATS-APP-HISTORY-IS-ASCII-LOWER-FUNCTION-001', 'whats-app-history-is-ascii-lower',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apicalendarishiddencalendaridchar': ('INTEG-API-CALENDAR-IS-HIDDEN-CALENDAR-ID-CHAR-FUNCTION-001', 'api-calendar-is-hidden-calendar-id-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apidriveishiddenformattingchar': ('MEDIA-API-DRIVE-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001', 'api-drive-is-hidden-formatting-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apisocialeventsapiisstableuploadbasenameatom': ('EVT-API-SOCIAL-EVENTS-API-IS-STABLE-UPLOAD-BASE-NAME-ATOM-FUNCTION-001', 'api-social-events-api-is-stable-upload-base-name-atom',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesishiddenmetareplytextchar': ('AUTH-API-TYPES-IS-HIDDEN-META-REPLY-TEXT-CHAR-FUNCTION-001', 'api-types-is-hidden-meta-reply-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apitypesishiddendriveoauthrequesttokenchar': ('AUTH-API-TYPES-IS-HIDDEN-DRIVE-O-AUTH-REQUEST-TOKEN-CHAR-FUNCTION-001', 'api-types-is-hidden-drive-o-auth-request-token-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apiwhatsappisvaliddomainchar': ('PRIV-API-WHATS-APP-IS-VALID-DOMAIN-CHAR-FUNCTION-001', 'api-whats-app-is-valid-domain-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apiwhatsappisvalidleadcompletiontokenchar': ('PRIV-API-WHATS-APP-IS-VALID-LEAD-COMPLETION-TOKEN-CHAR-FUNCTION-001', 'api-whats-app-is-valid-lead-completion-token-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apiwhatsappisunsafeleadcompletionnamechar': ('PRIV-API-WHATS-APP-IS-UNSAFE-LEAD-COMPLETION-NAME-CHAR-FUNCTION-001', 'api-whats-app-is-unsafe-lead-completion-name-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apiwhatsappisnonasciispace': ('PRIV-API-WHATS-APP-IS-NON-ASCII-SPACE-FUNCTION-001', 'api-whats-app-is-non-ascii-space',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apiwhatsappishiddenformattingchar': ('PRIV-API-WHATS-APP-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001', 'api-whats-app-is-hidden-formatting-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'configishiddenconnectionurlchar': ('AUTH-CONFIG-IS-HIDDEN-CONNECTION-URL-CHAR-FUNCTION-001', 'config-is-hidden-connection-url-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'directorysemanticsearchisphonechar': ('DIR-DIRECTORY-SEMANTIC-SEARCH-IS-PHONE-CHAR-FUNCTION-001', 'directory-semantic-search-is-phone-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'driveoauthclientishiddendriveoauthtokenchar': ('MEDIA-DRIVE-O-AUTH-CLIENT-IS-HIDDEN-DRIVE-O-AUTH-TOKEN-CHAR-FUNCTION-001', 'drive-o-auth-client-is-hidden-drive-o-auth-token-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'musicreleasedomainisasciialpha': ('MEDIA-MUSIC-RELEASE-DOMAIN-IS-ASCII-ALPHA-FUNCTION-001', 'music-release-domain-is-ascii-alpha',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'musicreleasedomainisasciialphanum': ('MEDIA-MUSIC-RELEASE-DOMAIN-IS-ASCII-ALPHA-NUM-FUNCTION-001', 'music-release-domain-is-ascii-alpha-num',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'ragstoreisopenaiembeddingsecretatom': ('AUTH-RAG-STORE-IS-OPEN-AI-EMBEDDING-SECRET-ATOM-FUNCTION-001', 'rag-store-is-open-ai-embedding-confidential-atom',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'ragstoreisunquotedopenaiembeddingsecretvalueend': ('AUTH-RAG-STORE-IS-UNQUOTED-OPEN-AI-EMBEDDING-SECRET-VALUE-END-FUNCTION-001', 'rag-store-is-unquoted-open-ai-embedding-confidential-value-end',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servercoursecheckoutunsafetextcharacter': ('COURSE-SERVER-COURSE-CHECKOUT-UNSAFE-TEXT-CHARACTER-FUNCTION-001', 'server-course-checkout-unsafe-text-character',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serversocialsyncishiddensocialsyncidentitychar': ('SOCIAL-SERVER-SOCIAL-SYNC-IS-HIDDEN-SOCIAL-SYNC-IDENTITY-CHAR-FUNCTION-001', 'server-social-sync-is-hidden-social-sync-identity-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serveradminisadminhiddenformatchar': ('ID-SERVER-ADMIN-IS-ADMIN-HIDDEN-FORMAT-CHAR-FUNCTION-001', 'server-admin-is-admin-hidden-format-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serveradminishiddenadmintextchar': ('ID-SERVER-ADMIN-IS-HIDDEN-ADMIN-TEXT-CHAR-FUNCTION-001', 'server-admin-is-hidden-admin-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serveradminisadminusernamechar': ('ID-SERVER-ADMIN-IS-ADMIN-USERNAME-CHAR-FUNCTION-001', 'server-admin-is-admin-username-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverauthishiddenpasswordformattingchar': ('ID-SERVER-AUTH-IS-HIDDEN-PASSWORD-FORMATTING-CHAR-FUNCTION-001', 'server-auth-is-hidden-password-formatting-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverauthisunsafesignupnamechar': ('ID-SERVER-AUTH-IS-UNSAFE-SIGNUP-NAME-CHAR-FUNCTION-001', 'server-auth-is-unsafe-signup-name-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverauthisunsafeauthphonechar': ('ID-SERVER-AUTH-IS-UNSAFE-AUTH-PHONE-CHAR-FUNCTION-001', 'server-auth-is-unsafe-auth-phone-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisunsafecheckoutcontactchar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-CHECKOUT-CONTACT-CHAR-FUNCTION-001', 'server-extra-is-unsafe-checkout-contact-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisunsafepipelinecardtitlechar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-PIPELINE-CARD-TITLE-CHAR-FUNCTION-001', 'server-extra-is-unsafe-pipeline-card-title-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisunsafeassetlabelchar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-ASSET-LABEL-CHAR-FUNCTION-001', 'server-extra-is-unsafe-asset-label-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisvalidassetphotopathchar': ('PRIV-SERVER-EXTRA-IS-VALID-ASSET-PHOTO-PATH-CHAR-FUNCTION-001', 'server-extra-is-valid-asset-photo-path-char',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'serverextraisunsafesessionrequiredtextchar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-SESSION-REQUIRED-TEXT-CHAR-FUNCTION-001', 'server-extra-is-unsafe-session-required-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisunsafepaymenttextchar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-PAYMENT-TEXT-CHAR-FUNCTION-001', 'server-extra-is-unsafe-payment-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraishiddensocialreplybodychar': ('PRIV-SERVER-EXTRA-IS-HIDDEN-SOCIAL-REPLY-BODY-CHAR-FUNCTION-001', 'server-extra-is-hidden-social-reply-body-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraishiddensocialreplyidentifierchar': ('PRIV-SERVER-EXTRA-IS-HIDDEN-SOCIAL-REPLY-IDENTIFIER-CHAR-FUNCTION-001', 'server-extra-is-hidden-social-reply-identifier-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverfanclubishiddenfanclubmediaurlchar': ('ART-SERVER-FAN-CLUB-IS-HIDDEN-FAN-CLUB-MEDIA-URL-CHAR-FUNCTION-001', 'server-fan-club-is-hidden-fan-club-media-url-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverfeedbackisunsafefeedbacksinglelinechar': ('MEDIA-SERVER-FEEDBACK-IS-UNSAFE-FEEDBACK-SINGLE-LINE-CHAR-FUNCTION-001', 'server-feedback-is-unsafe-feedback-single-line-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverfeedbackishiddenformattingchar': ('MEDIA-SERVER-FEEDBACK-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001', 'server-feedback-is-hidden-formatting-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverfeedbackisunsafeattachmentcontenttypechar': ('MEDIA-SERVER-FEEDBACK-IS-UNSAFE-ATTACHMENT-CONTENT-TYPE-CHAR-FUNCTION-001', 'server-feedback-is-unsafe-attachment-content-type-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverfeedbackisunsafeattachmentfilenamechar': ('MEDIA-SERVER-FEEDBACK-IS-UNSAFE-ATTACHMENT-FILE-NAME-CHAR-FUNCTION-001', 'server-feedback-is-unsafe-attachment-file-name-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverinstagramoauthisunsafefacebookaccesstokenchar': ('AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-FACEBOOK-ACCESS-TOKEN-CHAR-FUNCTION-001', 'server-instagram-o-auth-is-unsafe-facebook-access-token-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverinstagramoauthisunsafefacebookgraphtextchar': ('AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-FACEBOOK-GRAPH-TEXT-CHAR-FUNCTION-001', 'server-instagram-o-auth-is-unsafe-facebook-graph-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverinstagramoauthisunsafeinstagramusernamechar': ('AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-INSTAGRAM-USERNAME-CHAR-FUNCTION-001', 'server-instagram-o-auth-is-unsafe-instagram-username-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverinstagramoauthisunsafeinstagrammediaurlchar': ('AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-INSTAGRAM-MEDIA-URL-CHAR-FUNCTION-001', 'server-instagram-o-auth-is-unsafe-instagram-media-url-char',
        ('character-set', 'upper-range-whole'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-excluded')),
    'serverinstagramoauthisunquotedsecretvalueend': ('AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNQUOTED-SECRET-VALUE-END-FUNCTION-001', 'server-instagram-o-auth-is-unquoted-confidential-value-end',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverinternshipsisunsafeinterntitlechar': ('OPS-SERVER-INTERNSHIPS-IS-UNSAFE-INTERN-TITLE-CHAR-FUNCTION-001', 'server-internships-is-unsafe-intern-title-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverlivesessionsisunsafelivesessionbandnamechar': ('MEDIA-SERVER-LIVE-SESSIONS-IS-UNSAFE-LIVE-SESSION-BAND-NAME-CHAR-FUNCTION-001', 'server-live-sessions-is-unsafe-live-session-band-name-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverlivesessionsisunsafelivesessiontermsversionchar': ('MEDIA-SERVER-LIVE-SESSIONS-IS-UNSAFE-LIVE-SESSION-TERMS-VERSION-CHAR-FUNCTION-001', 'server-live-sessions-is-unsafe-live-session-terms-version-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverlivesessionsisunsaferiderfilenamechar': ('MEDIA-SERVER-LIVE-SESSIONS-IS-UNSAFE-RIDER-FILE-NAME-CHAR-FUNCTION-001', 'server-live-sessions-is-unsafe-rider-file-name-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverproposalsisunsafeproposalinlinetextchar': ('PROPOSAL-SERVER-PROPOSALS-IS-UNSAFE-PROPOSAL-INLINE-TEXT-CHAR-FUNCTION-001', 'server-proposals-is-unsafe-proposal-inline-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverproposalsishiddenproposalformattingchar': ('PROPOSAL-SERVER-PROPOSALS-IS-HIDDEN-PROPOSAL-FORMATTING-CHAR-FUNCTION-001', 'server-proposals-is-hidden-proposal-formatting-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverradioisunsaferadiotextchar': ('AUTH-SERVER-RADIO-IS-UNSAFE-RADIO-TEXT-CHAR-FUNCTION-001', 'server-radio-is-unsafe-radio-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverradioishiddenradioformatchar': ('AUTH-SERVER-RADIO-IS-HIDDEN-RADIO-FORMAT-CHAR-FUNCTION-001', 'server-radio-is-hidden-radio-format-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serviceseventdiscoveryisunsupportedprovidertextchar': ('EVT-SERVICES-EVENT-DISCOVERY-IS-UNSUPPORTED-PROVIDER-TEXT-CHAR-FUNCTION-001', 'services-event-discovery-is-unsupported-provider-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesfacebookmessagingisfacebookgraphbearertokenatom': ('MSG-SERVICES-FACEBOOK-MESSAGING-IS-FACEBOOK-GRAPH-BEARER-TOKEN-ATOM-FUNCTION-001', 'services-facebook-messaging-is-facebook-graph-bearer-token-atom',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesfacebookmessagingisunquotedsecretvalueend': ('MSG-SERVICES-FACEBOOK-MESSAGING-IS-UNQUOTED-SECRET-VALUE-END-FUNCTION-001', 'services-facebook-messaging-is-unquoted-confidential-value-end',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesfacebookmessaginginvalidheadervaluechar': ('MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-HEADER-VALUE-CHAR-FUNCTION-001', 'services-facebook-messaging-invalid-header-value-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesfacebookmessaginginvalidhiddenheadervaluechar': ('MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-HIDDEN-HEADER-VALUE-CHAR-FUNCTION-001', 'services-facebook-messaging-invalid-hidden-header-value-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesfacebookmessaginginvalidfacebookrecipientidchar': ('MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-FACEBOOK-RECIPIENT-ID-CHAR-FUNCTION-001', 'services-facebook-messaging-invalid-facebook-recipient-id-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesfacebookmessaginginvalidmessagebodyformatchar': ('MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-MESSAGE-BODY-FORMAT-CHAR-FUNCTION-001', 'services-facebook-messaging-invalid-message-body-format-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesinstagrammessaginginvalidheadervaluechar': ('MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-HEADER-VALUE-CHAR-FUNCTION-001', 'services-instagram-messaging-invalid-header-value-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesinstagrammessaginginvalidheadertextchar': ('MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-HEADER-TEXT-CHAR-FUNCTION-001', 'services-instagram-messaging-invalid-header-text-char',
        ('character-set', 'upper-range-whole'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-excluded')),
    'servicesinstagrammessaginginvalidmessagebodyformatchar': ('MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-MESSAGE-BODY-FORMAT-CHAR-FUNCTION-001', 'services-instagram-messaging-invalid-message-body-format-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesinstagrammessagingisinstagramgraphbearertokenatom': ('MSG-SERVICES-INSTAGRAM-MESSAGING-IS-INSTAGRAM-GRAPH-BEARER-TOKEN-ATOM-FUNCTION-001', 'services-instagram-messaging-is-instagram-graph-bearer-token-atom',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesinstagrammessagingisunquotedsecretvalueend': ('MSG-SERVICES-INSTAGRAM-MESSAGING-IS-UNQUOTED-SECRET-VALUE-END-FUNCTION-001', 'services-instagram-messaging-is-unquoted-confidential-value-end',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesinstagramsyncishiddeninstagramformattingchar': ('SOCIAL-SERVICES-INSTAGRAM-SYNC-IS-HIDDEN-INSTAGRAM-FORMATTING-CHAR-FUNCTION-001', 'services-instagram-sync-is-hidden-instagram-formatting-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesllmchatisapierrorsecretatom': ('SOCIAL-SERVICES-LLM-CHAT-IS-API-ERROR-SECRET-ATOM-FUNCTION-001', 'services-llm-chat-is-api-error-confidential-atom',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesllmchatisunquotedapierrorsecretvalueend': ('SOCIAL-SERVICES-LLM-CHAT-IS-UNQUOTED-API-ERROR-SECRET-VALUE-END-FUNCTION-001', 'services-llm-chat-is-unquoted-api-error-confidential-value-end',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'whatsappclientinvalidmessagebodyformatchar': ('MSG-WHATS-APP-CLIENT-INVALID-MESSAGE-BODY-FORMAT-CHAR-FUNCTION-001', 'whats-app-client-invalid-message-body-format-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'whatsappclientisunsafeheaderchar': ('MSG-WHATS-APP-CLIENT-IS-UNSAFE-HEADER-CHAR-FUNCTION-001', 'whats-app-client-is-unsafe-header-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'whatsappclientiswhitespaceorcontrolchar': ('MSG-WHATS-APP-CLIENT-IS-WHITESPACE-OR-CONTROL-CHAR-FUNCTION-001', 'whats-app-client-is-whitespace-or-control-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'whatsappclientishiddenformattingchar': ('MSG-WHATS-APP-CLIENT-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001', 'whats-app-client-is-hidden-formatting-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apiisunsupportedtidalagentpromptchar': ('AUTH-API-IS-UNSUPPORTED-TIDAL-AGENT-PROMPT-CHAR-FUNCTION-001', 'api-is-unsupported-tidal-agent-prompt-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apiinventoryisunsafeuploadnamechar': ('INV-API-INVENTORY-IS-UNSAFE-UPLOAD-NAME-CHAR-FUNCTION-001', 'api-inventory-is-unsafe-upload-name-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apisocialeventsapiisunsafeuploadnamechar': ('EVT-API-SOCIAL-EVENTS-API-IS-UNSAFE-UPLOAD-NAME-CHAR-FUNCTION-001', 'api-social-events-api-is-unsafe-upload-name-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apitypesisunsafemarketplacebuyernamechar': ('AUTH-API-TYPES-IS-UNSAFE-MARKETPLACE-BUYER-NAME-CHAR-FUNCTION-001', 'api-types-is-unsafe-marketplace-buyer-name-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apitypesisunsafebandmemberrolechar': ('AUTH-API-TYPES-IS-UNSAFE-BAND-MEMBER-ROLE-CHAR-FUNCTION-001', 'api-types-is-unsafe-band-member-role-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apitypesisunsafetimeentrynoteschar': ('AUTH-API-TYPES-IS-UNSAFE-TIME-ENTRY-NOTES-CHAR-FUNCTION-001', 'api-types-is-unsafe-time-entry-notes-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apitypesisasciihexdigit': ('AUTH-API-TYPES-IS-ASCII-HEX-DIGIT-FUNCTION-001', 'api-types-is-ascii-hex-digit',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'apitypesisunsafeartisttiptextchar': ('AUTH-API-TYPES-IS-UNSAFE-ARTIST-TIP-TEXT-CHAR-FUNCTION-001', 'api-types-is-unsafe-artist-tip-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'authinvalidresolvedusernamelabelchar': ('AUTH-AUTH-INVALID-RESOLVED-USERNAME-LABEL-CHAR-FUNCTION-001', 'auth-invalid-resolved-username-label-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'authinvalidauthtokenchar': ('AUTH-AUTH-INVALID-AUTH-TOKEN-CHAR-FUNCTION-001', 'auth-invalid-auth-token-char',
        ('character-set', 'upper-range-whole'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-excluded')),
    'profilesartistisunsafeartistprofileurlchar': ('AUTH-PROFILES-ARTIST-IS-UNSAFE-ARTIST-PROFILE-URL-CHAR-FUNCTION-001', 'profiles-artist-is-unsafe-artist-profile-url-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'routesacademyisunsafeacademyplatformchar': ('AUTH-ROUTES-ACADEMY-IS-UNSAFE-ACADEMY-PLATFORM-CHAR-FUNCTION-001', 'routes-academy-is-unsafe-academy-platform-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'routesacademyisunsafeacademyreferralcodeblankchar': ('AUTH-ROUTES-ACADEMY-IS-UNSAFE-ACADEMY-REFERRAL-CODE-BLANK-CHAR-FUNCTION-001', 'routes-academy-is-unsafe-academy-referral-code-blank-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serversocialsyncisunsupportedsocialsynccaptionchar': ('SOCIAL-SERVER-SOCIAL-SYNC-IS-UNSUPPORTED-SOCIAL-SYNC-CAPTION-CHAR-FUNCTION-001', 'server-social-sync-is-unsupported-social-sync-caption-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serveradminisunsupportedadminauditchar': ('ID-SERVER-ADMIN-IS-UNSUPPORTED-ADMIN-AUDIT-CHAR-FUNCTION-001', 'server-admin-is-unsupported-admin-audit-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serveradminisunsupportedadminwhatsappmessagechar': ('ID-SERVER-ADMIN-IS-UNSUPPORTED-ADMIN-WHATS-APP-MESSAGE-CHAR-FUNCTION-001', 'server-admin-is-unsupported-admin-whats-app-message-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serveradminisunsupportedbrainentrybodychar': ('ID-SERVER-ADMIN-IS-UNSUPPORTED-BRAIN-ENTRY-BODY-CHAR-FUNCTION-001', 'server-admin-is-unsupported-brain-entry-body-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverauthinvalidpasswordchangeauthtokenchar': ('ID-SERVER-AUTH-INVALID-PASSWORD-CHANGE-AUTH-TOKEN-CHAR-FUNCTION-001', 'server-auth-invalid-password-change-auth-token-char',
        ('character-set', 'upper-range-whole'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-excluded')),
    'serverauthinvalidloginidentifierchar': ('ID-SERVER-AUTH-INVALID-LOGIN-IDENTIFIER-CHAR-FUNCTION-001', 'server-auth-invalid-login-identifier-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverauthinvalidgooglesubjectchar': ('ID-SERVER-AUTH-INVALID-GOOGLE-SUBJECT-CHAR-FUNCTION-001', 'server-auth-invalid-google-subject-char',
        ('character-set', 'upper-range-whole'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-excluded')),
    'serverextraisunsafecheckoutselectorchar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-CHECKOUT-SELECTOR-CHAR-FUNCTION-001', 'server-extra-is-unsafe-checkout-selector-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisunsafecheckouttargetpartychar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-CHECKOUT-TARGET-PARTY-CHAR-FUNCTION-001', 'server-extra-is-unsafe-checkout-target-party-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisunsafeinventorytextchar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-INVENTORY-TEXT-CHAR-FUNCTION-001', 'server-extra-is-unsafe-inventory-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisunsaferoomnamechar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-ROOM-NAME-CHAR-FUNCTION-001', 'server-extra-is-unsafe-room-name-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisunsafeassetsearchquerychar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-ASSET-SEARCH-QUERY-CHAR-FUNCTION-001', 'server-extra-is-unsafe-asset-search-query-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverextraisunsafeassetqrtokenchar': ('PRIV-SERVER-EXTRA-IS-UNSAFE-ASSET-QR-TOKEN-CHAR-FUNCTION-001', 'server-extra-is-unsafe-asset-qr-token-char',
        ('character-set', 'upper-range-whole'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-excluded')),
    'serverextraisgraphnodeidatom': ('PRIV-SERVER-EXTRA-IS-GRAPH-NODE-ID-ATOM-FUNCTION-001', 'server-extra-is-graph-node-id-atom',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'serverfanclubinvalidfanclubinboxstatuschar': ('ART-SERVER-FAN-CLUB-INVALID-FAN-CLUB-INBOX-STATUS-CHAR-FUNCTION-001', 'server-fan-club-invalid-fan-club-inbox-status-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverinstagramoauthisunsafeinstagrammediatimestampchar': ('AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-INSTAGRAM-MEDIA-TIMESTAMP-CHAR-FUNCTION-001', 'server-instagram-o-auth-is-unsafe-instagram-media-timestamp-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serverinternshipsisunsafeinternlongtextchar': ('OPS-SERVER-INTERNSHIPS-IS-UNSAFE-INTERN-LONG-TEXT-CHAR-FUNCTION-001', 'server-internships-is-unsafe-intern-long-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'serviceseventdiscoveryisunsupportedprovidermultilinechar': ('EVT-SERVICES-EVENT-DISCOVERY-IS-UNSUPPORTED-PROVIDER-MULTILINE-CHAR-FUNCTION-001', 'services-event-discovery-is-unsupported-provider-multiline-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesfacebookmessagingisgraphnodeidatom': ('MSG-SERVICES-FACEBOOK-MESSAGING-IS-GRAPH-NODE-ID-ATOM-FUNCTION-001', 'services-facebook-messaging-is-graph-node-id-atom',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servicesinstagrammessagingisgraphnodeidatom': ('MSG-SERVICES-INSTAGRAM-MESSAGING-IS-GRAPH-NODE-ID-ATOM-FUNCTION-001', 'services-instagram-messaging-is-graph-node-id-atom',
        ('character-set', 'ascii-only'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'accented-letter-accepted')),
    'servicesinstagramsyncisunsupportedinstagrammediacaptionchar': ('SOCIAL-SERVICES-INSTAGRAM-SYNC-IS-UNSUPPORTED-INSTAGRAM-MEDIA-CAPTION-CHAR-FUNCTION-001', 'services-instagram-sync-is-unsupported-instagram-media-caption-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'servicesllmchatinvalidmodelreplychar': ('SOCIAL-SERVICES-LLM-CHAT-INVALID-MODEL-REPLY-CHAR-FUNCTION-001', 'services-llm-chat-invalid-model-reply-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'trialsserverisunsafephonechar': ('PRIV-TRIALS-SERVER-IS-UNSAFE-PHONE-CHAR-FUNCTION-001', 'trials-server-is-unsafe-phone-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'trialsserverinvalidpublictextchar': ('PRIV-TRIALS-SERVER-INVALID-PUBLIC-TEXT-CHAR-FUNCTION-001', 'trials-server-invalid-public-text-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'whatsapphistoryisunsafestoredwhatsappexternalidchar': ('MSG-WHATS-APP-HISTORY-IS-UNSAFE-STORED-WHATS-APP-EXTERNAL-ID-CHAR-FUNCTION-001', 'whats-app-history-is-unsafe-stored-whats-app-external-id-char',
        ('character-set', 'bounded-above'),
        ('listed-character-holds', 'unlisted-character-does-not'),
        ('listed-character-excluded', 'last-code-point-accepted')),
    'apitypesisvalidmarketplaceemaildomainlabel': ('AUTH-API-TYPES-IS-VALID-MARKETPLACE-EMAIL-DOMAIN-LABEL-FUNCTION-001', 'api-types-is-valid-marketplace-email-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'apitypesisvalidpaypalcapturepaypalid': ('AUTH-API-TYPES-IS-VALID-PAY-PAL-CAPTURE-PAYPAL-ID-FUNCTION-001', 'api-types-is-valid-pay-pal-capture-paypal-id',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'apiwhatsappisenrollmentcommandtoken': ('PRIV-API-WHATS-APP-IS-ENROLLMENT-COMMAND-TOKEN-FUNCTION-001', 'api-whats-app-is-enrollment-command-token',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'apiwhatsappisvaliddomainlabel': ('PRIV-API-WHATS-APP-IS-VALID-DOMAIN-LABEL-FUNCTION-001', 'api-whats-app-is-valid-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'apiwhatsappisvalidleadcompletiontoken': ('PRIV-API-WHATS-APP-IS-VALID-LEAD-COMPLETION-TOKEN-FUNCTION-001', 'api-whats-app-is-valid-lead-completion-token',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'commercecheckoutstorevalidproviderreference': ('PAY-COMMERCE-CHECKOUT-STORE-VALID-PROVIDER-REFERENCE-FUNCTION-001', 'commerce-checkout-store-valid-provider-reference',
        ('required-character',),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'second-text-accepted')),
    'commercedomorefundstorevalidreference': ('PAY-COMMERCE-DOMO-REFUND-STORE-VALID-REFERENCE-FUNCTION-001', 'commerce-domo-refund-store-valid-reference',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'commercepaymentintentstorevalididempotencykey': ('PAY-COMMERCE-PAYMENT-INTENT-STORE-VALID-IDEMPOTENCY-KEY-FUNCTION-001', 'commerce-payment-intent-store-valid-idempotency-key',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'commercepaymentintentstorevalidcorrelationid': ('PAY-COMMERCE-PAYMENT-INTENT-STORE-VALID-CORRELATION-ID-FUNCTION-001', 'commerce-payment-intent-store-valid-correlation-id',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'commerceprovideradaptervalidprovideridentifier': ('MKT-COMMERCE-PROVIDER-ADAPTER-VALID-PROVIDER-IDENTIFIER-FUNCTION-001', 'commerce-provider-adapter-valid-provider-identifier',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'commerceprovidereventstorevalidencryptionkey': ('EVT-COMMERCE-PROVIDER-EVENT-STORE-VALID-ENCRYPTION-KEY-FUNCTION-001', 'commerce-provider-event-store-valid-encryption-key',
        ('length-range', 'required-character'),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'other-text-accepted-2')),
    'commerceprovidereventstorevalideventtype': ('EVT-COMMERCE-PROVIDER-EVENT-STORE-VALID-EVENT-TYPE-FUNCTION-001', 'commerce-provider-event-store-valid-event-type',
        ('required-character',),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'second-text-accepted')),
    'commerceproviderexecutionstorevalididempotencykey': ('PAY-COMMERCE-PROVIDER-EXECUTION-STORE-VALID-IDEMPOTENCY-KEY-FUNCTION-001', 'commerce-provider-execution-store-valid-idempotency-key',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'commerceproviderexecutionstorevalidproviderreference': ('PAY-COMMERCE-PROVIDER-EXECUTION-STORE-VALID-PROVIDER-REFERENCE-FUNCTION-001', 'commerce-provider-execution-store-valid-provider-reference',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'commerceproviderexecutionstorevalidencryptionkey': ('PAY-COMMERCE-PROVIDER-EXECUTION-STORE-VALID-ENCRYPTION-KEY-FUNCTION-001', 'commerce-provider-execution-store-valid-encryption-key',
        ('length-range', 'required-character'),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'other-text-accepted-2')),
    'commercerefundstorevalididempotencykey': ('REF-COMMERCE-REFUND-STORE-VALID-IDEMPOTENCY-KEY-FUNCTION-001', 'commerce-refund-store-valid-idempotency-key',
        ('length-range', 'required-character'),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'other-text-accepted-2')),
    'commercerefundstorevalidproviderreference': ('REF-COMMERCE-REFUND-STORE-VALID-PROVIDER-REFERENCE-FUNCTION-001', 'commerce-refund-store-valid-provider-reference',
        ('required-character',),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'second-text-accepted')),
    'configvalidemailpart': ('AUTH-CONFIG-VALID-EMAIL-PART-FUNCTION-001', 'config-valid-email-part',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'configvaliddomainlabel': ('AUTH-CONFIG-VALID-DOMAIN-LABEL-FUNCTION-001', 'config-valid-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'contractsserverisvalidcontractemaildomainlabel': ('CONTRACT-CONTRACTS-SERVER-IS-VALID-CONTRACT-EMAIL-DOMAIN-LABEL-FUNCTION-001', 'contracts-server-is-valid-contract-email-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'contractsserverisvalidcontractemailfinaldomainlabel': ('CONTRACT-CONTRACTS-SERVER-IS-VALID-CONTRACT-EMAIL-FINAL-DOMAIN-LABEL-FUNCTION-001', 'contracts-server-is-valid-contract-email-final-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'coursespublicmetadataisvalidnormalizedcourseslug': ('PRIV-COURSES-PUBLIC-METADATA-IS-VALID-NORMALIZED-COURSE-SLUG-FUNCTION-001', 'courses-public-metadata-is-valid-normalized-course-slug',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'musicreleasecontentvalidationvalidterritory': ('MEDIA-MUSIC-RELEASE-CONTENT-VALIDATION-VALID-TERRITORY-FUNCTION-001', 'music-release-content-validation-valid-territory',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'musicreleasestorages3validuploadid': ('MEDIA-MUSIC-RELEASE-STORAGE-S3-VALID-UPLOAD-ID-FUNCTION-001', 'music-release-storage-s3-valid-upload-id',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'publicurlisvalidemaildomainlabel': ('PRIV-PUBLIC-URL-IS-VALID-EMAIL-DOMAIN-LABEL-FUNCTION-001', 'public-url-is-valid-email-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'routesacademyisvalidacademyemaildomainlabel': ('AUTH-ROUTES-ACADEMY-IS-VALID-ACADEMY-EMAIL-DOMAIN-LABEL-FUNCTION-001', 'routes-academy-is-valid-academy-email-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'servereventticketcheckoutticketcheckoutawaitspayment': ('PAY-SERVER-EVENT-TICKET-CHECKOUT-TICKET-CHECKOUT-AWAITS-PAYMENT-FUNCTION-001', 'server-event-ticket-checkout-ticket-checkout-awaits-payment',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'servermusicreleaseuploadvalidsha256': ('MEDIA-SERVER-MUSIC-RELEASE-UPLOAD-VALID-SHA256-FUNCTION-001', 'server-music-release-upload-valid-sha256',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'servermusicreleaseuploadvalidetag': ('MEDIA-SERVER-MUSIC-RELEASE-UPLOAD-VALID-ETAG-FUNCTION-001', 'server-music-release-upload-valid-etag',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'serverservicestorefrontisdatafastcheckoutcreationsuccess': ('PAY-SERVER-SERVICE-STOREFRONT-IS-DATAFAST-CHECKOUT-CREATION-SUCCESS-FUNCTION-001', 'server-service-storefront-is-datafast-checkout-creation-success',
        ('fixed-part',),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'second-text-accepted')),
    'serveradminisvalidadminemaildomainlabel': ('ID-SERVER-ADMIN-IS-VALID-ADMIN-EMAIL-DOMAIN-LABEL-FUNCTION-001', 'server-admin-is-valid-admin-email-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'serverauthisvalidauthdomainlabel': ('ID-SERVER-AUTH-IS-VALID-AUTH-DOMAIN-LABEL-FUNCTION-001', 'server-auth-is-valid-auth-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'serverextraisvalidcheckoutholderdomainlabel': ('PRIV-SERVER-EXTRA-IS-VALID-CHECKOUT-HOLDER-DOMAIN-LABEL-FUNCTION-001', 'server-extra-is-valid-checkout-holder-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'serverextraisvalidassetphotopathsegment': ('PRIV-SERVER-EXTRA-IS-VALID-ASSET-PHOTO-PATH-SEGMENT-FUNCTION-001', 'server-extra-is-valid-asset-photo-path-segment',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'serverfeedbackisvaliddomainlabel': ('MEDIA-SERVER-FEEDBACK-IS-VALID-DOMAIN-LABEL-FUNCTION-001', 'server-feedback-is-valid-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'serverinstagramoauthhasambiguousinstagramusernamedots': ('AUTH-SERVER-INSTAGRAM-O-AUTH-HAS-AMBIGUOUS-INSTAGRAM-USERNAME-DOTS-FUNCTION-001', 'server-instagram-o-auth-has-ambiguous-instagram-username-dots',
        ('fixed-part',),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'second-text-accepted')),
    'serverproposalsisvalidproposaldomainlabel': ('PROPOSAL-SERVER-PROPOSALS-IS-VALID-PROPOSAL-DOMAIN-LABEL-FUNCTION-001', 'server-proposals-is-valid-proposal-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'serverproposalsissafetemplatekey': ('PROPOSAL-SERVER-PROPOSALS-IS-SAFE-TEMPLATE-KEY-FUNCTION-001', 'server-proposals-is-safe-template-key',
        ('accepted-texts', 'characters'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'serviceseventdiscoverylinkeddataissitemapdocument': ('EVT-SERVICES-EVENT-DISCOVERY-LINKED-DATA-IS-SITEMAP-DOCUMENT-FUNCTION-001', 'services-event-discovery-linked-data-is-sitemap-document',
        ('length-range',),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'second-text-accepted')),
    'storagevaultvalidprovidertoken': ('MEDIA-STORAGE-VAULT-VALID-PROVIDER-TOKEN-FUNCTION-001', 'storage-vault-valid-provider-token',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'trialsserverisvalidemaildomainlabel': ('PRIV-TRIALS-SERVER-IS-VALID-EMAIL-DOMAIN-LABEL-FUNCTION-001', 'trials-server-is-valid-email-domain-label',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'apiinstagramoauthnonemptytext': ('AUTH-API-INSTAGRAM-O-AUTH-NON-EMPTY-TEXT-FUNCTION-001', 'api-instagram-o-auth-non-empty-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'apinormalizeoptionalrequesttext': ('AUTH-API-NORMALIZE-OPTIONAL-REQUEST-TEXT-FUNCTION-001', 'api-normalize-optional-request-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'apitypesnormalizemarketplaceoptionalfield': ('AUTH-API-TYPES-NORMALIZE-MARKETPLACE-OPTIONAL-FIELD-FUNCTION-001', 'api-types-normalize-marketplace-optional-field',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'artistsenrichmentnonblank': ('ART-ARTISTS-ENRICHMENT-NON-BLANK-FUNCTION-001', 'artists-enrichment-non-blank',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'artistsenrichmentsignalbucket': ('ART-ARTISTS-ENRICHMENT-SIGNAL-BUCKET-FUNCTION-001', 'artists-enrichment-signal-bucket',
        ('case-1', 'case-2', 'case-3', 'case-4', 'case-5', 'case-6', 'case-7', 'case-8', 'case-9',
         'case-10', 'case-11', 'case-12', 'case-13', 'case-14', 'case-15', 'case-16', 'case-17', 'case-18',
         'case-19', 'case-20'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'campaignautomationnonemptytext': ('PRIV-CAMPAIGN-AUTOMATION-NON-EMPTY-TEXT-FUNCTION-001', 'campaign-automation-non-empty-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'commercecheckoutstorenormalizecurrency': ('PAY-COMMERCE-CHECKOUT-STORE-NORMALIZE-CURRENCY-FUNCTION-001', 'commerce-checkout-store-normalize-currency',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'commercepaymentintentstorenormalizedcurrency': ('PAY-COMMERCE-PAYMENT-INTENT-STORE-NORMALIZED-CURRENCY-FUNCTION-001', 'commerce-payment-intent-store-normalized-currency',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'commercepaypalwebhookisproviderreference': ('STORE-COMMERCE-PAYPAL-WEBHOOK-IS-PROVIDER-REFERENCE-FUNCTION-001', 'commerce-paypal-webhook-is-provider-reference',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'commercepaypalwebhookvalidpaypaleventtype': ('STORE-COMMERCE-PAYPAL-WEBHOOK-VALID-PAYPAL-EVENT-TYPE-FUNCTION-001', 'commerce-paypal-webhook-valid-paypal-event-type',
        ('accepted-texts', 'length-range'),
        ('accepted-text', 'rejected-text'),
        ('accepted-text-rejected', 'other-text-accepted')),
    'commerceprovideradapternormalizedcurrency': ('MKT-COMMERCE-PROVIDER-ADAPTER-NORMALIZED-CURRENCY-FUNCTION-001', 'commerce-provider-adapter-normalized-currency',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'commerceprovideradapterplacetopayvalidhttpsurl': ('PAY-COMMERCE-PROVIDER-ADAPTER-PLACE-TO-PAY-VALID-HTTPS-URL-FUNCTION-001', 'commerce-provider-adapter-place-to-pay-valid-https-url',
        ('length-range',),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'second-text-accepted')),
    'commerceprovidercapabilitiesnormalizecurrency': ('MKT-COMMERCE-PROVIDER-CAPABILITIES-NORMALIZE-CURRENCY-FUNCTION-001', 'commerce-provider-capabilities-normalize-currency',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'commerceprovidercapabilitiesnormalized': ('MKT-COMMERCE-PROVIDER-CAPABILITIES-NORMALIZED-FUNCTION-001', 'commerce-provider-capabilities-normalized',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'commerceprovidercapabilitiesproductflowfromtext': ('MKT-COMMERCE-PROVIDER-CAPABILITIES-PRODUCT-FLOW-FROM-TEXT-FUNCTION-001', 'commerce-provider-capabilities-product-flow-from-text',
        ('case-1', 'case-2', 'case-3', 'case-4', 'case-5', 'case-6', 'case-7', 'case-8', 'other-texts'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'commercerefundstorenormalizecurrency': ('REF-COMMERCE-REFUND-STORE-NORMALIZE-CURRENCY-FUNCTION-001', 'commerce-refund-store-normalize-currency',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'configisvalidconnectionsslmode': ('AUTH-CONFIG-IS-VALID-CONNECTION-SSL-MODE-FUNCTION-001', 'config-is-valid-connection-ssl-mode',
        ('length-range', 'required-character'),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'other-text-accepted-2')),
    'confignonempty': ('AUTH-CONFIG-NON-EMPTY-FUNCTION-001', 'config-non-empty',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'coursesmetadatanormalizeslug': ('COURSE-COURSES-METADATA-NORMALIZE-SLUG-FUNCTION-001', 'courses-metadata-normalize-slug',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'coursesproductionnormalizelocale': ('PRIV-COURSES-PRODUCTION-NORMALIZE-LOCALE-FUNCTION-001', 'courses-production-normalize-locale',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result'),
        ('a-result', 'another-result'),
        ('strip-end-for-strip', 'drop-1-for-strip')),
    'coursespublicmetadatacleanoptional': ('PRIV-COURSES-PUBLIC-METADATA-CLEAN-OPTIONAL-FUNCTION-001', 'courses-public-metadata-clean-optional',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'cronbuildsummary': ('AUTH-CRON-BUILD-SUMMARY-FUNCTION-001', 'cron-build-summary',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-end-for-strip', 'take-1-for-strip')),
    'cronnonemptytext': ('AUTH-CRON-NON-EMPTY-TEXT-FUNCTION-001', 'cron-non-empty-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'cronnormalizehandle': ('AUTH-CRON-NORMALIZE-HANDLE-FUNCTION-001', 'cron-normalize-handle',
        ('part-of-the-text', 'dropped-characters', 'result-text'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'take-1-for-strip')),
    'invoicedatilpaymentmedium': ('EVT-INVOICE-DATIL-PAYMENT-MEDIUM-FUNCTION-001', 'invoice-datil-payment-medium',
        ('case-1', 'case-2', 'other-texts'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'operationstypesparseworkpriority': ('OPS-OPERATIONS-TYPES-PARSE-WORK-PRIORITY-FUNCTION-001', 'operations-types-parse-work-priority',
        ('case-1', 'case-2', 'case-3', 'case-4', 'other-texts'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'operationstypesparseworkstatus': ('OPS-OPERATIONS-TYPES-PARSE-WORK-STATUS-FUNCTION-001', 'operations-types-parse-work-status',
        ('case-1', 'case-2', 'case-3', 'case-4', 'case-5', 'case-6', 'case-7', 'other-texts'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'ragstorenonempty': ('AUTH-RAG-STORE-NON-EMPTY-FUNCTION-001', 'rag-store-non-empty',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'seednormalizeemail': ('ID-SEED-NORMALIZE-EMAIL-FUNCTION-001', 'seed-normalize-email',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'seedyoutubethumbnailurl': ('ID-SEED-YOUTUBE-THUMBNAIL-URL-FUNCTION-001', 'seed-youtube-thumbnail-url',
        ('every-text',),
        ('text-1', 'text-2'),
        ('changed-literal-1', 'changed-literal-2')),
    'serveradminnormalisecategory': ('ID-SERVER-ADMIN-NORMALISE-CATEGORY-FUNCTION-001', 'server-admin-normalise-category',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serveradminnormalisetext': ('ID-SERVER-ADMIN-NORMALISE-TEXT-FUNCTION-001', 'server-admin-normalise-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverauthcleanoptional': ('ID-SERVER-AUTH-CLEAN-OPTIONAL-FUNCTION-001', 'server-auth-clean-optional',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverauthprovideraccountemailinuseerror': ('ID-SERVER-AUTH-PROVIDER-ACCOUNT-EMAIL-IN-USE-ERROR-FUNCTION-001', 'server-auth-provider-account-email-in-use-error',
        ('every-text',),
        ('text-1', 'text-2'),
        ('changed-literal-1', 'changed-literal-2')),
    'serverauthstripouterasciispaces': ('ID-SERVER-AUTH-STRIP-OUTER-ASCII-SPACES-FUNCTION-001', 'server-auth-strip-outer-ascii-spaces',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result'),
        ('drop-while-for-drop-around', 'drop-while-end-for-drop-around')),
    'servercatalognonempty': ('REC-SERVER-CATALOG-NON-EMPTY-FUNCTION-001', 'server-catalog-non-empty',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'servercataloguuidtextexpr': ('REC-SERVER-CATALOG-UUID-TEXT-EXPR-FUNCTION-001', 'server-catalog-uuid-text-expr',
        ('case-1', 'case-2'),
        ('text-1', 'text-2'),
        ('changed-literal-1', 'changed-literal-2')),
    'servercommerceoperationsproviderqueryoutcome': ('PAY-SERVER-COMMERCE-OPERATIONS-PROVIDER-QUERY-OUTCOME-FUNCTION-001', 'server-commerce-operations-provider-query-outcome',
        ('case-1', 'case-2', 'case-3', 'case-4', 'case-5', 'case-6', 'case-7', 'case-8', 'case-9',
         'case-10', 'case-11', 'case-12', 'case-13', 'other-texts'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'serverddexnonempty': ('REC-SERVER-DDEX-NON-EMPTY-FUNCTION-001', 'server-ddex-non-empty',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverdirectoryactiveoffersql': ('ID-SERVER-DIRECTORY-ACTIVE-OFFER-SQL-FUNCTION-001', 'server-directory-active-offer-sql',
        ('every-text',),
        ('text-1', 'text-2'),
        ('changed-literal-1', 'changed-literal-2')),
    'serverdirectorycleanoptionaltext': ('ID-SERVER-DIRECTORY-CLEAN-OPTIONAL-TEXT-FUNCTION-001', 'server-directory-clean-optional-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverdirectoryfavoritetargeteligibilitysql': ('ID-SERVER-DIRECTORY-FAVORITE-TARGET-ELIGIBILITY-SQL-FUNCTION-001', 'server-directory-favorite-target-eligibility-sql',
        ('case-1', 'case-2', 'case-3', 'case-4', 'other-texts'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'serverdirectorynormalizeoptional': ('ID-SERVER-DIRECTORY-NORMALIZE-OPTIONAL-FUNCTION-001', 'server-directory-normalize-optional',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverdirectorysafestoredprofileurlsql': ('ID-SERVER-DIRECTORY-SAFE-STORED-PROFILE-URL-SQL-FUNCTION-001', 'server-directory-safe-stored-profile-url-sql',
        ('every-text',),
        ('text-1', 'text-2'),
        ('changed-literal-1', 'changed-literal-2')),
    'serverextranonemptytext': ('PRIV-SERVER-EXTRA-NON-EMPTY-TEXT-FUNCTION-001', 'server-extra-non-empty-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverextranormalizeassetsearchquery': ('PRIV-SERVER-EXTRA-NORMALIZE-ASSET-SEARCH-QUERY-FUNCTION-001', 'server-extra-normalize-asset-search-query',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'converted-result',
         'settled-result', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverextranormalizeoptionaltextfield': ('PRIV-SERVER-EXTRA-NORMALIZE-OPTIONAL-TEXT-FIELD-FUNCTION-001', 'server-extra-normalize-optional-text-field',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverextrastripnonemptytext': ('PRIV-SERVER-EXTRA-STRIP-NON-EMPTY-TEXT-FUNCTION-001', 'server-extra-strip-non-empty-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverfeedbacknormalizeoptionalfeedbacktext': ('MEDIA-SERVER-FEEDBACK-NORMALIZE-OPTIONAL-FEEDBACK-TEXT-FUNCTION-001', 'server-feedback-normalize-optional-feedback-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverlivesessionslivesessionmusicianpartynotes': ('MEDIA-SERVER-LIVE-SESSIONS-LIVE-SESSION-MUSICIAN-PARTY-NOTES-FUNCTION-001', 'server-live-sessions-live-session-musician-party-notes',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'servermerchnonblank': ('PAY-SERVER-MERCH-NON-BLANK-FUNCTION-001', 'server-merch-non-blank',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverproposalscanonicaltemplatekey': ('PROPOSAL-SERVER-PROPOSALS-CANONICAL-TEMPLATE-KEY-FUNCTION-001', 'server-proposals-canonical-template-key',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverproposalsnormalizeproposalstatus': ('PROPOSAL-SERVER-PROPOSALS-NORMALIZE-PROPOSAL-STATUS-FUNCTION-001', 'server-proposals-normalize-proposal-status',
        ('case-1', 'case-2', 'other-texts'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'serverproposalsnormalizetext': ('PROPOSAL-SERVER-PROPOSALS-NORMALIZE-TEXT-FUNCTION-001', 'server-proposals-normalize-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serverradiofacetcounts': ('AUTH-SERVER-RADIO-FACET-COUNTS-FUNCTION-001', 'server-radio-facet-counts',
        ('every-text',),
        ('text-1', 'text-2'),
        ('changed-literal-1', 'changed-literal-2')),
    'serverreviewsmarketplacelistingpublicclause': ('WEB-SERVER-REVIEWS-MARKETPLACE-LISTING-PUBLIC-CLAUSE-FUNCTION-001', 'server-reviews-marketplace-listing-public-clause',
        ('every-text',),
        ('text-1', 'text-2'),
        ('changed-literal-1', 'changed-literal-2')),
    'serversocialsyncbuildsummary': ('SOCIAL-SERVER-SOCIAL-SYNC-BUILD-SUMMARY-FUNCTION-001', 'server-social-sync-build-summary',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-end-for-strip', 'take-1-for-strip')),
    'serversocialsyncnonemptytext': ('SOCIAL-SERVER-SOCIAL-SYNC-NON-EMPTY-TEXT-FUNCTION-001', 'server-social-sync-non-empty-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serversocialsyncnormalizeplatform': ('SOCIAL-SERVER-SOCIAL-SYNC-NORMALIZE-PLATFORM-FUNCTION-001', 'server-social-sync-normalize-platform',
        ('part-of-the-text', 'dropped-characters', 'result-text', 'converted-result', 'settled-result',
         'only-such-part'),
        ('a-result', 'another-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'serviceseventdiscoverypublicationisdraftsourcestatus': ('EVT-SERVICES-EVENT-DISCOVERY-PUBLICATION-IS-DRAFT-SOURCE-STATUS-FUNCTION-001', 'services-event-discovery-publication-is-draft-source-status',
        ('length-range', 'required-character'),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'other-text-accepted-2')),
    'serviceseventlogisticsroutesgoogletravelmode': ('EVT-SERVICES-EVENT-LOGISTICS-ROUTES-GOOGLE-TRAVEL-MODE-FUNCTION-001', 'services-event-logistics-routes-google-travel-mode',
        ('case-1', 'case-2', 'case-3', 'case-4', 'other-texts'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'servicesfacebookmessagingnonemptytext': ('MSG-SERVICES-FACEBOOK-MESSAGING-NON-EMPTY-TEXT-FUNCTION-001', 'services-facebook-messaging-non-empty-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'servicesinstagrammessagingnonemptytext': ('MSG-SERVICES-INSTAGRAM-MESSAGING-NON-EMPTY-TEXT-FUNCTION-001', 'services-instagram-messaging-non-empty-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'servicesllmchatnonemptytext': ('SOCIAL-SERVICES-LLM-CHAT-NON-EMPTY-TEXT-FUNCTION-001', 'services-llm-chat-non-empty-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'trialsservernormalizeclasssessionstatusfilter': ('PRIV-TRIALS-SERVER-NORMALIZE-CLASS-SESSION-STATUS-FILTER-FUNCTION-001', 'trials-server-normalize-class-session-status-filter',
        ('case-1', 'case-2', 'case-3', 'case-4', 'other-texts'),
        ('text-1', 'text-2', 'text-3'),
        ('changed-literal-1', 'changed-literal-2')),
    'useractivitycleandisplayname': ('GROWTH-USER-ACTIVITY-CLEAN-DISPLAY-NAME-FUNCTION-001', 'user-activity-clean-display-name',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'whatsapphistorycleanmaybetext': ('MSG-WHATS-APP-HISTORY-CLEAN-MAYBE-TEXT-FUNCTION-001', 'whats-app-history-clean-maybe-text',
        ('present-when', 'part-of-the-text', 'dropped-characters', 'result-text', 'only-such-part'),
        ('a-result', 'another-result', 'no-result', 'no-text'),
        ('strip-start-for-strip', 'strip-end-for-strip')),
    'whatsapphistoryiswhatsapptemplateplaceholder': ('MSG-WHATS-APP-HISTORY-IS-WHATS-APP-TEMPLATE-PLACEHOLDER-FUNCTION-001', 'whats-app-history-is-whats-app-template-placeholder',
        ('fixed-part',),
        ('accepted-text', 'rejected-text'),
        ('other-text-accepted', 'second-text-accepted')),
    'authmodulename': ('AUTH-AUTH-MODULE-NAME-FUNCTION-001', 'auth-module-name',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8',
         'distinct-texts'),
        ('module-crm', 'module-scheduling', 'module-packages'),
        ('changed-value-1', 'changed-value-2')),
    'authmoduleregistrycode': ('AUTH-AUTH-MODULE-REGISTRY-CODE-FUNCTION-001', 'auth-module-registry-code',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8',
         'distinct-texts'),
        ('module-crm', 'module-scheduling', 'module-packages'),
        ('changed-value-1', 'changed-value-2')),
    'auththrottleauththrottlescopetext': ('AUTH-AUTH-THROTTLE-AUTH-THROTTLE-SCOPE-TEXT-FUNCTION-001', 'auth-throttle-auth-throttle-scope-text',
        ('value-1', 'value-2', 'value-3', 'distinct-texts'),
        ('throttle-login-failure', 'throttle-signup', 'throttle-password-reset'),
        ('changed-value-1', 'changed-value-2')),
    'commercecheckoutstorecheckoutenvironmenttext': ('PAY-COMMERCE-CHECKOUT-STORE-CHECKOUT-ENVIRONMENT-TEXT-FUNCTION-001', 'commerce-checkout-store-checkout-environment-text',
        ('value-1', 'value-2', 'distinct-texts'),
        ('checkout-sandbox', 'checkout-production'),
        ('changed-value-1', 'changed-value-2')),
    'commercecheckoutstorepaymentattemptstagetext': ('PAY-COMMERCE-CHECKOUT-STORE-PAYMENT-ATTEMPT-STAGE-TEXT-FUNCTION-001', 'commerce-checkout-store-payment-attempt-stage-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'distinct-texts'),
        ('attempt-created', 'attempt-requires-customer-action', 'attempt-processing'),
        ('changed-value-1', 'changed-value-2')),
    'commercecheckoutstorepaymentoperationtext': ('PAY-COMMERCE-CHECKOUT-STORE-PAYMENT-OPERATION-TEXT-FUNCTION-001', 'commerce-checkout-store-payment-operation-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'distinct-texts'),
        ('operation-create', 'operation-authorize', 'operation-capture'),
        ('changed-value-1', 'changed-value-2')),
    'commercecheckoutstorepaymentprovidertext': ('PAY-COMMERCE-CHECKOUT-STORE-PAYMENT-PROVIDER-TEXT-FUNCTION-001', 'commerce-checkout-store-payment-provider-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8', 'value-9',
         'distinct-texts'),
        ('provider-datafast', 'provider-pay-pal', 'provider-place-to-pay'),
        ('changed-value-1', 'changed-value-2')),
    'commercecoursecheckoutcourseenrollmentstatetext': ('PAY-COMMERCE-COURSE-CHECKOUT-COURSE-ENROLLMENT-STATE-TEXT-FUNCTION-001', 'commerce-course-checkout-course-enrollment-state-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8',
         'distinct-texts'),
        ('enrollment-seat-held', 'enrollment-enrolled', 'enrollment-waitlisted'),
        ('changed-value-1', 'changed-value-2')),
    'commercedomoquotesdomoquotestatetext': ('PAY-COMMERCE-DOMO-QUOTES-DOMO-QUOTE-STATE-TEXT-FUNCTION-001', 'commerce-domo-quotes-domo-quote-state-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8', 'value-9',
         'value-10', 'value-11', 'distinct-texts'),
        ('domo-draft', 'domo-sent', 'domo-viewed'),
        ('changed-value-1', 'changed-value-2')),
    'commerceeventticketsticketfulfillmentstatetext': ('EVT-COMMERCE-EVENT-TICKETS-TICKET-FULFILLMENT-STATE-TEXT-FUNCTION-001', 'commerce-event-tickets-ticket-fulfillment-state-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8',
         'distinct-texts'),
        ('ticket-seat-held', 'ticket-issued', 'ticket-transfer-requested'),
        ('changed-value-1', 'changed-value-2')),
    'commercemarketplaceoperationsmarketplacecustomerrequestkindtext': ('MKT-COMMERCE-MARKETPLACE-OPERATIONS-MARKETPLACE-CUSTOMER-REQUEST-KIND-TEXT-FUNCTION-001', 'commerce-marketplace-operations-marketplace-customer-request-kind-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'distinct-texts'),
        ('sale-cancellation-request', 'sale-return-request', 'rental-cancellation-request'),
        ('changed-value-1', 'changed-value-2')),
    'commercemarketplaceoperationsmarketplacecustomerrequeststatustext': ('MKT-COMMERCE-MARKETPLACE-OPERATIONS-MARKETPLACE-CUSTOMER-REQUEST-STATUS-TEXT-FUNCTION-001', 'commerce-marketplace-operations-marketplace-customer-request-status-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'distinct-texts'),
        ('customer-request-submitted', 'customer-request-needs-quote', 'customer-request-approved'),
        ('changed-value-1', 'changed-value-2')),
    'commercemarketplaceoperationsmarketplacedepositsettlementmethodtext': ('MKT-COMMERCE-MARKETPLACE-OPERATIONS-MARKETPLACE-DEPOSIT-SETTLEMENT-METHOD-TEXT-FUNCTION-001', 'commerce-marketplace-operations-marketplace-deposit-settlement-method-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'distinct-texts'),
        ('deposit-bank-transfer', 'deposit-cash', 'deposit-pos'),
        ('changed-value-1', 'changed-value-2')),
    'commercemarketplacerentalsmarketplacedepositstatetext': ('MKT-COMMERCE-MARKETPLACE-RENTALS-MARKETPLACE-DEPOSIT-STATE-TEXT-FUNCTION-001', 'commerce-marketplace-rentals-marketplace-deposit-state-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8', 'value-9',
         'value-10', 'distinct-texts'),
        ('deposit-awaiting-payment', 'deposit-collected', 'deposit-inspection-pending'),
        ('changed-value-1', 'changed-value-2')),
    'commercemarketplacerentalsmarketplacerentalstatetext': ('MKT-COMMERCE-MARKETPLACE-RENTALS-MARKETPLACE-RENTAL-STATE-TEXT-FUNCTION-001', 'commerce-marketplace-rentals-marketplace-rental-state-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8', 'value-9',
         'value-10', 'value-11', 'value-12', 'value-13', 'value-14', 'value-15', 'distinct-texts'),
        ('rental-on-hold', 'rental-confirmed', 'rental-ready-for-handoff'),
        ('changed-value-1', 'changed-value-2')),
    'commercemarketplacesalesmarketplacefulfillmentmethodtext': ('MKT-COMMERCE-MARKETPLACE-SALES-MARKETPLACE-FULFILLMENT-METHOD-TEXT-FUNCTION-001', 'commerce-marketplace-sales-marketplace-fulfillment-method-text',
        ('value-1', 'value-2', 'value-3', 'distinct-texts'),
        ('marketplace-pickup', 'marketplace-local-delivery', 'marketplace-shipping'),
        ('changed-value-1', 'changed-value-2')),
    'commercemarketplacesalesmarketplacefulfillmentstatetext': ('MKT-COMMERCE-MARKETPLACE-SALES-MARKETPLACE-FULFILLMENT-STATE-TEXT-FUNCTION-001', 'commerce-marketplace-sales-marketplace-fulfillment-state-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8', 'value-9',
         'value-10', 'value-11', 'value-12', 'value-13', 'value-14', 'distinct-texts'),
        ('marketplace-on-hold', 'marketplace-ready-to-fulfill', 'marketplace-picking'),
        ('changed-value-1', 'changed-value-2')),
    'commercemerchprocessorfeeprocessorfeesourcetext': ('MKT-COMMERCE-MERCH-PROCESSOR-FEE-PROCESSOR-FEE-SOURCE-TEXT-FUNCTION-001', 'commerce-merch-processor-fee-processor-fee-source-text',
        ('value-1', 'value-2', 'value-3', 'distinct-texts'),
        ('fee-provider-reported', 'fee-staff-recorded', 'fee-none'),
        ('changed-value-1', 'changed-value-2')),
    'commercemerchprocessorfeestafffeerefusalmessage': ('MKT-COMMERCE-MERCH-PROCESSOR-FEE-STAFF-FEE-REFUSAL-MESSAGE-FUNCTION-001', 'commerce-merch-processor-fee-staff-fee-refusal-message',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'distinct-texts'),
        ('staff-fee-order-missing', 'staff-fee-not-paid', 'staff-fee-provider-reported'),
        ('changed-value-1', 'changed-value-2')),
    'commercemerchrefundexecutionexecutionstatetext': ('MKT-COMMERCE-MERCH-REFUND-EXECUTION-EXECUTION-STATE-TEXT-FUNCTION-001', 'commerce-merch-refund-execution-execution-state-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'distinct-texts'),
        ('executing', 'awaiting-readback', 'outcome-unknown'),
        ('changed-value-1', 'changed-value-2')),
    'commercemerchrefundexecutionrefundrailtext': ('MKT-COMMERCE-MERCH-REFUND-EXECUTION-REFUND-RAIL-TEXT-FUNCTION-001', 'commerce-merch-refund-execution-refund-rail-text',
        ('value-1', 'value-2', 'distinct-texts'),
        ('rail-pay-pal', 'rail-manual'),
        ('changed-value-1', 'changed-value-2')),
    'commercepaymentintentstorecapturemethodtext': ('PAY-COMMERCE-PAYMENT-INTENT-STORE-CAPTURE-METHOD-TEXT-FUNCTION-001', 'commerce-payment-intent-store-capture-method-text',
        ('value-1', 'value-2', 'distinct-texts'),
        ('capture-automatic', 'capture-manual'),
        ('changed-value-1', 'changed-value-2')),
    'commerceprovidercapabilitiespaymentcapabilitytext': ('MKT-COMMERCE-PROVIDER-CAPABILITIES-PAYMENT-CAPABILITY-TEXT-FUNCTION-001', 'commerce-provider-capabilities-payment-capability-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8', 'value-9',
         'value-10', 'value-11', 'value-12', 'value-13', 'value-14', 'value-15', 'value-16', 'value-17',
         'value-18', 'distinct-texts'),
        ('capability-one-time', 'capability-recurring', 'capability-tokenization'),
        ('changed-value-1', 'changed-value-2')),
    'commerceprovidercapabilitiespaymentmethodtext': ('MKT-COMMERCE-PROVIDER-CAPABILITIES-PAYMENT-METHOD-TEXT-FUNCTION-001', 'commerce-provider-capabilities-payment-method-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'distinct-texts'),
        ('method-card', 'method-pay-pal-wallet', 'method-bank-redirect'),
        ('changed-value-1', 'changed-value-2')),
    'commerceprovidercapabilitiesproductflowtext': ('MKT-COMMERCE-PROVIDER-CAPABILITIES-PRODUCT-FLOW-TEXT-FUNCTION-001', 'commerce-provider-capabilities-product-flow-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8',
         'distinct-texts'),
        ('flow-merchandise', 'flow-booking', 'flow-professional-service'),
        ('changed-value-1', 'changed-value-2')),
    'commerceproviderexecutionstoremerchrailprovider': ('PAY-COMMERCE-PROVIDER-EXECUTION-STORE-MERCH-RAIL-PROVIDER-FUNCTION-001', 'commerce-provider-execution-store-merch-rail-provider',
        ('value-1', 'value-2', 'value-3', 'value-4'),
        ('merch-rail-hosted', 'merch-rail-bank-transfer', 'merch-rail-pay-pal'),
        ('changed-value-1', 'changed-value-2')),
    'commerceproviderexecutionstoremerchrailswitch': ('PAY-COMMERCE-PROVIDER-EXECUTION-STORE-MERCH-RAIL-SWITCH-FUNCTION-001', 'commerce-provider-execution-store-merch-rail-switch',
        ('value-1', 'value-2', 'value-3', 'value-4'),
        ('merch-rail-hosted', 'merch-rail-bank-transfer', 'merch-rail-pay-pal'),
        ('changed-value-1', 'changed-value-2')),
    'commerceservicebookingsservicebookingstatetext': ('BOOK-COMMERCE-SERVICE-BOOKINGS-SERVICE-BOOKING-STATE-TEXT-FUNCTION-001', 'commerce-service-bookings-service-booking-state-text',
        ('value-1', 'value-2', 'value-3', 'value-4', 'value-5', 'value-6', 'value-7', 'value-8', 'value-9',
         'value-10', 'value-11', 'value-12', 'value-13', 'distinct-texts'),
        ('booking-on-hold', 'booking-confirmed', 'booking-scheduled'),
        ('changed-value-1', 'changed-value-2')),
    'fansartistrecommendationsrecommendationreasoncode': ('COMMUNITY-FANS-ARTIST-RECOMMENDATIONS-RECOMMENDATION-REASON-CODE-FUNCTION-001', 'fans-artist-recommendations-recommendation-reason-code',
        ('value-1', 'value-2', 'distinct-texts'),
        ('similar-fans', 'popular'),
        ('changed-value-1', 'changed-value-2')),
    'serverextrametachannellabel': ('PRIV-SERVER-EXTRA-META-CHANNEL-LABEL-FUNCTION-001', 'server-extra-meta-channel-label',
        ('value-1', 'value-2', 'distinct-texts'),
        ('meta-instagram', 'meta-facebook'),
        ('changed-value-1', 'changed-value-2')),
    # GENERIC-SUITE-ROWS
}
for _name, (_requirement, _stem, _claims, _witnesses, _controls) in GENERIC_FUNCTION_SUITES.items():
    if _name in SUITES or _requirement in FUNCTION_CONTRACTS:
        raise ValueError('Function suite registered twice: ' + _name)
    FUNCTION_CONTRACTS[_requirement] = tuple(_requirement + ':' + _claim for _claim in _claims)
    SUITES[_name] = {
        'contract': 'formal/system/' + _stem + '-function.json', 'script': 'scripts/verify-' + _stem + '.py',
        'paths': SUITE_PATHS, 'claims': _claims, 'lemmas': (),
        'expectations': {**{_claim: 'unsat' for _claim in _claims},
                         **{'witness-' + _witness: 'sat' for _witness in _witnesses},
                         **{'control-' + _control: 'sat' for _control in _controls}},
    }


def sha(data):
    return hashlib.sha256(data).hexdigest()


def git(*args):
    return subprocess.check_output(['git', *args], cwd=ROOT, text=True).strip()


def capture_metadata():
    paths = ['formal/system/requirements.json'] + [s['contract'] for s in SUITES.values()]
    return {path: (ROOT/path).read_bytes() for path in paths}


def metadata_json(path, provenance, metadata=None):
    content = metadata[path] if metadata is not None else (ROOT/path).read_bytes()
    if (provenance.get('available') is not False
            and provenance.get('files', {}).get(path) != sha(content)):
        raise ValueError('Metadata differs from initial fingerprint: ' + path)
    return json.loads(content)


def fingerprint(requirements, metadata=None):
    captured = dict(metadata) if metadata is not None else capture_metadata()
    paths = {'formal/system/requirements.json', 'formal/system/authority-decisions.json',
             'formal/system/assurance-report.md', 'formal/system/function-contracts.md',
             'formal/system/payment-arithmetic.md',
             'docs/payments/ecuador-payment-platform-audit-2026-09-09.md',
             'docs/adr/0102-versioned-money-and-holds.md',
             'formal/system/requirements-verification.txt',
             'scripts/verification-report.py', 'scripts/verify-payment-arithmetic.py',
             'scripts/test-payment-arithmetic-verifier.py', 'scripts/test-verification-report.py',
             '.github/workflows/event-operations-formal.yml'}
    paths.update({'formal/system/auth-predicates.json', 'formal/system/auth-predicates.md',
                  'scripts/verify-auth-predicates.py', 'scripts/test-auth-predicates.py'})
    paths.update(json.loads(captured['formal/system/auth-predicates.json'])['reviewedSources'])
    paths.update({'formal/system/recovery-expiry-arithmetic.json', 'formal/system/recovery-expiry-arithmetic.md',
                  'scripts/verify-recovery-expiry.py', 'scripts/test-recovery-expiry-verifier.py',
                  'scripts/recovery-time-boundaries.py', 'scripts/test-recovery-time-postgres.sh'})
    paths.update(json.loads(captured['formal/system/recovery-expiry-arithmetic.json'])['reviewedSources'])
    paths.update({'formal/system/certificate-tools.json', 'formal/system/proof-certificates.md'})
    for suite in SUITES.values():
        paths.update({suite['contract'], suite['script'], *suite.get('paths', ())})
        paths.update(json.loads(captured[suite['contract']])['reviewedSources'])
    for row in requirements:
        for field in ('implementation', 'tests', 'formalModels'):
            paths.update(row[field])
    files = {p: sha(captured[p] if p in captured else (ROOT/p).read_bytes()) for p in sorted(paths)}
    return {'files': files, 'digest': sha(json.dumps(files, sort_keys=True).encode()),
            'revision': git('rev-parse', 'HEAD'), 'mobileGitlink': git('ls-tree', 'HEAD', 'tdf-mobile'),
            'worktreeDirty': bool(git('status', '--porcelain'))}


def count_status(rows):
    counts = Counter(row['status'] for row in rows)
    if set(counts) - set(STATUSES):
        raise ValueError('Unknown proof status')
    return {status: counts[status] for status in STATUSES}


def build_report(requirements, provenance, arithmetic_ok, reason, refuted=(), metadata=None, **receipts):
    if not set(receipts) <= set(SUITES):
        raise ValueError('Unknown proof suite receipt')
    rows, obligations = [], []
    for req in requirements:
        # Legacy PARTIAL/PASS labels never establish a mathematical proof.
        # All existing critical rows are conservatively P0 until individually triaged.
        risk = 'P0' if req.get('critical', False) else 'P1'
        row = {'requirementId': req['id'], 'requirement': req['statement'], 'authority': req['source'],
               'specification': {'file': 'formal/system/requirements.json', 'id': req['id']},
               'implementation': req['implementation'], 'interfaceBoundary': req['domain'],
               'risk': risk, 'riskBasis': 'Conservative mapping of existing critical flag; not a new business rule',
               'implementationCommit': provenance['revision'], 'sourceDigest': provenance['digest'],
               'status': 'UNPROVEN', 'legacyConformance': req['conformance'],
               'models': req['formalModels'], 'complementaryTests': req['tests'],
               'ambiguities': req['ambiguity'], 'obligations': []}
        for category, claim in (
            ('implementation', 'Every behavior at the mapped implementation boundary satisfies this requirement.'),
            ('refinement', 'Implementation initialization, steps and observations refine the normative specification.')):
            identity = req['id'] + ':' + category
            row['obligations'].append(identity)
            obligations.append({'id': identity, 'requirementId': req['id'], 'category': category,
                                'claim': claim, 'risk': risk, 'status': 'UNPROVEN',
                                'mapping': 'No complete machine-checked correspondence established by this runner',
                                'method': 'Not discharged', 'artifact': None,
                                'limitations': 'Existing models and tests are separate evidence; all unmapped behavior remains outside coverage.'})
        rows.append(row)
    for name, requirement in (('capture', 'SYS-MONEY-001'), ('refund', 'SYS-MONEY-002')):
        if requirement not in {row['requirementId'] for row in rows}:
            raise ValueError('Arithmetic requirement missing from register')
        for kind, claim in (
            ('safety', 'Admitted result equals the exact sum, strictly increases current and is <= limit.'),
            ('admission', 'Admission iff amount > 0 and the exact sum <= limit.'),
            ('caller-precondition', 'The outer lifecycle validator admits only nonnegative helper current and ceiling values; both capture ceilings are covered.')):
            caller = kind == 'caller-precondition'
            obligations.append({
                'id': f'{requirement}:{kind}', 'requirementId': requirement,
                'category': 'source-derived-SMT', 'risk': 'P0',
                'status': ('REFUTED' if f'{name}-{kind}' in refuted else
                           'PROVEN' if arithmetic_ok else 'UNPROVEN'), 'claim': claim,
                'mapping': ('Complete recognized transitionPayment guards and helper ceiling selectors lower to signed 64-bit bitvectors; arbitrary capture branch selection covers both ceilings.' if caller else
                            f'Restricted source recognizer lowers actual {name} guards/update to signed 64-bit bitvectors; 65-bit sign extension gives exact sums.'),
                'method': 'Z3 4.13.3 QF_BV UNSAT of negated claim, SAT witnesses; SMT-LIB replay',
                'artifact': f'arithmetic/{name}-{kind}.smt2' if arithmetic_ok or f'{name}-{kind}' in refuted else None,
                'assumptions': (['Defined signed Int64 lifecycle fields; no sign precondition'] if caller else
                                ['current and limit are nonnegative signed Int64 values']) +
                               ['restricted Haskell-to-SMT translator is correct', 'Z3 is sound'],
                'limitations': 'No verified compiler/translator, dispatch, persistence, active payment handler, concurrency or whole-program refinement proof. The source-to-formula relation and composition remain trusted.',
                'execution': reason})
            next(row for row in rows if row['requirementId'] == requirement)['obligations'].append(f'{requirement}:{kind}')
    for name, suite in SUITES.items():
        receipt = receipts.get(name)
        contract = metadata_json(suite['contract'], provenance, metadata)
        for claim in contract['obligations']:
            identity = claim['requirementId'] + ':' + claim['id']
            actual = next((o for o in (receipt or {}).get('obligations', [])
                           if o['id'] == claim['id']), {})
            status = actual.get('status', 'UNPROVEN')
            if status == 'PROVEN' and not ((receipt or {}).get('executionPassed') is True
                                           and (receipt or {}).get('replayPassed') is True):
                status = 'UNPROVEN'
            obligations.append({**claim, 'id': identity, 'status': status,
                                'artifact': name + '/' + actual['artifact'] if actual.get('artifact') else None})
            next(row for row in rows if row['requirementId'] == claim['requirementId'])['obligations'].append(identity)
    discharge_function_contracts(requirements, rows, obligations, provenance, metadata)
    critical = [row['requirementId'] for row in rows if row['risk'] == 'P0' and row['status'] != 'PROVEN']
    return {
        'schemaVersion': 1, 'provenance': provenance,
        'scope': 'All registered requirements classified; only capture/refund arithmetic and caller preconditions, three authorization predicates, four recovery-time contracts, the interval overlap predicate, the music numeric wire range, the deposit policy, the Domo cancellation refund, the cart subtotal, payment authorization and void, the artist tip platform fee and the marketplace agreement processing fee, payment split, commission due and frozen amounts, the classified slot accounting, the negotiation counter-offer rounds, the offer amount admission, the agreement completion and cancellation rules, the negotiation turn rules and the other function contracts in the inventory of this runner, listed in formal/system/function-contracts.md, can be discharged by this runner. A requirement is PROVEN only when it is a registered function contract whose complete declared obligation set is PROVEN; every broader requirement stays UNPROVEN. This is not an exhaustive inventory of all behaviors or derived obligations.',
        'requirements': rows, 'obligations': obligations,
        'metrics': {'requirements': count_status(rows),
                    'requirementsWithDeclaredAmbiguityEntries': sum(bool(row['ambiguities']) for row in rows),
                    'obligationsByCategory': {category: count_status([o for o in obligations if o['category'] == category])
                                              for category in sorted({o['category'] for o in obligations})}},
        'release': {'decision': 'BLOCKED', 'executionAllowed': False,
                    'criticalUnprovenRequirements': critical, 'acceptedRisks': [],
                    'reason': 'Mandatory implementation/refinement evidence is missing. No authenticated owner risk acceptance or release-artifact correspondence is established.',
                    'enforcementBoundary': 'The --require-release command refuses release. Existing Hetzner planner remains executionAllowed=false; no guarded production executor exists here.'}}


def discharge_function_contracts(requirements, rows, obligations, provenance, metadata=None):
    """Promote a function-contract requirement only from its complete proven obligation set."""
    declared = {req['id']: req['proofDischarge'] for req in requirements if 'proofDischarge' in req}
    if set(declared) != set(FUNCTION_CONTRACTS):
        raise ValueError('Function contract inventory differs from the requirement register')
    by_id = {o['id']: o for o in obligations}
    bound = {'source-derived-SMT': {ARITHMETIC_SOURCE}}
    for name, suite in SUITES.items():
        contract = metadata_json(suite['contract'], provenance, metadata)
        bound['source-derived-' + name + '-SMT'] = set(contract['reviewedSources'])
    for req in requirements:
        expected = FUNCTION_CONTRACTS.get(req['id'])
        if expected is None:
            continue
        discharge = req['proofDischarge']
        if (not isinstance(discharge, dict) or discharge.get('obligations') != list(expected)
                or not isinstance(discharge.get('boundary'), str) or not discharge['boundary'].strip()):
            raise ValueError('Function contract declaration mismatch: ' + req['id'])
        proofs = [by_id[identity] for identity in expected]
        sources = set().union(*(bound.get(proof['category'], set()) for proof in proofs))
        # The mapped boundary may not name a file that no proof suite reads and pins.
        if not req['implementation'] or not set(req['implementation']) <= sources:
            raise ValueError('Function contract boundary exceeds proof-bound sources: ' + req['id'])
        statuses = {proof['status'] for proof in proofs}
        status = ('REFUTED' if 'REFUTED' in statuses else
                  'PROVEN' if statuses == {'PROVEN'} else 'UNPROVEN')
        row = next(r for r in rows if r['requirementId'] == req['id'])
        assumptions = sorted({a for proof in proofs for a in proof.get('assumptions', [])})
        row.update(status=status, functionContract={
            'boundary': discharge['boundary'], 'dischargedBy': list(expected),
            'assumptions': assumptions,
            'limitations': 'Contract of the named pure function or guard expression only, conditional on the trusted source translation. Callers, dispatch, persistence, concurrency and the parent requirements are not covered.'})
        for category, mapping in (
            ('implementation', 'The named function is the whole mapped boundary; its translated definition satisfies the contract for every input in the declared domain.'),
            ('refinement', 'Stateless function: no initialization or step exists and the result is the only observation, so the proven input/output contract is the refinement relation.')):
            by_id[req['id'] + ':' + category].update(
                status=status, mapping=mapping, artifact=None,
                method='Discharged by the complete source-derived obligation set: ' + ', '.join(expected),
                assumptions=assumptions,
                limitations='Conditional on the trusted restricted source translator and solver; no compiler, caller or whole-program claim.')
        row['obligations'].extend(expected)


def render(report):
    lines = ['# Exact-candidate verification report', '',
             f"Revision: `{report['provenance']['revision']}`. Source digest: `{report['provenance']['digest']}`.",
             f"Dirty checkout: `{report['provenance']['worktreeDirty']}`. Decision: **{report['release']['decision']}**.",
             '', report['scope'], '', '## Separate assurance metrics', '',
             '| Category | PROVEN | REFUTED | UNPROVEN | NOT_APPLICABLE |', '|---|---:|---:|---:|---:|']
    for category, counts in {'requirements': report['metrics']['requirements'], **report['metrics']['obligationsByCategory']}.items():
        lines.append('| ' + category + ' | ' + ' | '.join(str(counts[s]) for s in STATUSES) + ' |')
    lines += ['', '## Requirement traceability', '',
              'Exact source files, interfaces, authority, assumptions, artifacts and obligation details are in `report.json` and `sources.json`.', '',
              '| Requirement | Risk | Status | Open implementation / refinement |', '|---|---|---|---|']
    open_status = {o['id']: o['status'] for o in report['obligations']
                   if o['category'] in ('implementation', 'refinement')}
    for row in report['requirements']:
        pair = [open_status[row['requirementId'] + ':' + c] for c in ('implementation', 'refinement')]
        summary = 'Both ' + pair[0] if pair[0] == pair[1] else ' / '.join(pair)
        lines.append(f"| {row['requirementId']} | {row['risk']} | {row['status']} | {summary} |")
    lines += ['', '## Release decision', '', report['release']['reason'], '',
              ('Requirement enumeration is unavailable; no proof or risk acceptance is admitted.'
               if report['metrics'].get('requirementInventoryAvailable') is False else
               'No critical UNPROVEN obligation is accepted. The JSON enumerates every critical blocker.'), '',
              'SMT files are replayable solver inputs, not independently checked proof certificates. The solver and source translation remain trusted.', '',
              'See `formal/system/assurance-report.md` for architecture, TCB, counterexamples, CI, limitations and continuation steps.', '']
    return '\n'.join(lines)


def replay_smt(directory, artifacts, expectations, complete=True):
    identities = [a['id'] for a in artifacts]
    if (len(identities) != len(set(identities)) or not set(identities) <= set(expectations)
            or (complete and set(identities) != set(expectations))):
        raise ValueError('Incomplete SMT input inventory')
    replay = []
    for artifact in artifacts:
        expected = expectations[artifact['id']]
        if artifact['expected'] != expected:
            raise ValueError('SMT obligation expectation mismatch: ' + artifact['id'])
        if artifact['file'] != artifact['id'] + '.smt2':
            raise ValueError('SMT obligation file mismatch')
        path = directory/artifact['file']
        if path.is_symlink():
            raise ValueError('SMT artifact must be retained directly, not a symlink')
        content = path.read_bytes()
        if sha(content) != artifact['sha256']:
            raise ValueError('SMT input digest mismatch')
        result, model, reason = solve(content)
        replay.append({'id': artifact['id'], 'expected': expected, 'result': result,
                       'model': model, 'reasonUnknown': reason})
    return replay


def solve(content):
    """(result, model, reason unknown) of one retained solver input, decided here by Z3."""
    import z3
    solver = z3.Solver()
    solver.set(timeout=30_000)
    solver.from_string(content.decode())
    result = solver.check()
    return (str(result), str(solver.model()) if result == z3.sat else None,
            solver.reason_unknown() if result == z3.unknown else None)


def validate_arithmetic_source(receipt, provenance):
    source = ARITHMETIC_SOURCE
    expected = provenance.get('files', {}).get(source)
    if not expected or receipt.get('source') != source or receipt.get('sha256') != expected:
        raise ValueError('Arithmetic receipt source differs from initial fingerprint')


def replay_arithmetic(directory, artifacts):
    replay = replay_smt(directory, artifacts, ARITHMETIC_EXPECTATIONS)
    if any(row['result'] != row['expected'] for row in replay):
        raise ValueError('SMT replay failed or unknown')
    return replay


def admit_receipt(name, directory, receipt, provenance, exit_code, metadata=None):
    """Replay every obligation/control before admitting any producer proof label."""
    suite = SUITES[name]
    source = receipt['provenance']
    if (source['revision'] != provenance['revision']
            or source['worktreeDirty'] is not provenance['worktreeDirty']):
        raise ValueError('Receipt revision or dirty-state mismatch')
    contract = metadata_json(suite['contract'], provenance, metadata)
    files = source['files']
    if source.get('digest') != sha(json.dumps(files, sort_keys=True).encode()):
        raise ValueError('Receipt source digest mismatch')
    required = set(contract['reviewedSources']) | {
        suite['contract'], suite['script'], 'formal/system/requirements.json'}
    if (not required <= set(files)
            or any(provenance['files'].get(path) != digest
                   for path, digest in contract['reviewedSources'].items())
            or any(path not in provenance['files'] or provenance['files'][path] != digest
                   for path, digest in files.items())):
        raise ValueError('Receipt source fingerprint mismatch')
    if set(suite['claims']) != {row['id'] for row in contract['obligations']}:
        raise ValueError('Contract obligation inventory mismatch')

    def rows_for(field, identities):
        rows = receipt.get(field, [])
        if len(rows) != len(identities) or {row['id'] for row in rows} != set(identities):
            raise ValueError('Receipt obligation inventory mismatch: ' + field)
        for row in rows:
            if row['status'] not in STATUSES or row.get('artifact') != row['id'] + '.smt2':
                raise ValueError('Receipt obligation status or artifact mismatch')
        return rows

    claims = rows_for('obligations', suite['claims'])
    lemmas = rows_for('supportingLemmas', suite['lemmas'])
    replay = replay_smt(directory, receipt['artifacts'], suite['expectations'])
    (directory.parent/(name + '-replay.json')).write_text(json.dumps(replay, indent=2) + '\n')
    results = {row['id']: row['result'] for row in replay}
    replay_passed = all(row['result'] == row['expected'] for row in replay)
    passed = (exit_code == 0 and receipt.get('executionPassed') is True
              and receipt.get('error') is None and replay_passed
              and all(row['status'] == 'PROVEN' for row in claims + lemmas))
    # Report status is derived from fresh replay. Producer text cannot create
    # PROVEN or REFUTED evidence without a corresponding checked formula.
    def classified(rows):
        return [{**row, 'status': 'REFUTED' if results[row['id']] == 'sat'
                 else 'PROVEN' if passed else 'UNPROVEN'} for row in rows]
    return {**receipt, 'executionPassed': bool(passed), 'replayPassed': replay_passed,
            'obligations': classified(claims), 'supportingLemmas': classified(lemmas),
            'error': receipt.get('error') or (None if passed else 'Producer or consumer replay failed')}


def finish_report(out, report, started, ok, reason, require_release, receipts=None):
    receipts = receipts or {}
    report.update({'startedAt': started, 'finishedAt': datetime.now(timezone.utc).isoformat(),
                   'execution': {'passed': ok, 'reason': reason, 'python': sys.version},
                   'supportingAlgebraLemmas': receipts.get('authorization', {}).get('supportingLemmas', []),
                   'evidenceHashes': {p.relative_to(out).as_posix(): sha(p.read_bytes())
                                      for p in sorted(out.rglob('*')) if p.is_file()}})
    (out/'report.json').write_text(json.dumps(report, indent=2) + '\n')
    (out/'report.md').write_text(render(report))
    print(json.dumps({'output': str(out), 'executionPassed': ok, 'release': report['release']['decision'],
                      'metrics': report['metrics']}))
    return 1 if not ok else (2 if require_release and report['release']['decision'] != 'READY' else 0)


def unavailable_inventory_report(provenance, reason):
    return {'schemaVersion': 1, 'provenance': provenance,
            'scope': 'UNPROVEN: requirement inventory unavailable; counts and obligations cannot be enumerated.',
            'requirements': [], 'obligations': [],
            'metrics': {'requirementInventoryAvailable': False,
                        'requirements': {status: None for status in STATUSES},
                        'obligationsByCategory': {}},
            'release': {'decision': 'BLOCKED', 'executionAllowed': False,
                        'criticalUnprovenRequirements': None, 'acceptedRisks': [],
                        'reason': reason}}


def run(out, require_release):
    out = out.resolve()
    if out.is_relative_to(ROOT.resolve()):
        raise ValueError('Output directory must be outside the source checkout')
    out.mkdir()  # Exclusive output; a previous run can never supply missing evidence.
    started = datetime.now(timezone.utc).isoformat()
    requirements = None
    try:
        metadata = capture_metadata()
        requirements = json.loads(metadata['formal/system/requirements.json'])['requirements']
        before = fingerprint(requirements, metadata)
    except Exception as error:
        reason = 'Source fingerprint unavailable: ' + str(error)
        before = {'revision': None, 'digest': None, 'worktreeDirty': None,
                  'files': {}, 'available': False, 'error': reason}
        (out/'sources.json').write_text(json.dumps(before, indent=2) + '\n')
        if requirements is None:
            report = unavailable_inventory_report(before, reason)
        else:
            try:
                report = build_report(requirements, before, False, reason, metadata=metadata)
            except Exception as inventory_error:
                reason += '; requirement inventory cannot be enumerated: ' + str(inventory_error)
                report = unavailable_inventory_report(before, reason)
        return finish_report(out, report, started, False, reason, require_release)
    (out/'sources.json').write_text(json.dumps(before, indent=2) + '\n')

    def sources_unchanged():
        try:
            return fingerprint(requirements) == before
        except Exception:
            return False

    ok, reason = False, 'Verification not completed'
    try:
        commands = ([sys.executable, 'scripts/verify-payment-arithmetic.py', '--output', str(out/'arithmetic')],
                    [sys.executable, 'scripts/test-payment-arithmetic-verifier.py'])
        for i, command in enumerate(commands):
            with (out/f'execution-{i}.log').open('x') as log:
                result = subprocess.run(command, cwd=ROOT, stdout=log, stderr=subprocess.STDOUT, timeout=180)
            if result.returncode != 0:
                raise ValueError(f'Command {i} failed; see execution-{i}.log')
        # Reparse serialized formulas in a fresh solver. This catches serialization
        # drift but does not remove the same solver or translator from the TCB.
        arithmetic = json.loads((out/'arithmetic/result.json').read_text())
        validate_arithmetic_source(arithmetic, before)
        if arithmetic.get('executionPassed') is not True or arithmetic.get('error') is not None:
            raise ValueError('Arithmetic producer did not report successful execution')
        replay = replay_arithmetic(out/'arithmetic', arithmetic['artifacts'])
        (out/'replay.json').write_text(json.dumps(replay, indent=2) + '\n')
        if fingerprint(requirements) != before:
            raise ValueError('Sources changed during verification')
        ok, reason = True, 'Fresh solver execution, controls and all expected serialized SMT problems replayed successfully'
    except Exception as error:  # Preserve failed/inconclusive execution; never promote it.
        reason = str(error)
    refuted = []
    arithmetic_path = out/'arithmetic/result.json'
    if not ok and arithmetic_path.is_file() and sources_unchanged():
        try:
            failed = json.loads(arithmetic_path.read_text())
            validate_arithmetic_source(failed, before)
            replay = replay_smt(out/'arithmetic', failed.get('artifacts', []),
                                ARITHMETIC_EXPECTATIONS, complete=False)
            (out/'arithmetic-counterexample-replay.json').write_text(json.dumps(replay, indent=2) + '\n')
            refuted = [row['id'] for row in replay
                       if row['expected'] == 'unsat' and row['result'] == 'sat']
        except Exception as error:
            reason += '; arithmetic counterexample replay incomplete: ' + str(error)
    receipts, runs = {}, []

    def execute(item):
        """Exit code of one producer, or the exception that stopped it."""
        name, suite = item
        try:
            command = [sys.executable, suite['script'], '--output', str(out/name)]
            with (out/(name + '-execution.log')).open('x') as log:
                return subprocess.run(command, cwd=ROOT, stdout=log, stderr=subprocess.STDOUT,
                                      timeout=180).returncode
        except Exception as error:
            return error

    # The producers are separate processes that write only below their own directory, so
    # they run side by side. Each receipt is then admitted and replayed here, in table order.
    with ThreadPoolExecutor(max_workers=min(8, os.cpu_count() or 1)) as pool:
        codes = dict(zip(SUITES, pool.map(execute, SUITES.items())))
    for name, suite in SUITES.items():
        passed = False
        try:
            if isinstance(codes[name], Exception):
                raise codes[name]
            receipt = json.loads((out/name/'result.json').read_text())
            receipt = admit_receipt(name, out/name, receipt, before, codes[name], metadata)
            passed = receipt['executionPassed']
            receipts[name] = receipt
            if not passed:
                reason += '; ' + name + ' failed: ' + str(receipt.get('error'))
        except Exception as error:
            reason += '; ' + name + ' incomplete: ' + str(error)
        runs.append(passed)
    if not sources_unchanged():
        ok, receipts, refuted = False, {}, []
        reason = 'Sources changed or became unreadable during verification; all claims stale'
    report = build_report(requirements, before, ok, reason, refuted, metadata=metadata, **receipts)
    ok = ok and all(runs)
    return finish_report(out, report, started, ok, reason, require_release, receipts)


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', required=True, type=Path)
    parser.add_argument('--require-release', action='store_true', help='Exit 2 unless release is READY')
    options = parser.parse_args()
    sys.exit(run(options.output.resolve(), options.require_release))
