# Proven function contracts

Authority: AUTHORITY-103 (owner request of 2026-12-22 to choose the easiest
specifications to prove and prove them). `SYS-VERIFY-002` owns the reporting rule.

## What this adds

Until this change the assurance report could prove solver obligations but never a
requirement: every registered requirement spans handlers, storage and clients, and
no proof covers that much. The twenty-two requirements below are different in kind. Each
is the contract of one pure function or guard expression, and the source-derived
solver obligations that already ran on every change cover that contract
completely, for every input in the declared domain.

| Requirement | Function or expression | Obligations that discharge it | Parent (stays UNPROVEN) |
|---|---|---|---|
| AUTH-PREDICATE-STRICT-ADMIN-001 | `TDF.Auth.hasStrictAdminAccess` | `strict-admin` | AUTH-ARTIST-INVITE-001 |
| AUTH-PREDICATE-MODULE-ACCESS-001 | `TDF.Auth.hasModuleAccess` | `module-access` | AUTH-REGISTRY-001 |
| AUTH-PREDICATE-INGESTION-GUARD-001 | guard of `recordsIngestionServer.requireAdmin` | `ingestion-admission` | AUTH-REGISTRY-001 |
| PAY-ARITHMETIC-CAPTURE-001 | guards and count update of `TDF.Commerce.StateMachine.capture` | `safety`, `admission`, `caller-precondition` | SYS-MONEY-001 |
| PAY-ARITHMETIC-REFUND-001 | guards and count update of `TDF.Commerce.StateMachine.refund` | `safety`, `admission`, `caller-precondition` | SYS-MONEY-002 |
| ID-RECOVERY-WINDOW-ARITHMETIC-001 | `TDF.ServerAuth.recoveryWindowValid`, the issuance expiry expression and the `auth_recovery_time_window` CHECK text | `window-equivalence`, `schema-correspondence`, `issuance-admission`, `issuance-exact` | ID-SESSION-003 |
| SCHOOL-SLOT-OVERLAP-PREDICATE-001 | `TDF.Trials.SlotSuggestions.overlaps` | `overlap-equivalence`, `overlap-symmetry` | SCHOOL-SLOT-SUGGESTION-001 |
| PAY-MUSIC-NUMERIC-WIRE-001 | guard of `TDF.MusicRelease.Money.musicMinorUnitsJSON` and the BETWEEN condition of `public.music_minor_units_json` | `numeric-exact`, `sql-agreement` | PAY-MUSIC-MONEY-WIRE-001 |
| PAY-DEPOSIT-POLICY-FUNCTION-001 | `TDF.Commerce.DepositPolicy.validateDepositPolicy`, `applyDepositPolicy` | `policy-validation`, `deposit-admission`, `deposit-bounds` | PAY-DEPOSIT-POLICY-001 |
| PAY-DOMO-CANCEL-REFUND-FUNCTION-001 | `TDF.Commerce.DomoCancellation.validateDomoCancellationPolicy`, `depositRetainedBasisPoints`, `domoCancellationRefund` | `policy-validation`, `retention-rate`, `refund-exact`, `refund-within-collected`, `balance-refunded` | PAY-DOMO-CANCEL-001 |
| PAY-CART-SUBTOTAL-FUNCTION-001 | `TDF.Commerce.Money.checkedCartSubtotal`, `narrowCartAmount` | `subtotal-admission`, `subtotal-exact`, `narrow-exact` | PAY-CHECKOUT-001 |
| PAY-AUTHORIZATION-VOID-FUNCTION-001 | guards of `TDF.Commerce.StateMachine.transitionPayment`; `authorize`, `voidAuthorization` | `lifecycle-validation`, `authorize-contract`, `void-admission`, `void-release` | SYS-MONEY-001 |
| PAY-TIP-PLATFORM-FEE-FUNCTION-001 | `TDF.Commerce.ArtistTip.artistTipPlatformFeeBps`, `artistTipPlatformFeeCents` | `fee-exact`, `fee-bounds` | PAY-TIP-001 |
| MKT-AGREEMENT-PROCESSING-FEE-FUNCTION-001 | `TDF.Directory.Policy.agreementProcessingFee` | `fee-admission`, `fee-exact`, `fee-bounds` | MKT-AGREEMENT-PAYMENT-001 |
| MKT-AGREEMENT-PAYMENT-SPLIT-FUNCTION-001 | `TDF.Directory.Policy.agreementPaymentSplit` | `split-admission`, `split-parts`, `split-provider-bears-fee`, `split-platform-bears-fee` | MKT-AGREEMENT-PAYMENT-001 |
| MKT-AGREEMENT-COMMISSION-DUE-FUNCTION-001 | `TDF.Directory.Policy.agreementCommissionDue` | `due-on-deposit`, `due-on-balance`, `due-bounds`, `due-total` | MKT-AGREEMENT-PAYMENT-001 |
| MKT-AGREEMENT-AMOUNTS-FUNCTION-001 | `TDF.Directory.Policy.agreementAmounts` | `amounts-admission`, `amounts-commission`, `amounts-deposit`, `amounts-bounds` | MKT-AGREEMENT-001 |
| MKT-CLASSIFIED-SLOTS-FUNCTION-001 | `TDF.Directory.Policy.slotsAfterAccept`, `slotsAfterRelease` | `accept-admission`, `accept-consumes-one`, `release-returns-one`, `accept-then-release` | MKT-DEMAND-OFFER-001 |
| MKT-NEGOTIATION-ROUNDS-FUNCTION-001 | `TDF.Directory.Policy.maxNegotiationRounds`, `counterRoundAllowed` | `round-limit`, `counter-rounds`, `acceptance-fits` | MKT-DEMAND-OFFER-001 |
| MKT-OFFER-AMOUNT-FUNCTION-001 | `TDF.Directory.Policy.offerAmountAcceptable` | `fixed-exact`, `negotiable-non-negative`, `accepted-amount-bounds` | MKT-DEMAND-OFFER-001 |
| MKT-AGREEMENT-COMPLETION-FUNCTION-001 | `TDF.Directory.Policy.agreementCompletionTarget`, `agreementParticipantCancelAllowed` | `completion-waits-for-balance`, `completion-completes-otherwise`, `cancel-rule` | MKT-AGREEMENT-PAYMENT-001 |
| MKT-NEGOTIATION-TURN-FUNCTION-001 | `TDF.Directory.Policy.counterAllowedFor`, `acceptAllowedFor` | `accept-turn`, `counter-turn`, `one-side-at-a-time`, `last-mover-waits`, `closed-offers-refuse` | MKT-DEMAND-OFFER-001 |

For the first six, the exact formulas, input domains, translations and controls
are unchanged and remain in [auth-predicates.md](auth-predicates.md),
[payment-arithmetic.md](payment-arithmetic.md) and
[recovery-expiry-arithmetic.md](recovery-expiry-arithmetic.md). The last two have
their own suites, described below. No axiom, application behavior or business rule
is introduced: each contract restates a rule its parent requirement already carries.

## Interval overlap — SCHOOL-SLOT-OVERLAP-PREDICATE-001

Contract [interval-overlap.json](interval-overlap.json), producer
`scripts/verify-interval-overlap.py`. The single defining expression of `overlaps`
is read from the pinned `SlotSuggestions.hs` and lowered clause by clause; only a
conjunction of comparisons between `ivStart`/`ivEnd` of the two arguments is
accepted, and the `Interval` record must have exactly those two `UTCTime` fields.
Instants are mathematical integers, with no bound.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| overlap-equivalence | start a < end a and start b < end b imply: overlaps a b iff exists t with start a <= t < end a and start b <= t < end b |
| overlap-symmetry | overlaps a b = overlaps b a |

Witnesses: an overlapping pair and a touching, non-overlapping pair. Controls
(source mutations that must give a counterexample): weak comparisons, and only the
first conjunct. An empty interval is outside the equivalence; the search never
builds one from valid input, but that is a property of the callers and is not
claimed here. The older `scripts/verify-lesson-slot-suggestions.py` keeps its
bounded optimality check and its reading of the PostgreSQL constraint; neither is
part of this contract.

## Music numeric wire range — PAY-MUSIC-NUMERIC-WIRE-001

Contract [music-numeric-wire.json](music-numeric-wire.json), producer
`scripts/verify-music-numeric-wire.py`. The encoder must have exactly two branches
(`Number (fromIntegral amount)` under a guard, decimal text otherwise). The guard is
read from the pinned `Money.hs` and lowered as signed 64-bit comparisons with
`maxNumericMinor` and its `negate`; the BETWEEN bounds are read from the pinned SQL
function, which must be the only statement of its file.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| numeric-exact | guard(amount) implies toInt64(toBinary64(amount)) = amount |
| sql-agreement | guard(amount) iff low <= amount <= high of the SQL function |

Witnesses: both bounds are numeric and exact; some amount takes the text branch and
is not exact. Controls: bound 2^53 + 1, missing lower guard, different database
bound. The contract says which amounts take the number branch and that binary64
holds them; it says nothing about how Aeson or `to_jsonb` print the number, the
decoder, or what a client does with it.

## Expression translator

The five contracts below read whole function bodies, not one comparison. They share
`scripts/lib/haskell_expr.py`, which accepts only integer and Boolean expressions:
literals, names, `+ - *`, `div` by a positive literal, comparisons,
`&&`, `||`, `if`, `max`, `min`, `not`, `toInteger`, `(maxBound :: Int)` style bounds
and functions the suite supplies.
Every value carries its Haskell type. `Int` and `Int64` results wrap at 64 bits,
`Integer` is exact, and operands of different types are refused, as the compiler
would refuse them. A number literal beside a fixed-width operand must fit in 64 bits.
A suite that supplies `fromInteger` chooses its result type; that choice is only an
assumption, so the result is refused wherever no operand of a declared type or the
function's signature confirms it (under `toInteger`, or in a comparison of two such
results), because the compiler would default it to `Integer` there and not wrap.
Guards must end in one `otherwise`; a second clause, a block
comment, an unknown name or any other construct stops the suite. The record and
constructor declarations are matched whole, so an added field or constructor also
stops it.

Two kinds of value that are not numbers are accepted, for `==`, `/=` and pattern
matching only. A data type whose constructors take no fields is read from its
declaration; a value of it is the position of its constructor. A `Maybe` of a number
or of such a constructor is a presence flag with a payload, built by `Just` and
`Nothing`. A function written as several clauses is read with `function`: each
pattern is `_`, a variable, a constructor, `Nothing` or `(Just variable)`, the first
clause that matches decides, as in Haskell, and the clauses with their guards must
cover every case of the declared domain, which the solver checks before anything is
claimed. A literal pattern, a nested pattern, a `where` block, a `Maybe` result, an
ordering comparison of such values or a clause placed after another definition is
refused. Membership in a written-out, non-empty list (``x `elem` [a, b]``) is the
disjunction of the equalities; a list given by name, an empty list or any other use
of a list is refused. Text and records with fields are still outside the translator.
`scripts/test-function-suites.py` checks the translator on concrete values
(wrap at both ends, rounding, precedence, bounds) and on the refused expressions.
The translator is trusted: nothing proves it agrees with GHC.

## Deposit policy — PAY-DEPOSIT-POLICY-FUNCTION-001

Contract [deposit-policy-function.json](deposit-policy-function.json), producer
`scripts/verify-deposit-policy.py`. All four inputs range over the whole signed
64-bit domain; the policy is not assumed valid.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| policy-validation | accepted iff minimum >= 0 and 0 <= share <= 10000 |
| deposit-admission | with raised = max(1, minimum, computed): full payment iff total <= 0 or raised >= total or raised * 10000 > total * share; otherwise deposit = raised |
| deposit-bounds | a returned deposit d has 1 <= d < total, d >= minimum, d >= computed and d * 10000 <= total * share |

Products are over the mathematical integers, as the source converts with
`toInteger` first. Witnesses: a deposit raised to the minimum; a full payment forced
by the share alone. Controls: floor 0 in place of 1, a deposit equal to the total,
an inclusive share comparison, a validator that rejects a zero minimum. The first
guard (`totalMinor <= 0`) is implied by the second, since raised is at least 1;
removing it changes nothing, which the tests note. The contract does not cover how
callers compute the deposit and total or where the policy row comes from.

## Domo cancellation refund — PAY-DOMO-CANCEL-REFUND-FUNCTION-001

Contract [domo-cancellation-refund-function.json](domo-cancellation-refund-function.json),
producer `scripts/verify-domo-cancellation-refund.py`. Lead days, thresholds, rate
and both amounts range over the whole signed 64-bit domain. Negative collected
amounts count as zero, as in the source.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| policy-validation | accepted iff partial >= 0 and full > partial and 0 <= bps <= 10000 |
| retention-rate | rate = 10000 if in progress; else 0 if lead >= full; else bps if lead >= partial; else 10000 (any policy) |
| refund-exact | TDF: d + b. Customer: d - floor((d * rate + 5000) / 10000) + (b if the policy refunds the balance) |
| refund-within-collected | 0 <= refund <= d + b |
| balance-refunded | customer cancellation under a balance-refunding policy refunds at least b |

The last three assume an accepted policy and d + b at most the Int64 maximum. The
second assumption is real: when TDF cancels, the source adds two `Int64` values, and
a retained witness shows a larger total wraps to a negative refund. No stored amount
is near that size, and the customer branch has no such limit before its final
conversion. Controls: rounding down, an exclusive full-refund threshold, a negative
deposit kept, the balance withheld, a validator that admits 10001. This replaces
nothing: `formal/payments/domo_cancellation_refund.py` still checks the same
arithmetic on a hand-written model. `leadDaysBefore`, `assessDomoCancellation`, the
cancellation transaction and the refund request are outside the contract.

## Marketplace cart subtotal — PAY-CART-SUBTOTAL-FUNCTION-001

Contract [cart-amount-function.json](cart-amount-function.json), producer
`scripts/verify-cart-amount.py`. Quantity and unit price range over the whole signed
64-bit domain. The producer also requires the module's two imports to be unchanged.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| subtotal-admission | accepted iff quantity > 0 and unit >= 0 and quantity * unit <= maxInt |
| subtotal-exact | accepted implies subtotal = quantity * unit and subtotal >= 0 |
| narrow-exact | for exact >= minInt: accepted iff exact <= maxInt, and then value = exact |

Products are over the mathematical integers. Witnesses: an accepted subtotal above
2^62; a rejected overflow. Controls: zero quantity admitted, zero price rejected,
the maximum itself rejected, the product computed in `Int` before widening.
`narrowCartAmount` has no lower check: a retained witness shows an amount below the
Int minimum is returned wrapped. The function is not exported and both callers pass
non-negative amounts, so `narrow-exact` assumes exact >= minInt. The list functions
`checkedCheckoutSubtotals` and `checkedCartTotal` are outside the contract; a solver
check over lists of bounded length would not be a proof.

## Payment authorization and void — PAY-AUTHORIZATION-VOID-FUNCTION-001

Contract [payment-authorization-function.json](payment-authorization-function.json),
producer `scripts/verify-payment-authorization.py`. It completes the reference
payment lifecycle next to the capture and refund contracts above, which keep their
own suite. All five amounts range over the whole signed 64-bit domain.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| lifecycle-validation | dispatch reached iff total > 0, 0 <= authorized <= total, 0 <= captured <= total, 0 <= refunded <= captured |
| authorize-contract | accepted iff 0 < amount <= total; then authorized' = amount and state' = Authorized (any lifecycle) |
| void-admission | validated lifecycle: accepted iff amount > 0 and amount = authorized - captured |
| void-release | validated lifecycle, accepted: authorized' = captured, authorized - authorized' = amount, state' = Voided if captured = 0 else Captured |

"Validated" is not an assumption written by hand: it is the conjunction of the
`transitionPayment` guards as read from the source, and `lifecycle-validation` ties
it to the stated meaning. The producer also checks that `authorize`,
`voidAuthorization` and `applyPaymentEvent` are not exported and have no other call
site, so no caller can skip the guards. A retained witness shows why they matter:
without them the 64-bit subtraction `authorized - captured` can wrap and admit a
void. Controls: authorization only below the amount, partial void, authorization
kept after a void, void always ending voided, a validator that admits an authorized
amount above the total.

The contract does not say from which states an authorization or void is allowed;
that is the dispatch table in `applyPaymentEvent`. And `StateMachine.hs` is a
reference helper: production payment rows are changed by `CheckoutStore` and
`PaymentRuntimeStore`, which this proof does not touch.

## Artist tip platform fee — PAY-TIP-PLATFORM-FEE-FUNCTION-001

Contract [artist-tip-fee-function.json](artist-tip-fee-function.json), producer
`scripts/verify-artist-tip-fee.py`. The rate constant and the fee expression are
both read from the source; the product is computed in 64-bit `Int`, as compiled.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| fee-exact | for 0 <= amount <= 9223372036854775: fee = floor(amount / 10) |
| fee-bounds | same amounts: 0 <= fee <= amount; amount >= 1 implies fee < amount; 10 * (amount - fee) >= 9 * amount |

The upper limit is the largest amount whose product with the rate fits `Int`; a
retained witness shows a larger amount gives a negative fee. Admitted tips are at
most 99,999,999 minor units, about ninety million times smaller. Witnesses: an
amount that rounds down and one that divides exactly. Controls: rate 1001, the whole
amount as fee, rounding up. The contract does not cover amount validation, the
PayPhone split, the stored row or the transfer.

## Marketplace agreement processing fee — MKT-AGREEMENT-PROCESSING-FEE-FUNCTION-001

Contract [agreement-processing-fee-function.json](agreement-processing-fee-function.json),
producer `scripts/verify-agreement-processing-fee.py`. The three rejecting guards and
the fee expression are read from the source. All three arguments range over every
signed 64-bit value; the product is computed in unbounded `Integer`, as written, so
this contract needs no upper limit on the amount.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| fee-admission | result is Nothing iff not (amount > 0 and 0 <= rate <= 10000 and fixed >= 0) |
| fee-exact | accepted inputs: for the whole number p with 10000 * (p - 1) < amount * rate <= 10000 * p, fee = min(amount, p + fixed) |
| fee-bounds | accepted inputs: 0 <= fee <= amount |

The rounding is stated as the least whole number of minor units that covers the
proportional part, not as the source's `+ 9999` division. Witnesses: a fee rounded up,
a fixed part added, a fee capped at the amount, a zero fee, and the largest inputs.
Controls: a zero amount admitted, a rate of 10001 admitted, a fixed part of -1
admitted, rounding down, the fixed part dropped, the cap removed. The contract does
not cover the split of the charge, the commission, the stored fee rule or what the
processor really charges.

## Marketplace agreement payment split — MKT-AGREEMENT-PAYMENT-SPLIT-FUNCTION-001

Contract [agreement-payment-split-function.json](agreement-payment-split-function.json),
producer `scripts/verify-agreement-payment-split.py`. The rejecting guard, the three
local bindings, both payer alternatives and the three record fields are read from the
source; the producer also checks that the payer type has exactly two constructors and
the split record exactly three `Int64` fields. The fee, the commission due and the
amount range over every signed 64-bit value, with wrapping arithmetic.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| split-admission | result is Nothing iff not (amount > 0 and fee >= 0 and commission >= 0) |
| split-parts | accepted inputs: platform, processing, provider >= 0; platform + processing + provider = amount; processing = min(amount, fee); platform <= commission |
| split-provider-bears-fee | provider bears the fee: provider = max(0, amount - min(amount, fee) - commission) |
| split-platform-bears-fee | platform bears the fee: provider = max(0, amount - max(commission, min(amount, fee))) |

The last two state what the provider receives, not how the source computes the
platform part. Witnesses: three positive parts, a provider that pays the fee, a
platform that absorbs it, a fee above the commission, a fee that takes the whole
charge, and the largest inputs. Controls: a zero amount admitted, a negative
commission admitted, the fee not capped, the commission not capped, the provider
paid before the commission, the platform keeping its full commission while bearing
the fee, and the provider spared the fee it bears.

The function splits the fee and commission it is given. Whether those are right for
the charge is decided by `agreementProcessingFee`, `agreementCommissionDue` and the
callers, and the stored split and the payout are outside the contract.

## Marketplace agreement commission due — MKT-AGREEMENT-COMMISSION-DUE-FUNCTION-001

Contract [agreement-commission-due-function.json](agreement-commission-due-function.json),
producer `scripts/verify-agreement-commission-due.py`. Both alternatives of the payment
kind are read from the source, and the producer checks that the kind has exactly two
constructors. The deposit and the amount collected range over every signed 64-bit
value; the frozen commission is assumed not negative.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| due-on-deposit | due(deposit) = min(commission, max(0, deposit)) |
| due-on-balance | due(balance) = commission - min(commission, max(0, collected)) |
| due-bounds | 0 <= due <= commission on both charges |
| due-total | due(deposit) + due(balance with collected = due(deposit)) = commission |

A retained witness shows why the commission must not be negative: below zero the
balance subtraction wraps and a positive amount comes out. `agreementAmounts` never
freezes a negative commission. The other witnesses: a deposit that covers the
commission, one that does not, a shortfall carried to the balance, nothing left for
the balance, and the largest inputs. Controls: the deposit due not capped, a negative
deposit due, a balance due that ignores what was collected, a negative collected amount
raising the due, a balance due below zero, and a balance that assumes the nominal
deposit.

The total is proved for a deposit charge that collects exactly its due. When the
processor fee ate into it, the caller passes the smaller amount and the balance due
grows by the difference; whether the caller passes the right amount is outside the
contract.

## Marketplace agreement frozen amounts — MKT-AGREEMENT-AMOUNTS-FUNCTION-001

Contract [agreement-amounts-function.json](agreement-amounts-function.json), producer
`scripts/verify-agreement-amounts.py`. The three rejecting guards, the two local
bindings and the returned triple are read from the source. Both rates and the amount
range over every signed 64-bit value; the products are computed in unbounded
`Integer`, as written, so the contract needs no upper limit on the amount.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| amounts-admission | result is Nothing iff not (amount > 0 and both rates in 0..10000) |
| amounts-commission | accepted inputs: 10000 * commission <= amount * commission rate < 10000 * (commission + 1) |
| amounts-deposit | accepted inputs: 10000 * deposit - 5000 <= amount * deposit rate < 10000 * deposit + 5000 |
| amounts-bounds | accepted inputs: 0 <= commission <= amount; 0 <= deposit <= amount; balance >= 0; deposit + balance = amount |

Both roundings are stated as inequalities on the exact product, not as the source's
divisions. Witnesses: a commission rounded down, a deposit rounded up, one rounded
down, an exact half going up, an agreement with no deposit, and the largest inputs.
Controls: a zero amount admitted, a commission rate of 10001 admitted, a negative
deposit rate admitted, the commission rounded up, the deposit rounded down, and the
whole amount as balance. The contract
does not say which rates an agreement uses, and the stored row is outside it.

## Classified slot accounting — MKT-CLASSIFIED-SLOTS-FUNCTION-001

Contract [classified-slots-function.json](classified-slots-function.json), producer
`scripts/verify-classified-slots.py`. Both definitions are read from the source. The
remaining count given to `slotsAfterAccept` ranges over every signed 64-bit value.
The release claims assume what a classified can hold: a total of 1 to 100 slots and a
remaining count from 0 to the total.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accept-admission | accept is Nothing iff remaining < 1 |
| accept-consumes-one | otherwise accept + 1 = remaining and accept >= 0 |
| release-returns-one | held counts: release = remaining + 1 if remaining < total, else total; 0 <= release <= total |
| accept-then-release | held counts with remaining >= 1: release(total, accept(remaining)) = remaining |

A retained witness shows the limit of the release claims: at the largest `Int` the
increment wraps and the result is negative. The other witnesses: the last slot
accepted, no slot left, a release below the total and one capped at it. Controls:
acceptance with no slot, acceptance that consumes nothing or two, a release that is
not capped, one that returns nothing, and one that refills every slot. The contract
does not cover which offers may be accepted or withdrawn, the stored columns or
their locking.

## Negotiation counter-offer rounds — MKT-NEGOTIATION-ROUNDS-FUNCTION-001

Contract [negotiation-rounds-function.json](negotiation-rounds-function.json), producer
`scripts/verify-negotiation-rounds.py`. The round limit constant and the predicate are
both read from the source; the round number ranges over every signed 64-bit value.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| round-limit | maxNegotiationRounds = 10 |
| counter-rounds | counterRoundAllowed(n) iff 2 <= n <= 9 |
| acceptance-fits | counterRoundAllowed(n) implies n + 1 <= 10 |

This is the smallest contract here: it fixes the limit of ten rounds and that the
first round (the initial proposal) and the last (kept for the acceptance) never
hold a counter-offer. Witnesses: the first and last counter rounds, and the refused
initial and final rounds. Controls: a limit of eleven, a counter in the final round,
a counter as the first round, and no upper limit. The validity of a whole chain
(`negotiationRoundsValid`), who moves next and the stored rounds are outside it.

## Offer amount admission — MKT-OFFER-AMOUNT-FUNCTION-001

Contract [offer-amount-function.json](offer-amount-function.json), producer
`scripts/verify-offer-amount.py`. This is the first contract read through clause
matching: the three clauses of `offerAmountAcceptable` and the constructors of
`PriceMode` come from the source. The price mode ranges over its three constructors;
the reference and the offered amount are each absent or any signed 64-bit number.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| fixed-exact | mode = fixed implies: accepted iff reference present, offer present and offered = reference |
| negotiable-non-negative | mode /= fixed implies: accepted iff offer absent or offered >= 0 |
| accepted-amount-bounds | reference absent or >= 0, accepted and offer present imply offered >= 0 |

Witnesses: a fixed price accepting its exact amount and refusing another, a fixed
price without a reference refusing, a negotiable price accepting an amount below
the reference and an offer without an amount. One more witness marks the boundary of
the contract: with a fixed price and a negative reference the function accepts the
same negative offer, so the third claim needs its assumption about the reference.
The source does not rule a negative reference out by itself; the classified write
path and the `classified` constraints own that. Controls: a fixed price that needs
no reference, one that takes any amount, the suggested mode treated as fixed, zero
refused, an amount required, and a negative amount admitted. The currency comparison
made beside the call is outside this contract.

## Agreement completion and cancellation — MKT-AGREEMENT-COMPLETION-FUNCTION-001

Contract [agreement-completion-function.json](agreement-completion-function.json),
producer `scripts/verify-agreement-completion.py`. The guards of
`agreementCompletionTarget`, the body of `agreementParticipantCancelAllowed` and the
eight constructors of `AgreementStatus` come from the source. Both flags take both
truth values; the balance ranges over every signed 64-bit value.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| completion-waits-for-balance | settled on the platform and balance >= 1 imply target = balance due |
| completion-completes-otherwise | not (settled on the platform and balance >= 1) implies target = completed |
| cancel-rule | cancel allowed iff not settled on the platform or deposit not paid |

So a confirmed delivery has exactly two outcomes, and a balance of zero or below
counts as nothing owed. Witnesses: an owed balance on the platform, nothing owed,
an agreement off the platform, a cancellation before the deposit and one refused
after it. Controls: waiting off the platform, waiting on a zero balance, completing
with a balance owed, another target state, cancelling after the deposit and
refusing off the platform. How the flags and the balance are read from stored rows,
and who may ask, are outside this contract.

## Negotiation turn — MKT-NEGOTIATION-TURN-FUNCTION-001

Contract [negotiation-turn-function.json](negotiation-turn-function.json), producer
`scripts/verify-negotiation-turn.py`. The two clauses of `counterAllowedFor` and of
`acceptAllowedFor`, with their status lists, and the constructors of
`ApplicationStatus` and `NegotiationActor` come from the source. The status ranges
over its eleven constructors and the actor over its two.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accept-turn | accept(s, a) iff (a = author and s in {submitted, viewed, shortlisted, countered by applicant}) or (a = applicant and s = countered by author) |
| counter-turn | the same for counter(s, a) |
| one-side-at-a-time | never accept(s, author) and accept(s, applicant); never counter(s, author) and counter(s, applicant) |
| last-mover-waits | after the applicant's move the applicant may neither accept nor counter; after the author's counter the author may neither |
| closed-offers-refuse | s in {accepted, rejected, withdrawn, expired, conversation open, converted} implies neither accept nor counter |

The last three follow from the first two, but they are the rules the parent states
("only the participant who did not make the last move may accept"), so each is
checked on its own and has its own mutation control. Which state counts as whose
move is restated from the parent, not read from the source. Witnesses: the author
accepting and countering a first offer, the applicant accepting and countering an
author counter, and an accepted offer refusing both. Which participant a session
stands for and the round limit are outside this contract.

## Rule in the report

`scripts/verification-report.py` marks a requirement PROVEN only when all of the
following hold on the same run:

1. Its identifier is in the reporter's own `FUNCTION_CONTRACTS` inventory, and its
   `proofDischarge.obligations` in the register equal that inventory entry. A
   requirement that only declares a discharge, or an inventory entry the register
   lacks, stops report construction.
2. Every file in its `implementation` list is a source that the discharging proof
   suite reads and pins by hash. A contract cannot name a file no proof looked at.
3. Every listed obligation is PROVEN under the existing admission rules: fresh
   solver execution, witnesses, mutation controls and serialized replay.

Any REFUTED obligation makes the requirement REFUTED; anything else leaves it
UNPROVEN. Its implementation and refinement obligations take the same status. The
refinement obligation is meaningful only because these are stateless functions:
there is no initialization or step, and the returned value is the only observation.

## What PROVEN means here, and what it does not

PROVEN is conditional on the same trusted base as the underlying obligations: the
hand-written restricted source translator and its reviewed pins, Z3 (cross-checked
by CVC5 on every input, with Ethos-checked certificates for sixteen obligations of the first three suites; the fifty-four obligations of the newer suites have no independent certificate yet), Python, GHC and
PostgreSQL semantics for the recognized expressions. The translation itself has no
machine-checked proof.

It is a statement about the named function alone:

- The payment contracts cover admission and the stored cumulative count. They do
  not cover the resulting `paymentState`, the persistence adapter, or any provider
  handler; the adapter still has no discovered active caller.
- The authorization contracts do not show that any endpoint calls the predicate,
  that sessions are authentic or that grants are current.
- The recovery contract relates expressions. It does not show that the constraint
  is installed, that the transaction succeeds or that the clock is fresh.

The parent requirements and every other registered requirement remain UNPROVEN,
and the release decision remains BLOCKED.

## Reproduce

```sh
python scripts/verification-report.py --output /absolute/new-directory
python scripts/test-verification-report.py
python scripts/test-function-suites.py
```

`report.md` lists the twenty-two requirements as PROVEN with `Both PROVEN`; `report.json`
carries each one's `functionContract` (boundary, discharging obligations,
assumptions, limitations). The tests remove or alter a declaration, widen a
boundary, drop one obligation, fail a replay and refute an obligation, and require
that none of those leaves a requirement PROVEN.
