# Recovery time arithmetic — ID-SESSION-003

This checks four **conditional source-derived contracts** connecting the actual
Haskell time predicate and issuance addition to the migration's PostgreSQL time
constraint. Full ID-SESSION-003 implementation/refinement remains **UNPROVEN**.
No transaction, current clock, credential binding or HTTP property is promoted by
these arithmetic results. No application behavior or expiry policy is changed.

## Authority, source and formal contracts

[identity-lifecycle.md](identity-lifecycle.md#recovery-expiry--id-session-003)
requires a 900-second lifetime and half-open interval `[issued, expires)`. The
current requirement register identifies this as TDF policy, with bound metadata
and time sampled after lock waits. Supporting tests alone do not supply authority.
The source files are:

- `tdf-hq/src/TDF/ServerAuth.hs`: `recoveryWindowValid`, and the expiry expression
  passed to `PersistInt64` in `createPasswordResetToken`.
- `tdf-hq/sql/2026-10-04_auth_recovery_expiry.sql`: both `BIGINT NOT NULL` columns
  and `auth_recovery_time_window`.

For **every** signed-64-bit issued time `i`, stored expiry `e` and sampled current
second `n`, define exact mathematical policy:

```
P(i,e,n) = i >= 0 AND e = i + 900 AND i <= n < e
```

Let `H` be the translated Haskell predicate, `D` successful admission by only the
SQL time constraint on non-null values, and `E(i)` the actual wrapping Int64
issuance addition. Required obligations:

| ID | Formula |
|---|---|
| window-equivalence | H(i,e,n) iff P(i,e,n) |
| schema-correspondence | D(i,e) iff H(i,e,i) |
| issuance-admission | D(i,E(i)) iff 0 <= i <= maxInt64 - 900 |
| issuance-exact | D(i,E(i)) implies signed(E(i)) = exact(i + 900) |

The second contract proves agreement of the two **translated expressions** at the
issuance boundary; it is not a refinement theorem for the Haskell/database system.
Foreign keys, primary keys, table installation, other constraints and transaction
success can still refuse insertion. `D` never denotes successful whole insertion.
Issuance after `maxInt64-900` wraps in Haskell; its time constraint refuses it.
No exploitable current expiry defect is inferred from the intermediate wrap.

## Translation and arithmetic semantics

Inputs and ordinary comparisons use signed 64-bit bitvectors. Haskell's
`toInteger expires - toInteger issued` is represented by subtracting sign-extended
65-bit inputs; every such difference fits in signed 65 bits, so this is exact.
The policy's addition of 900 also fits in 65 bits. Issuance uses 64-bit addition,
matching the source rather than replacing it with mathematical addition.

SQL bigint subtraction may throw on overflow. Its encoding requires both the
translated CHECK and representability of the exact subtraction in signed64. An
error and a false CHECK both refuse admission; no SQL evaluation order or exact
error code is assumed. Only the recognized conjunction is supported; SQL OR,
functions, casts, nullable time columns and unsupported syntax fail closed.
`CHECK` permitting NULL cannot be ignored: the translator explicitly requires
both `NOT NULL` declarations. Runtime code/schema correspondence is still a
trusted assumption, not a proof that production installed this constraint.

Whole ServerAuth.hs, migration, policy document and Stack/Cabal manifests are
pinned in [recovery-expiry-arithmetic.json](recovery-expiry-arithmetic.json).
Source/hash changes require semantic review before updating those pins. The
recognizer consumes the complete pure predicate and identifies the issuance
expression; it does not prove the surrounding effectful function. The main
report also fingerprints every registered requirement source before and after
execution. No reduced input range or favorable epoch precondition is substituted
for the full three-input Int64 domain.

## Evidence, controls and reproduction

With `formal/system/requirements-verification.txt` installed:

```sh
python scripts/verify-recovery-expiry.py --output /absolute/new-recovery-evidence
python scripts/test-recovery-expiry-verifier.py
python scripts/verification-report.py --output /absolute/new-report --require-release
```

The standalone runner requires four UNSAT negated contracts, five SAT witnesses,
and five SAT source-mutation counterexamples. Witnesses include epoch zero, the
largest representable valid window, its last permitted second, and refusal of
the next (overflowing) issuance. Mutations admit deadline equality, ignore future
issuance, change validator/SQL lifetimes, or change the issuance increment. They
are synthetic regressions, not claims that main contains those defects.

All fourteen exact SMT-LIB inputs are replayed and retained with source hashes,
commit/dirty status, tool versions, results and SAT valuations. The output
directory must be new. Unknown, timeout, source drift, unsupported syntax or a
failed control never becomes PROVEN. A SAT negated contract is REFUTED within the
stated translation boundary. `z3 -smt2 FILE.smt2` reproduces each expected result;
these inputs and solver outputs are not independently checked proof certificates.
Same-solver replay is not an independent proof checker.

The assurance report keeps these four obligations in
`source-derived-recovery-SMT`, separate from arithmetic/authorization evidence
and complete requirement/refinement statuses. PR, main and weekly CI regenerate
all inputs and archive failures. `--require-release` remains blocked (exit2).

## Trusted computing base and remaining obligations

Trusted: restricted translation and reviewed bindings/imports, Python, Z3 4.13.3,
Git/SHA-256, OS/hardware; Haskell Int64/toInteger and PostgreSQL checked-bigint and
NOT NULL/CHECK semantics. No verified compiler, SQL evaluator or translation
certificate is claimed. Defined finite scalar inputs are assumed; process failure
and partial/bottom evaluation are outside these contracts.

Primary references: [PostgreSQL integer ranges and errors](https://www.postgresql.org/docs/17/datatype-numeric.html),
[CHECK and NOT NULL semantics](https://www.postgresql.org/docs/17/ddl-constraints.html),
and [Z3 bitvectors](https://microsoft.github.io/z3guide/docs/theories/Bitvectors/).
These justify the chosen semantics; they do not prove the application correct.

Still UNPROVEN here: after-lock sampling, clock synchronization/rollback, token
entropy/secrecy, single use, credential binding, atomic password/session effects,
rollback after failed issuance, migration drift, deployment fleet compatibility,
HTTP dispatch and external delivery. Existing bounded RecoveryExpiry models and
runtime tests remain separate evidence. Release is **BLOCKED**, with no accepted
unproven critical risk. The broader mission remains incomplete.

## Complementary database checks

`sh scripts/test-recovery-time-postgres.sh` creates and removes its own PostgreSQL
16.10 Docker container, pinned by manifest digest
`sha256:029660641a0cfc575b14f336ba448fb8a75fd595d42e1fa316b9fb4378742297`.
It executes the actual extracted time CHECK in a temporary table, with non-null bigint columns, over signed boundary pairs, generated wrapped
expiries and NULLs. Expected admission is computed independently with Python
integers. A separate overflowing subtraction must raise the PostgreSQL range
error. These are finite tests of trusted semantics, not full migration testing or
a proof of runtime correspondence. Existing recovery migration tests cover a
different boundary and remain required.

For an already provisioned disposable database, generate the same probes with
`python scripts/recovery-time-boundaries.py > /tmp/recovery-time-probes.sql`, then
run `psql -X -v ON_ERROR_STOP=1 -d DISPOSABLE_DB -f /tmp/recovery-time-probes.sql`.
The script uses only a temporary table inside a rolled-back transaction. The
existing required `postgres-foundation` CI job runs the Docker probes on every
configured PR, main and scheduled execution.

## Source review after main integration

Main `2781ddc2a3c9fd661684742550918d653afdc0cf` adds
`TDF.IndexDeclarationSpec` to the Cabal test-module list. The complete diff
changes no recovery function, time constraint, authority document or compiler
configuration. The Cabal pin was refreshed after reviewing that registration;
the integrated candidate requires fresh solver execution and evidence hashes.
This review does not establish the correctness of the newly merged index
migration or promote its separate full requirement to PROVEN.

## Verification-runner defect and correction

Hosted run `38673959518` on candidate `4ca89a07e828cc459cf40d16e58c9cc73877f99c`
passed the arithmetic job but failed the database probes before executing SQL.
Unix-socket readiness can observe the pinned image's temporary initialization
server; that server stops before the final PostgreSQL process starts. The runner
now waits for an authenticated `SELECT 1` on container-loopback TCP and executes
probes through that same endpoint. The pinned entrypoint starts its temporary
server with `listen_addresses=''`, so it cannot satisfy this readiness check.
A controlled bootstrap/final-server regression fixture rejects the prior socket
behavior. This repairs evidence collection, not an application correctness bug.
The failed hosted run remains part of the audit history; tests and proofs must
be regenerated for the corrected runner revision.

## Prepared integration source review, 2026-10-22

The local merge of `580a74560405112ae817748f4d9e796a8ba2a002` with prepared
retrieval parent `c063bb5d806f73c9b4e305d1ccef53a353db6f33` changes only the
Cabal manifest among the pinned recovery inputs. Its complete diff registers
`TDF.Courses.PublicMetadata` and `TDF.PublicUrl` in the executable and test suite,
and adds `RagIndexPrivacySpec`, `CoursePublicMetadataSpec` and
`MusicPublicationSpec` to test modules. Dependencies and compiler configuration
are unchanged. `ServerAuth.hs`, the recovery migration and the identity contract
remain byte-identical. The Cabal hash is refreshed after that review; recovery
claims, translation and negative controls remain unchanged and require fresh
execution. This preparation is not independent approval or protected admission.

## Music integration context review — 2026-10-23

Against protected main `030365aabfb46c14e2962e054cf3b22192cda1a8`, the Cabal
manifest adds only `TDF.MusicRelease.Money` to the executable and test
`other-modules` lists. Removing those two lines reproduces the protected file
byte for byte. Source paths, dependency versions, compiler options, CPP flags
and Stack/lock are unchanged. The new module imports Aeson, Int64, Text and
Text.Read and supplies no authorization or recovery binding. The complete
authorization, RoleEnum, ingestion, ServerAuth and expiry SQL source files remain
byte-identical to protected main. The contract records both manifest hashes and
this dependency review; its updated context pin still requires fresh solver,
serialized replay, mutation and independent certificate checks. No predicate,
assumption or full implementation/refinement status is strengthened by the pin.

## Financial integration context review — 2026-10-23

Relative to protected main `030365aabfb46c14e2962e054cf3b22192cda1a8`, Cabal
adds only `TDF.LedgerPostingSpec` to the test-suite module list. Removing that
one line reproduces protected main byte for byte. The test module exports only
its Hspec specification and uses existing SQL/Persistent and disposable-database
guards. Runtime module bindings, source paths, dependencies, compiler/CPP options,
Stack/lock, authorization/RoleEnum/ingestion and recovery source/SQL are unchanged.
The contract records both manifest hashes and this dependency review. Its new
context pin requires fresh solver, replay, mutation and independent certificate
checks; full implementation/refinement and financial release remain unproven.

## Combined Ledger/Music manifest context review — 2026-10-23

The current comparison uses protected main `4dac175d42616b5b2f4a3e8faebb83692cd2e6b0`.
The merged Cabal file retains its two MusicRelease.Money registrations and adds
only TDF.LedgerPostingSpec to the test module list. Removing that single line
reproduces the protected manifest byte for byte. Runtime bindings, dependencies,
compiler/CPP options, Stack/lock, authorization/RoleEnum/ingestion, ServerAuth
and recovery SQL are unchanged. Earlier context reviews above retain their
original baselines; the JSON records the current manifest hashes and review.
Fresh scoped solver/replay/mutation and independent certificate checks are
required. This review does not promote full refinement or release readiness.

## Interactive session expiry context review — 2026-10-31

Against protected main `234ff6f7faf1aecf347c8e92a374228f4ec07aaa`, candidate
`feat/session-token-expiry-20261031` (ID-SESSION-004) changes three pinned
recovery inputs. `ServerAuth.hs` keeps `recoveryWindowValid` and the single
`issued+900` challenge insert byte-identical; the same sampled `issued` is now
also written to the token row as its validity window, and every interactive
session issuer takes a leading `SessionTokenTtl` parameter. The Cabal manifest
moves `src` into a `library` that the executables and test suite depend on,
with module registrations, dependency bounds, GHC options, Stack resolver and
lock unchanged. `identity-lifecycle.md` appends one ID-SESSION-004 section. The
recovery migration is byte-identical. The three hashes are refreshed after
reviewing those complete diffs; claims, translation and controls are unchanged
and every obligation requires fresh execution. The candidate was authored
without a local GHC, so compilation evidence comes only from the hosted build.

The identity contract pin was refreshed once more on the same candidate after
its ID-SESSION-004 section was extended to name the social transactional
re-read; no other pinned input changed.

## Credential-cache build-context review (2026-10-26)

The proposed context review compares protected main
`9b7aa4648d4158f6da84fbb5e794267cd4953177` with credential-cache candidate
`43b1b4b00715c5564525d7bce1fa838bf6366122`. The Cabal digest changes from
`1427f603a60bed8c4d0a9bd70d51e9e65bddb7785f50ba798e24d87bc012fafb` to
`ffa96645979f3a6953a35088c3319c9c6ad2adbdd45bfef9a203836016d85869`.
Removing exactly the three added `other-modules` registrations reconstructs
protected main byte for byte. Dependencies, source paths, extensions, compiler
options, CPP flags and Stack/lock are unchanged. All other pinned source files
and both source translators retain their protected-main bytes. Prior review
entries and every obligation, assumption and limitation are preserved.

The new uniquely named middleware forwards the unchanged request and inner
application; it maps response `Cache-Control` for eight fixed music credential
operations. Its imports are existing `Data.List`, `Data.Text`,
`Network.HTTP.Types` and `Network.Wai`. `Server.mkApp` and `App.Boot.wrapApp`
add the wrapper without changing `authContext`, handler dispatch, the translated
authorization definitions or recovery arithmetic. The registered Hspec module
exports `spec`; neither added module introduces a binding override, Template
Haskell, CPP, foreign import or `unsafePerformIO`. HTTP correctness, credentials,
sessions and deployment remain outside these predicate/arithmetic contracts.

Specification CI run `40389587503`, job `121806768054`, rejected the unreviewed
Cabal digest before authorization/recovery translation. Its retained artifact
`12681639748` (ZIP SHA-256
`4aacba501323d6ab33ad727aeeb4fa6cc5f189e7fabc35e696a64e08d2137c2a`) is historical
failure evidence, rather than a refutation of a translated obligation. A fresh
isolated replay must qualify this review; no historical result is relabeled.
Full implementation/refinement remains **UNPROVEN**, and the full release gate
remains **BLOCKED**. Fresh independent CPC checking remains required in addition
to the source-bound SMT, witnesses, mutations and same-solver serialized replay.

## Current protected-main credential-cache composition — 2026-11-06

The normal composition retains protected main `e5248e0b3ad30d832ef1ccbf5e595a7ee36b0324` and the original
credential-cache implementation. The current library layout needs exactly two
new registrations: `TDF.MusicRelease.CredentialCache` in library exposed modules
and `TDF.MusicCredentialCacheSpec` in test modules. Removing those two lines
reproduces the current main Cabal file byte for byte. Existing storage modules,
dependencies, flags, source paths and all other reviewed sources are unchanged.
The original three-stanza review and runtime receipts above retain their original
commit identities. Fresh solver/replay and adversarial checks qualify only their
scoped predicates; full refinement and release remain separate and blocked.

The subsequent protected-main composition uses `d6d1d757cc99c6ea3d7c0f75567e3962c86a6fa8`,
including the container diagnostic and ticket eligibility integrations. All
190 current main requirement records remain exact; the cache requirement is
appended. The two Cabal registrations and the explicit middleware/wiring/API/test file
manifest are unchanged from `ce763107100e39a94c7caae7876d2632ae9c47de`. Other main handler/test
changes prevent a whole-backend identity claim. Fresh predicate verification
binds the final composition; older execution receipts retain their identities.

## Ticket order lookup-key module — 2026-11-19

Against protected main `966fb55dca70a49c0a340b674f8cc133cc413a2d`, the Cabal manifest adds only
`TDF.Ticketing.LookupToken` to the library exposed modules; removing that line
reproduces the main file byte for byte. The module holds the guest ticket order
lookup-key derivation moved verbatim out of `TDF.Server.EventTicketCheckout`
and imports no authorization or recovery module. Dependencies, flags, source
paths and every other reviewed source are unchanged. The manifest pin is
refreshed after reviewing that diff; all obligations require fresh execution.
Reviewed by the change author only.

## Current-holder ticket wallet, 2026-12-10

The manifest at protected main `c52b7d6fbd8cfa61d8597b548621edb11b7fad8c` gains one exposed module, `TDF.Ticketing.Wallet`. It imports the event models, Persistent and Text to read current holdings and buyer orders. Removing its registration reproduces the reviewed manifest byte for byte. Every other source in this proof contract matches its recorded digest. Review performed by the change author.

## Public event discovery modules, 2026-12-15

The manifest at protected main `48f388ceac561db2c55bccf3ffb0ce19684deb30` gains two exposed modules, `TDF.Server.PublicEventDiscovery` and `TDF.Server.RecentEventMoments`. The first composes Servant handlers; the second reads recent event moments with raw SQL and imports only the `PartyId` type from `TDF.Models`. Removing their two registration lines reproduces the reviewed manifest byte for byte. Every other source in this proof contract matches its recorded digest. Reviewed by the integrating agent, not by an independent reviewer.

## Merge of pull request 904 with main, 2026-12-15

The merged manifest combines this branch's registrations (`TDF.Auth.SessionUser`, `TDF.Server.PrivateReport`) with those main added (`TDF.Ticketing.Wallet`, `TDF.Server.PublicEventDiscovery`, `TDF.Server.RecentEventMoments`), reviewed against protected main `f5ee6f3a8efdcb392f663eaf0ca6b214bf5d6dfb`. Removing main's three lines reproduces this branch's reviewed manifest byte for byte, and removing this branch's two lines reproduces main's. None of main's three modules imports authorization, recovery or ingestion code. Reviewed by the integrating agent, not by an independent reviewer.

## Profile photo modules, 2026-12-17

The manifest at protected main `3bcf5f028cb727711a17b80f4c2e0966d8943e53` gains two exposed modules, `TDF.API.FanAvatar` and `TDF.Server.FanAvatar`, and the test module `TDF.Fans.FanAvatarSpec`. The first declares a multipart upload route; the second stores the photo under the assets directory and updates `fan_profile.avatar_url` with raw SQL, taking the existing fan access check as an argument. Removing their three registration lines reproduces the reviewed manifest byte for byte. Reviewed by the change author, not by an independent reviewer.

## Fan profile helper moved out of ServerAuth, 2026-12-30

Against protected main `bb30f0751f1b7d2d729022a1bd856a06943bf1eb`, the people
search change (COMMUNITY-PEOPLE-SEARCH-001) alters one pinned recovery input.
`ServerAuth.hs` loses the sixteen-line `ensureFanProfileIfMissing`, which moves
unchanged to `TDF.Auth.ProviderPicture`, and widens one import line to read it
from there. `recoveryWindowValid`, `createPasswordResetToken` and the
`issued+900` challenge insert are byte-identical. The migration, the identity
contract and the Stack and Cabal files match their pins. The hash is refreshed
after reading that complete diff; claims, translation and controls are
unchanged and every obligation requires fresh execution. This is the change
author's comparison, not an independent review.
