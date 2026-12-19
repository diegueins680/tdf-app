#!/usr/bin/env bash
# Unbounded safety proofs by inductive invariants (Apalache) plus bounded TLC
# exploration and negative controls for formal/payments, formal/auth,
# formal/school, formal/fans, formal/player, formal/directory and formal/social
# (FeedAffinity.tla, DiscoverAffinity.tla).
#
# Requires the pinned official artifacts:
#   APALACHE_TGZ   apalache.tgz from apalache-mc/apalache release v0.62.4
#   TLA2TOOLS_JAR  tla2tools.jar from tlaplus/tlaplus release v1.7.2
# and Java 17+ (JAVA_BIN optional).
#
# A proof obligation passes only when Apalache reports NoError. A negative
# control passes only when the expected invariant violation is reported. Any
# parser, type-checker or tool failure fails the run.
set -euo pipefail

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_DIR="$(cd "${SCRIPT_DIR}/.." && pwd)"
MODEL_DIR="${REPO_DIR}/formal/payments"
AUTH_MODEL_DIR="${REPO_DIR}/formal/auth"
SCHOOL_MODEL_DIR="${REPO_DIR}/formal/school"
FANS_MODEL_DIR="${REPO_DIR}/formal/fans"
PLAYER_MODEL_DIR="${REPO_DIR}/formal/player"
DIRECTORY_MODEL_DIR="${REPO_DIR}/formal/directory"
SOCIAL_MODEL_DIR="${REPO_DIR}/formal/social"
JAVA_BIN="${JAVA_BIN:-java}"
APALACHE_TGZ="${APALACHE_TGZ:-}"
TLA2TOOLS_JAR="${TLA2TOOLS_JAR:-}"

expected_apalache_sha="8ac8488422c30d552735bae11b92a2d014d8e02e8608702acc08f9a2d8a9abb2"
expected_tla_sha="fa18543e44ed5974a85bd2c60c0dc16620ae117680ea8e693d2691999ed90b22"

sha256() {
  if command -v sha256sum >/dev/null 2>&1; then
    sha256sum "$1" | awk '{print $1}'
  else
    shasum -a 256 "$1" | awk '{print $1}'
  fi
}

if [[ -z "${APALACHE_TGZ}" || ! -f "${APALACHE_TGZ}" || -z "${TLA2TOOLS_JAR}" || ! -f "${TLA2TOOLS_JAR}" ]]; then
  echo "APALACHE_TGZ and TLA2TOOLS_JAR must point to the pinned official artifacts." >&2
  exit 2
fi
if [[ "$(sha256 "${APALACHE_TGZ}")" != "${expected_apalache_sha}" ]]; then
  echo "Unexpected Apalache archive checksum." >&2
  exit 2
fi
if [[ "$(sha256 "${TLA2TOOLS_JAR}")" != "${expected_tla_sha}" ]]; then
  echo "Unexpected TLA+ tools checksum." >&2
  exit 2
fi

run_root="$(mktemp -d "${TMPDIR:-/tmp}/tdf-inductive-proofs.XXXXXX")"
cleanup() {
  case "${run_root}" in
    */tdf-inductive-proofs.*) rm -rf -- "${run_root}" ;;
    *) echo "Refusing to remove unexpected temporary path: ${run_root}" >&2 ;;
  esac
}
trap cleanup EXIT

mkdir -p "${run_root}/apalache"
tar -xzf "${APALACHE_TGZ}" -C "${run_root}/apalache" --strip-components=1
APALACHE="${run_root}/apalache/bin/apalache-mc"
export JAVA_HOME="${JAVA_HOME:-}"

# apalache_expect MODULE CINIT INIT INV LENGTH EXPECT(NoError|Error) LABEL
apalache_expect() {
  local module="$1" cinit="$2" init="$3" inv="$4" length="$5" expect="$6" label="$7"
  local log="${run_root}/apalache-${label}.log"
  local status=0
  (cd "${CURRENT_MODEL_DIR:-${MODEL_DIR}}" && "${APALACHE}" check \
      --out-dir="${run_root}/apalache-out-${label}" \
      --cinit="${cinit}" --init="${init}" --inv="${inv}" --length="${length}" \
      "${module}") >"${log}" 2>&1 || status=$?
  local outcome
  outcome="$(grep -o 'The outcome is: [A-Za-z]*' "${log}" | tail -1 | awk '{print $4}')"
  if [[ "${expect}" == "NoError" && "${status}" -eq 0 && "${outcome}" == "NoError" ]]; then
    echo "TDF_APALACHE_RESULT proof ${module} ${label}"
    return 0
  fi
  if [[ "${expect}" == "Error" && "${outcome}" == "Error" ]] && grep -Eq "state invariant [0-9]+ violated" "${log}"; then
    echo "TDF_APALACHE_RESULT negative ${module} ${label}"
    return 0
  fi
  cat "${log}" >&2
  echo "Unexpected Apalache result for ${module} ${label}: exit ${status}, outcome '${outcome}', expected ${expect}" >&2
  return 1
}

# tlc_expect MODULE CONFIG EXPECT(pass|violation)
tlc_expect() {
  local module="$1" config="$2" expect="$3"
  local log="${run_root}/tlc-${config}.log"
  local status=0
  (cd "${CURRENT_MODEL_DIR:-${MODEL_DIR}}" && "${JAVA_BIN}" "-Djava.io.tmpdir=${run_root}" -XX:+UseParallelGC \
      -jar "${TLA2TOOLS_JAR}" -workers 1 -metadir "${run_root}/tlc-${config}" \
      -config "${config}" "${module}") >"${log}" 2>&1 || status=$?
  if [[ "${expect}" == "pass" && "${status}" -eq 0 ]] && grep -q "No error has been found" "${log}"; then
    echo "TDF_TLC_RESULT positive ${module} ${config}"
    return 0
  fi
  if [[ "${expect}" == "violation" ]] && grep -q "Invariant .* is violated" "${log}"; then
    echo "TDF_TLC_RESULT negative ${module} ${config}"
    return 0
  fi
  cat "${log}" >&2
  echo "Unexpected TLC result for ${module} ${config}: exit ${status}, expected ${expect}" >&2
  return 1
}

M=StripeIntentOutcome.tla

# Bounded exploration and negative control.
tlc_expect "${M}" StripeIntentOutcome.cfg pass
tlc_expect "${M}" StripeIntentOutcomeLegacyAssumed.cfg pass
tlc_expect "${M}" StripeIntentOutcomeLegacyUnassumed.cfg violation

# Unbounded proofs: Init => IndInv, IndInv /\ Next => IndInv', IndInv => Safe,
# for every subset of up to six concurrent deliveries.
for cinit in CInitConditional CInitLegacyAssumed; do
  apalache_expect "${M}" "${cinit}" Init IndInv 0 NoError "${cinit}-initiation"
  apalache_expect "${M}" "${cinit}" IndInv IndInv 1 NoError "${cinit}-consecution"
  apalache_expect "${M}" "${cinit}" IndInv Safe 0 NoError "${cinit}-implication"
done

# Negative control: without conditional updates or the provider assumption,
# a reachable state violates Safe.
apalache_expect "${M}" CInitLegacyUnassumed Init Safe 4 Error "CInitLegacyUnassumed-reachable-violation"

C=CaptureAccounting.tla

# PAY-CAPTURE-RECON-001: captured money is always verified or reconciled.
tlc_expect "${C}" CaptureAccounting.cfg pass
tlc_expect "${C}" CaptureAccountingLegacy.cfg violation
apalache_expect "${C}" CInitReconcile Init IndInv 0 NoError "CaptureAccounting-initiation"
apalache_expect "${C}" CInitReconcile IndInv IndInv 1 NoError "CaptureAccounting-consecution"
apalache_expect "${C}" CInitReconcile IndInv Safe 0 NoError "CaptureAccounting-implication"
apalache_expect "${C}" CInitLegacy Init Safe 6 Error "CaptureAccountingLegacy-reachable-violation"

P=ProviderInbox.tla

# PAY-PROVIDER-INBOX-001: lease writes fenced by the claimed attempt number.
tlc_expect "${P}" ProviderInbox.cfg pass
tlc_expect "${P}" ProviderInboxLegacy.cfg violation
apalache_expect "${P}" CInitFence Init IndInv 0 NoError "ProviderInbox-initiation"
apalache_expect "${P}" CInitFence IndInv IndInv 1 NoError "ProviderInbox-consecution"
apalache_expect "${P}" CInitFence IndInv Safe 0 NoError "ProviderInbox-implication"
apalache_expect "${P}" CInitLegacy Init Safe 6 Error "ProviderInboxLegacy-reachable-violation"

I=SessionInvoiceIssue.tla

# PAY-INVOICE-ISSUE-001: the SRI script runs at most once per key, and two
# unresolved attempts are never open together without portal verification.
tlc_expect "${I}" SessionInvoiceIssue.cfg pass
tlc_expect "${I}" SessionInvoiceIssueNoLock.cfg violation
apalache_expect "${I}" CInitLock Init IndInv 0 NoError "SessionInvoiceIssue-initiation"
apalache_expect "${I}" CInitLock IndInv IndInv 1 NoError "SessionInvoiceIssue-consecution"
apalache_expect "${I}" CInitLock IndInv Safe 0 NoError "SessionInvoiceIssue-implication"
apalache_expect "${I}" CInitNoLock Init Safe 6 Error "SessionInvoiceIssueNoLock-reachable-violation"

K=ContractSend.tla

# CONTRACT-SEND-001: "sent" only after SMTP accepted the PDF, and every
# accepted message has a delivery row even if the request stops.
tlc_expect "${K}" ContractSend.cfg pass
tlc_expect "${K}" ContractSendUnconfigured.cfg pass
tlc_expect "${K}" ContractSendRecordAfter.cfg violation
apalache_expect "${K}" CInitRecordFirst Init IndInv 0 NoError "ContractSend-initiation"
apalache_expect "${K}" CInitRecordFirst IndInv IndInv 1 NoError "ContractSend-consecution"
apalache_expect "${K}" CInitRecordFirst IndInv Safe 0 NoError "ContractSend-implication"
apalache_expect "${K}" CInitRecordAfter Init Safe 4 Error "ContractSendRecordAfter-reachable-violation"

L=LogoutIntent.tla
CURRENT_MODEL_DIR="${AUTH_MODEL_DIR}"

# AUTH-LOGOUT-001: explicit logout suppresses restoration until fresh auth;
# stale callbacks never own a new login.
tlc_expect "${L}" LogoutIntent.cfg pass
tlc_expect "${L}" LogoutIntentLegacy.cfg violation
apalache_expect "${L}" CInitFence Init IndInv 0 NoError "LogoutIntent-initiation"
apalache_expect "${L}" CInitFence IndInv IndInv 1 NoError "LogoutIntent-consecution"
apalache_expect "${L}" CInitFence IndInv Safe 0 NoError "LogoutIntent-implication"
apalache_expect "${L}" CInitLegacy Init Safe 5 Error "LogoutIntentLegacy-reachable-violation"
E=SessionExpiry.tla

# ID-SESSION-004: interactive sessions are accepted only inside their database-
# clock window, legacy sessions without expiry fail closed, every window is
# within the cookie Max-Age, and reset tokens never authenticate.
tlc_expect "${E}" SessionExpiry.cfg pass
tlc_expect "${E}" SessionExpiryNotFailClosed.cfg violation
tlc_expect "${E}" SessionExpiryTtlUnchecked.cfg violation
apalache_expect "${E}" CInitCurrent Init IndInv 0 NoError "SessionExpiry-initiation"
apalache_expect "${E}" CInitCurrent IndInv IndInv 1 NoError "SessionExpiry-consecution"
apalache_expect "${E}" CInitCurrent IndInv Safe 0 NoError "SessionExpiry-implication"
apalache_expect "${E}" CInitCurrent Init NoMintedSessionUsed 3 Error "SessionExpiry-reachability-witness"
apalache_expect "${E}" CInitNotFailClosed Init Safe 4 Error "SessionExpiryNotFailClosed-reachable-violation"

A=LessonSlotAdvice.tla
CURRENT_MODEL_DIR="${SCHOOL_MODEL_DIR}"

# SCHOOL-SLOT-SUGGESTION-001: a suggested slot is advice. With the exclusion
# constraint a stale suggestion is rejected and no slot is booked twice, for
# every set of up to four clients and three slots; without it two clients book
# the same slot. Advice does go stale (reachability witness).
tlc_expect "${A}" LessonSlotAdvice.cfg pass
tlc_expect "${A}" LessonSlotAdviceLegacy.cfg violation
tlc_expect "${A}" LessonSlotAdviceStale.cfg violation
apalache_expect "${A}" CInitExclusion Init IndInv 0 NoError "LessonSlotAdvice-initiation"
apalache_expect "${A}" CInitExclusion IndInv IndInv 1 NoError "LessonSlotAdvice-consecution"
apalache_expect "${A}" CInitExclusion IndInv Safe 0 NoError "LessonSlotAdvice-implication"
apalache_expect "${A}" CInitLegacy Init Safe 6 Error "LessonSlotAdviceLegacy-reachable-violation"
unset CURRENT_MODEL_DIR

A=ArtistSimilarity.tla
CURRENT_MODEL_DIR="${FANS_MODEL_DIR}"

# COMMUNITY-ARTIST-SIMILARITY-001: the stored similarity is the reference on
# the rows committed at its snapshot, a request uses it only while that
# snapshot is recent, and without failing runs it is at most one period and
# one run old. Controls: reads at different instants, and no age guard.
tlc_expect "${A}" ArtistSimilarity.cfg pass
tlc_expect "${A}" ArtistSimilarityFailures.cfg pass
tlc_expect "${A}" ArtistSimilarityNoSnapshot.cfg violation
tlc_expect "${A}" ArtistSimilarityNoAgeGuard.cfg violation
apalache_expect "${A}" CInitImplementation Init IndInv 0 NoError "ArtistSimilarity-initiation"
apalache_expect "${A}" CInitImplementation IndInv IndInv 1 NoError "ArtistSimilarity-consecution"
apalache_expect "${A}" CInitImplementation IndInv Safe 0 NoError "ArtistSimilarity-implication"
apalache_expect "${A}" CInitNoSnapshot Init TableRefinesReference 6 Error "ArtistSimilarityNoSnapshot-reachable-violation"
apalache_expect "${A}" CInitNoAgeGuard Init ServedRefinesReference 7 Error "ArtistSimilarityNoAgeGuard-reachable-violation"
E=EventAffinity.tla

# EVT-AFFINITY-ORDER-001: an artist hidden when the request reads the listing
# is never evidence for promoting an event, and the response holds exactly
# the events of the page. Control: the listing of the stored relation.
tlc_expect "${E}" EventAffinity.cfg pass
tlc_expect "${E}" EventAffinityStaleListing.cfg violation
apalache_expect "${E}" CInitImplementation Init IndInv 0 NoError "EventAffinity-initiation"
apalache_expect "${E}" CInitImplementation IndInv IndInv 1 NoError "EventAffinity-consecution"
apalache_expect "${E}" CInitImplementation IndInv Safe 0 NoError "EventAffinity-implication"
apalache_expect "${E}" CInitStaleListing Init NoHiddenEvidence 3 Error "EventAffinityStaleListing-reachable-violation"
unset CURRENT_MODEL_DIR

Q=QueueContinuation.tla
CURRENT_MODEL_DIR="${PLAYER_MODEL_DIR}"

# MEDIA-MUSIC-CONTINUATION-001: the continuation appended to an ended queue
# holds only recordings of served artists, in the served order, none of them
# queued or repeated, within the limit. Control: no check against the queue.
tlc_expect "${Q}" QueueContinuation.cfg pass
tlc_expect "${Q}" QueueContinuationFullLimit.cfg pass
tlc_expect "${Q}" QueueContinuationNoQueueFilter.cfg violation
apalache_expect "${Q}" CInitImplementation Init IndInv 0 NoError "QueueContinuation-initiation"
apalache_expect "${Q}" CInitImplementation IndInv IndInv 1 NoError "QueueContinuation-consecution"
apalache_expect "${Q}" CInitImplementation IndInv Safe 0 NoError "QueueContinuation-implication"
apalache_expect "${Q}" CInitNoQueueFilter Init NoRepeat 3 Error "QueueContinuationNoQueueFilter-reachable-violation"
unset CURRENT_MODEL_DIR

D=DirectoryEmbeddingIndex.tla
CURRENT_MODEL_DIR="${DIRECTORY_MODEL_DIR}"

# DIR-SEMANTIC-SEARCH-001: a hidden document is never returned, every
# stored embedding belongs to a public document and its current text, stale
# embeddings never rank, and only text that was public reaches the provider.
tlc_expect "${D}" DirectoryEmbeddingIndex.cfg pass
tlc_expect "${D}" DirectoryEmbeddingIndexUnguardedWrite.cfg violation
tlc_expect "${D}" DirectoryEmbeddingIndexNoTrigger.cfg violation
tlc_expect "${D}" DirectoryEmbeddingIndexEmbeddingAdmits.cfg violation
tlc_expect "${D}" DirectoryEmbeddingIndexNoHashCheck.cfg violation
apalache_expect "${D}" CInitGuarded Init IndInv 0 NoError "DirectoryEmbeddingIndex-initiation"
apalache_expect "${D}" CInitGuarded IndInv IndInv 1 NoError "DirectoryEmbeddingIndex-consecution"
apalache_expect "${D}" CInitGuarded IndInv Safe 0 NoError "DirectoryEmbeddingIndex-implication"
apalache_expect "${D}" CInitUnguardedWrite Init Safe 5 Error "DirectoryEmbeddingIndexUnguardedWrite-reachable-violation"
unset CURRENT_MODEL_DIR

CURRENT_MODEL_DIR="${REPO_DIR}/formal/music"
B=MusicLoudnessBinding.tla

# MEDIA-MUSIC-LOUDNESS-001 L1/L2: a track is checked only from a measurement of
# its newest usable file, and a recorded result is never overwritten, for every
# subset of up to four files and three workers with concurrent re-uploads.
tlc_expect "${B}" MusicLoudnessBinding.cfg pass
tlc_expect "${B}" MusicLoudnessBindingUnbound.cfg violation
tlc_expect "${B}" MusicLoudnessBindingStoredMark.cfg violation
tlc_expect "${B}" MusicLoudnessBindingUnfenced.cfg violation
apalache_expect "${B}" CInitGuarded Init IndInv 0 NoError "MusicLoudnessBinding-initiation"
apalache_expect "${B}" CInitGuarded IndInv IndInv 1 NoError "MusicLoudnessBinding-consecution"
apalache_expect "${B}" CInitGuarded IndInv Safe 0 NoError "MusicLoudnessBinding-implication"
apalache_expect "${B}" CInitUnbound Init Safe 6 Error "MusicLoudnessBindingUnbound-reachable-violation"
apalache_expect "${B}" CInitStoredMark Init Safe 5 Error "MusicLoudnessBindingStoredMark-reachable-violation"
apalache_expect "${B}" CInitUnfenced Init Safe 6 Error "MusicLoudnessBindingUnfenced-reachable-violation"

V=MusicLoudnessSupervision.tla

# MEDIA-MUSIC-LOUDNESS-001 L3: the supervised run is bounded by the limit plus
# the kill grace, prints one honest result after reaping the child and cannot
# stall, for every limit up to 900 s and grace up to 60 s. The model covers the
# supervision, not FFmpeg.
tlc_expect "${V}" MusicLoudnessSupervision.cfg pass
tlc_expect "${V}" MusicLoudnessSupervisionNoKill.cfg violation
tlc_expect "${V}" MusicLoudnessSupervisionNoReap.cfg violation
tlc_expect "${V}" MusicLoudnessSupervisionTrusting.cfg violation
apalache_expect "${V}" CInitGuarded Init IndInv 0 NoError "MusicLoudnessSupervision-initiation"
apalache_expect "${V}" CInitGuarded IndInv IndInv 1 NoError "MusicLoudnessSupervision-consecution"
apalache_expect "${V}" CInitGuarded IndInv Safe 0 NoError "MusicLoudnessSupervision-implication"
apalache_expect "${V}" CInitNoKill Init Safe 6 Error "MusicLoudnessSupervisionNoKill-reachable-violation"
apalache_expect "${V}" CInitNoReap Init Safe 3 Error "MusicLoudnessSupervisionNoReap-reachable-violation"
apalache_expect "${V}" CInitTrusting Init Safe 3 Error "MusicLoudnessSupervisionTrusting-reachable-violation"
unset CURRENT_MODEL_DIR

F=FeedAffinity.tla
CURRENT_MODEL_DIR="${SOCIAL_MODEL_DIR}"

# COMMUNITY-FEED-AFFINITY-001: the hot order of a club feed returns exactly the
# visible items, in an order fixed by the key, equal to the previous order when
# the gate is off, the viewer opted out or has no usable evidence, and with a
# bounded displacement when personal.
tlc_expect "${F}" FeedAffinity.cfg pass
tlc_expect "${F}" FeedAffinityGateOff.cfg pass
tlc_expect "${F}" FeedAffinityFloorZero.cfg violation
tlc_expect "${F}" FeedAffinityNoTieBreak.cfg violation
tlc_expect "${F}" FeedAffinityUnfilteredEvidence.cfg violation
tlc_expect "${F}" FeedAffinityOptOutIgnored.cfg violation
apalache_expect "${F}" CInitProof Init IndInv 0 NoError "FeedAffinity-initiation"
apalache_expect "${F}" CInitProof IndInv IndInv 1 NoError "FeedAffinity-consecution"
apalache_expect "${F}" CInitProof IndInv Safe 0 NoError "FeedAffinity-implication"
apalache_expect "${F}" CInitFloorZero Init Safe 5 Error "FeedAffinityFloorZero-reachable-violation"
apalache_expect "${F}" CInitNoTieBreak Init Safe 5 Error "FeedAffinityNoTieBreak-reachable-violation"
apalache_expect "${F}" CInitUnfilteredEvidence Init Safe 5 Error "FeedAffinityUnfilteredEvidence-reachable-violation"
apalache_expect "${F}" CInitOptOutIgnored Init Safe 5 Error "FeedAffinityOptOutIgnored-reachable-violation"
unset CURRENT_MODEL_DIR

D=DiscoverAffinity.tla
CURRENT_MODEL_DIR="${SOCIAL_MODEL_DIR}"

# SOCIAL-DISCOVER-AFFINITY-001: Discover returns exactly the previous
# candidates; the previous order when the gate is off, the actor opted out or
# has no usable evidence; evidence only from the actor's own interactions with
# usable posts; at most Half leaders and a displacement of at most Half.
tlc_expect "${D}" DiscoverAffinity.cfg pass
tlc_expect "${D}" DiscoverAffinityGateOff.cfg pass
tlc_expect "${D}" DiscoverAffinityOptOutIgnored.cfg violation
tlc_expect "${D}" DiscoverAffinityUnfilteredEvidence.cfg violation
tlc_expect "${D}" DiscoverAffinityThirdPartyEvidence.cfg violation
tlc_expect "${D}" DiscoverAffinityNoCap.cfg violation
apalache_expect "${D}" CInitProof Init IndInv 0 NoError "DiscoverAffinity-initiation"
apalache_expect "${D}" CInitProof IndInv IndInv 1 NoError "DiscoverAffinity-consecution"
apalache_expect "${D}" CInitProof IndInv Safe 0 NoError "DiscoverAffinity-implication"
apalache_expect "${D}" CInitOptOutIgnored Init Safe 5 Error "DiscoverAffinityOptOutIgnored-reachable-violation"
apalache_expect "${D}" CInitUnfilteredEvidence Init Safe 5 Error "DiscoverAffinityUnfilteredEvidence-reachable-violation"
apalache_expect "${D}" CInitThirdPartyEvidence Init Safe 5 Error "DiscoverAffinityThirdPartyEvidence-reachable-violation"
apalache_expect "${D}" CInitNoCap Init Safe 5 Error "DiscoverAffinityNoCap-reachable-violation"
unset CURRENT_MODEL_DIR

echo "Inductive proofs and controls passed."
