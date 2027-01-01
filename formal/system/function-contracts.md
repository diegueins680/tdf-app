# Proven function contracts

Authority: AUTHORITY-103 (owner request of 2026-12-22 to choose the easiest
specifications to prove and prove them). `SYS-VERIFY-002` owns the reporting rule.

## What this adds

Until this change the assurance report could prove solver obligations but never a
requirement: every registered requirement spans handlers, storage and clients, and
no proof covers that much. The 395 requirements below are different in kind. Each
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
| PAY-COURSE-BASIS-POINTS-FUNCTION-001 | `TDF.Commerce.CourseCheckout.roundBasisPoints` | `rounding`, `whole-and-nothing`, `bounds` | PAY-COURSE-PRICE-001 |
| PAY-DOMO-BASIS-POINTS-FUNCTION-001 | `TDF.Commerce.DomoQuotes.roundBasisPoints` | `rounding`, `whole-and-nothing`, `bounds` | PAY-DOMO-QUOTE-001 |
| EVT-TICKET-BASIS-POINTS-FUNCTION-001 | `TDF.Commerce.EventTickets.roundBasisPoints` | `rounding`, `whole-and-nothing`, `bounds` | EVT-TICKET-001 |
| BOOK-SERVICE-BASIS-POINTS-FUNCTION-001 | `TDF.Commerce.ServiceBookings.roundBasisPoints` | `rounding`, `whole-and-nothing`, `bounds` | BOOK-PUBLIC-INTAKE-001 |
| MKT-MERCH-SETTLEMENT-NET-FUNCTION-001 | `TDF.Commerce.MerchProcessorFee.settlementOrderNet` | `net-exact`, `net-sign` | MKT-MERCH-FEE-001 |
| EVT-OPERATIONS-SAFE-ID-FUNCTION-001 | `TDF.EventOperations.Types.isSafePositiveInteger` | `safe-range` | EVT-OPERATIONS-COMMANDS-001 |
| EVT-TOURNAMENT-THIRD-PLACE-FUNCTION-001 | `TDF.Events.TournamentBracket.thirdPlaceEffective` | `requested-with-four-pairs`, `never-below-four-pairs` | EVT-TOURNAMENT-001 |
| EVT-TOURNAMENT-SIDE-FUNCTION-001 | `TDF.Events.TournamentBracket.sideFor` | `even-on-side-a`, `only-two-sides`, `neighbours-on-opposite-sides` | EVT-TOURNAMENT-001 |
| COMMUNITY-SIMILARITY-PLAY-POINTS-FUNCTION-001 | `TDF.Fans.ArtistSimilarity.playPoints` | `points-table`, `saturates-at-three`, `never-fewer-for-more` | COMMUNITY-ARTIST-SIMILARITY-001 |
| EVT-INVOICE-PROVINCE-FUNCTION-001 | `TDF.Invoice.BuyerIdentity.provinceValid` | `province-codes`, `gap-refused` | EVT-TICKET-INVOICE-001 |
| REP-CONFIDENCE-FUNCTION-001 | `TDF.Reputation.confidenceFor` | `confidence-bands`, `never-lower-for-more` | REP-SELF-SERVICE-001 |
| PAY-PAYPHONE-CONFIRMATION-READY-FUNCTION-001 | `TDF.Server.PaymentAvailability.payPhoneButtonConfirmationReady` | `all-four-parts`, `any-missing-part-blocks` | PAY-PAYPHONE-CARD-001 |
| AUTH-SOCIAL-DELIVERY-ELIGIBLE-FUNCTION-001 | `TDF.Social.AccountOwnership.deliveryEligible` | `all-three-conditions`, `undesignated-never-delivers` | AUTH-SOCIAL-OAUTH-001 |
| SOCIAL-DISCOVER-PROMOTED-COUNT-FUNCTION-001 | `TDF.Social.DiscoverAffinity.promotedCount` | `at-most-half-a-page`, `half-rounded-down` | SOCIAL-DISCOVER-AFFINITY-001 |
| SOCIAL-DISCOVER-AFFINITY-GATE-FUNCTION-001 | `TDF.Social.DiscoverAffinity.runsAffinityStatement` | `gate-and-installation`, `gate-off-never-runs` | SOCIAL-DISCOVER-AFFINITY-001 |
| SOCIAL-DISCOVER-EVIDENCE-UNITS-FUNCTION-001 | `TDF.Social.DiscoverAffinity.evidenceUnits`, `TDF.Social.DiscoverAffinity.interactionCap`, `TDF.Social.DiscoverAffinity.replyWeight` | `cap-and-weight`, `capped-weighted-sum`, `unit-bounds` | SOCIAL-DISCOVER-AFFINITY-001 |
| MKT-NEGOTIATION-NEXT-ACTOR-FUNCTION-001 | `TDF.Directory.Policy.nextRoundActor` | `other-participant`, `turn-returns-after-two-rounds` | MKT-DEMAND-OFFER-001 |
| MKT-CLASSIFIED-CLOSES-OFFERS-FUNCTION-001 | `TDF.Directory.Policy.classifiedClosesOffers` | `closing-states`, `open-states-keep-offers`, `every-state-decided` | MKT-DEMAND-OFFER-001 |
| DIR-PROFILE-TRANSITION-FUNCTION-001 | `TDF.Directory.Policy.allowedProfileTransition` | `listed-moves`, `final-states-stay`, `same-state-allowed` | DIR-PROFILE-AUTHORING-001 |
| DIR-CLASSIFIED-TRANSITION-FUNCTION-001 | `TDF.Directory.Policy.allowedClassifiedTransition` | `listed-moves`, `final-states-stay`, `same-state-allowed` | DIR-CLASSIFIEDS-001 |
| MKT-AGREEMENT-TRANSITION-FUNCTION-001 | `TDF.Directory.Policy.allowedAgreementTransition` | `listed-moves`, `final-states-stay`, `same-state-allowed` | MKT-AGREEMENT-001 |
| MKT-AGREEMENT-PAYMENT-TRANSITION-FUNCTION-001 | `TDF.Directory.Policy.allowedAgreementPaymentTransition` | `listed-moves`, `final-states-stay`, `same-state-allowed` | MKT-AGREEMENT-PAYMENT-001 |
| MKT-APPLICATION-TRANSITION-FUNCTION-001 | `TDF.Directory.Policy.allowedApplicationTransition` | `listed-moves`, `final-states-stay`, `same-state-allowed` | MKT-DEMAND-OFFER-001 |
| DIR-INVITATION-TRANSITION-FUNCTION-001 | `TDF.Directory.Policy.allowedInvitationTransition` | `listed-moves`, `final-states-stay`, `same-state-allowed` | DIR-ENGAGEMENT-001 |
| MKT-PRICE-MODE-TEXT-FUNCTION-001 | `TDF.Directory.Policy.priceModeText` | `wire-values`, `distinct-values` | MKT-DEMAND-OFFER-001 |
| EVT-OPERATIONS-LIFECYCLE-TEXT-FUNCTION-001 | `TDF.EventOperations.Types.eventLifecycleStateText` | `wire-values`, `distinct-values` | EVT-OPERATIONS-COMMANDS-001 |
| EVT-OPERATIONS-TASK-STATUS-TEXT-FUNCTION-001 | `TDF.EventOperations.Types.taskStatusText` | `wire-values`, `distinct-values` | EVT-OPERATIONS-COMMANDS-001 |
| EVT-OPERATIONS-RACI-ROLE-TEXT-FUNCTION-001 | `TDF.EventOperations.Types.raciRoleText` | `wire-values`, `distinct-values` | EVT-OPERATIONS-COMMANDS-001 |
| MEDIA-DDEX-RELEASE-KIND-TEXT-FUNCTION-001 | `TDF.MusicRelease.DDEX.ERN432.releaseKindText` | `wire-values`, `distinct-values` | MEDIA-MUSIC-DDEX-001 |
| MEDIA-LOUDNESS-FLAG-TEXT-FUNCTION-001 | `TDF.MusicRelease.Loudness.loudnessFlagText` | `wire-values`, `distinct-values` | MEDIA-MUSIC-LOUDNESS-001 |
| MEDIA-LOUDNESS-MEASUREMENT-STATE-TEXT-FUNCTION-001 | `TDF.MusicRelease.Loudness.measurementStateText` | `wire-values`, `distinct-values` | MEDIA-MUSIC-LOUDNESS-001 |
| MEDIA-LOUDNESS-CHECK-STATUS-TEXT-FUNCTION-001 | `TDF.MusicRelease.Loudness.checkStatusText` | `wire-values`, `distinct-values` | MEDIA-MUSIC-LOUDNESS-001 |
| OPS-WORK-STATUS-TEXT-FUNCTION-001 | `TDF.Operations.Types.workStatusText` | `wire-values`, `distinct-values` | OPS-COMMAND-001 |
| OPS-WORK-PRIORITY-TEXT-FUNCTION-001 | `TDF.Operations.Types.workPriorityText` | `wire-values`, `distinct-values` | OPS-COMMAND-001 |
| EVT-INCENTIVE-ACTION-CODE-FUNCTION-001 | `TDF.Server.EventIncentive.actionCode` | `wire-values`, `distinct-values` | EVT-INCENTIVE-001 |
| REC-DDEX-FAMILY-TEXT-FUNCTION-001 | `TDF.DDEX.Types.familyToText` | `wire-values`, `distinct-values` | REC-DDEX-001 |
| REC-DDEX-FAMILY-PARSE-FUNCTION-001 | `TDF.DDEX.Types.textToFamily`, `TDF.DDEX.Types.familyToText` | `parse-table`, `round-trip` | REC-DDEX-001 |
| MEDIA-DDEX-EXPLICIT-TEXT-FUNCTION-001 | `TDF.MusicRelease.DDEX.ERN432.explicitText` | `explicit-values`, `distinct-values` | MEDIA-MUSIC-DDEX-001 |
| MKT-APPLICATION-OPEN-FUNCTION-001 | `TDF.Directory.Policy.applicationIsOpen`, `TDF.Directory.Policy.openApplicationStatuses` | `open-states`, `decided-states-not-open`, `every-state-decided` | MKT-DEMAND-OFFER-001 |
| MKT-AGREEMENT-PARTY-TRANSITION-FUNCTION-001 | `TDF.Directory.Policy.agreementTransitionAllowedFor`, `TDF.Directory.Policy.allowedAgreementTransition` | `party-moves`, `within-agreement-moves`, `administrator-only-resolves-disputes`, `provider-starts-buyer-completes` | MKT-AGREEMENT-001 |
| ID-CLAIM-TRANSITION-FUNCTION-001 | `TDF.Directory.Policy.allowedClaimTransition` | `claim-moves`, `unknown-states-refused`, `final-states-stay`, `approved-only-revoked` | ID-CLAIM-REVIEW-001 |
| DIR-PUBLIC-SEARCH-ELIGIBLE-FUNCTION-001 | `TDF.Directory.Policy.publicSearchEligible` | `all-four-conditions`, `unpublished-never-listed`, `moderated-never-listed` | DIR-PROFILE-AUTHORING-001 |
| DIR-AGE-ASSURANCE-GATE-FUNCTION-001 | `TDF.Directory.Policy.minorMayPublishOrRespond` | `accepted-assurances`, `missing-assurance-refused` | DIR-AGE-ASSURANCE-001 |
| PAY-PROVIDER-FALLBACK-SAFE-FUNCTION-001 | `TDF.Commerce.ProviderCapabilities.safeToFallback` | `safe-outcomes`, `possible-charge-never-retried` | MKT-AGREEMENT-PAYMENT-001 |
| MEDIA-LOUDNESS-MEASUREMENT-STEP-FUNCTION-001 | `TDF.MusicRelease.Loudness.stepMeasurement` | `measurement-steps`, `superseded-is-final`, `result-recorded-once` | MEDIA-MUSIC-LOUDNESS-001 |
| MKT-MERCH-REFUND-EXECUTION-STEP-FUNCTION-001 | `TDF.Commerce.MerchRefundExecution.advanceExecution` | `execution-steps`, `succeeded-is-final`, `success-needs-verification`, `never-back-to-executing` | MKT-MERCH-REFUND-EXEC-001 |
| ID-GOOGLE-TOKEN-SEGMENT-CHAR-FUNCTION-001 | `TDF.ServerAuth.validGoogleIdTokenSegmentChar` | `character-set`, `ascii-only` | ID-SESSION-001 |
| AUTH-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.ServerAuth.isValidAuthEmailLocalChar` | `character-set`, `ascii-only` | AUTH-CREDENTIAL-INTAKE-001 |
| AUTH-EMAIL-DOMAIN-CHAR-FUNCTION-001 | `TDF.ServerAuth.isValidAuthDomainChar` | `character-set`, `ascii-only` | AUTH-CREDENTIAL-INTAKE-001 |
| EVT-TOURNAMENT-DIGIT-CHAR-FUNCTION-001 | `TDF.Events.TournamentBracket.isAsciiDigit` | `character-set`, `ascii-only` | EVT-TOURNAMENT-001 |
| CONTRACT-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.Contracts.Server.isValidContractEmailLocalChar` | `character-set`, `ascii-only` | CONTRACT-SEND-001 |
| CONTRACT-EMAIL-DOMAIN-CHAR-FUNCTION-001 | `TDF.Contracts.Server.isValidContractEmailDomainChar` | `character-set`, `ascii-only` | CONTRACT-SEND-001 |
| MEDIA-RELEASE-ALPHANUMERIC-CHAR-FUNCTION-001 | `TDF.MusicRelease.ContentValidation.isAsciiAlphaNum` | `character-set`, `ascii-only` | MEDIA-MUSIC-RELEASE-001 |
| ART-PROFILE-SLUG-CHAR-FUNCTION-001 | `TDF.Profiles.Artist.isArtistProfileSlugAtom` | `character-set`, `ascii-only` | ART-SELF-SERVICE-001 |
| ACADEMY-SLUG-CHAR-FUNCTION-001 | `TDF.Routes.Academy.isAcademySlugAtom` | `character-set`, `ascii-only` | AUTH-PUBLIC-001 |
| ACADEMY-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.Routes.Academy.isValidAcademyEmailLocalChar` | `character-set`, `ascii-only` | AUTH-PUBLIC-001 |
| ACADEMY-EMAIL-DOMAIN-CHAR-FUNCTION-001 | `TDF.Routes.Academy.isValidAcademyEmailDomainChar` | `character-set`, `ascii-only` | AUTH-PUBLIC-001 |
| SOCIAL-SYNC-LABEL-CHAR-FUNCTION-001 | `TDF.Server.SocialSync.isSocialSyncLabelChar` | `character-set`, `ascii-only` | SOCIAL-STAFF-TOOLS-001 |
| FEEDBACK-CONTENT-TYPE-KEY-CHAR-FUNCTION-001 | `TDF.ServerFeedback.isContentTypeParameterKeyChar` | `character-set`, `ascii-only` | FEEDBACK-PUBLIC-INTAKE-001 |
| FEEDBACK-PATH-SEPARATOR-CHAR-FUNCTION-001 | `TDF.ServerFeedback.isPathSeparator` | `character-set`, `ascii-only` | FEEDBACK-PUBLIC-INTAKE-001 |
| FEEDBACK-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.ServerFeedback.isValidFeedbackEmailLocalChar` | `character-set`, `ascii-only` | FEEDBACK-PUBLIC-INTAKE-001 |
| FEEDBACK-EMAIL-DOMAIN-CHAR-FUNCTION-001 | `TDF.ServerFeedback.isValidDomainChar` | `character-set`, `ascii-only` | FEEDBACK-PUBLIC-INTAKE-001 |
| AUTH-FACEBOOK-GRAPH-ID-CHAR-FUNCTION-001 | `TDF.ServerInstagramOAuth.isFacebookGraphIdChar` | `character-set`, `ascii-only` | AUTH-SOCIAL-OAUTH-001 |
| AUTH-INSTAGRAM-USERNAME-CHAR-FUNCTION-001 | `TDF.ServerInstagramOAuth.isInstagramUsernameAtom` | `character-set`, `ascii-only` | AUTH-SOCIAL-OAUTH-001 |
| PROPOSAL-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.ServerProposals.isValidProposalEmailLocalChar` | `character-set`, `ascii-only` | PROPOSAL-AUTHORING-001 |
| PROPOSAL-EMAIL-DOMAIN-CHAR-FUNCTION-001 | `TDF.ServerProposals.isValidProposalDomainChar` | `character-set`, `ascii-only` | PROPOSAL-AUTHORING-001 |
| SCHOOL-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.Trials.Server.isValidEmailLocalChar` | `character-set`, `ascii-only` | SCHOOL-PUBLIC-INTAKE-001 |
| SCHOOL-EMAIL-DOMAIN-CHAR-FUNCTION-001 | `TDF.Trials.Server.isValidEmailDomainChar` | `character-set`, `ascii-only` | SCHOOL-PUBLIC-INTAKE-001 |
| INV-UPLOAD-PATH-SEPARATOR-CHAR-FUNCTION-001 | `TDF.API.Inventory.isPathSeparator` | `character-set`, `ascii-only` | INV-ASSET-ADMIN-001 |
| INV-UPLOAD-URL-DELIMITER-CHAR-FUNCTION-001 | `TDF.API.Inventory.isUrlDelimiterUploadNameChar` | `character-set`, `ascii-only` | INV-ASSET-ADMIN-001 |
| INV-UPLOAD-BASE-NAME-CHAR-FUNCTION-001 | `TDF.API.Inventory.isUploadBaseNameAtom` | `character-set`, `ascii-only` | INV-ASSET-ADMIN-001 |
| ADMIN-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.ServerAdmin.isValidAdminEmailLocalChar` | `character-set`, `ascii-only` | ID-ADMIN-USER-CREATE-001 |
| ADMIN-EMAIL-DOMAIN-CHAR-FUNCTION-001 | `TDF.ServerAdmin.isValidAdminEmailDomainChar` | `character-set`, `ascii-only` | ID-ADMIN-USER-CREATE-001 |
| ACADEMY-NON-VISIBLE-CHAR-FUNCTION-001 | `TDF.Routes.Academy.isNonVisibleAscii` | `outside-visible-ascii`, `visible-ascii-passes` | AUTH-PUBLIC-001 |
| AUTH-THROTTLE-LIMIT-FUNCTION-001 | `TDF.Auth.Throttle.authThrottleLimit` | `listed-limits`, `limits-positive` | AUTH-CREDENTIAL-INTAKE-001 |
| AUTH-THROTTLE-WINDOW-FUNCTION-001 | `TDF.Auth.Throttle.authThrottleWindowSeconds` | `listed-windows`, `window-bounds` | AUTH-CREDENTIAL-INTAKE-001 |
| AUTH-THROTTLE-LOCKED-OUT-FUNCTION-001 | `TDF.Auth.Throttle.authThrottleLockedOut`, `TDF.Auth.Throttle.authThrottleLimit` | `locked-at-the-limit`, `not-locked-below-five` | AUTH-CREDENTIAL-INTAKE-001 |
| AUTH-THROTTLE-OVER-LIMIT-FUNCTION-001 | `TDF.Auth.Throttle.authThrottleOverLimit`, `TDF.Auth.Throttle.authThrottleLimit` | `over-beyond-the-limit`, `limit-itself-served` | AUTH-CREDENTIAL-INTAKE-001 |
| AUTH-LOGIN-COUNTER-LIMIT-FUNCTION-001 | `TDF.Auth.Throttle.loginCounterLimit` | `listed-limits`, `wider-counter-not-lower` | AUTH-CREDENTIAL-INTAKE-001 |
| INTEG-API-CALENDAR-IS-CALENDAR-ID-URL-DELIMITER-FUNCTION-001 | `TDF.API.Calendar.isCalendarIdUrlDelimiter` | `character-set`, `ascii-only` | INTEG-GOOGLE-CALENDAR-001 |
| EVT-API-SOCIAL-EVENTS-API-IS-PATH-SEPARATOR-FUNCTION-001 | `TDF.API.SocialEventsAPI.isPathSeparator` | `character-set`, `ascii-only` | EVT-TICKET-MANUAL-001 |
| EVT-API-SOCIAL-EVENTS-API-IS-URL-DELIMITER-UPLOAD-NAME-CHAR-FUNCTION-001 | `TDF.API.SocialEventsAPI.isUrlDelimiterUploadNameChar` | `character-set`, `ascii-only` | EVT-TICKET-MANUAL-001 |
| AUTH-API-TYPES-IS-META-REPLY-GRAPH-NODE-ID-CHAR-FUNCTION-001 | `TDF.API.Types.isMetaReplyGraphNodeIdChar`, `TDF.API.Types.isMetaReplyGraphNodeIdAtom` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-META-REPLY-GRAPH-NODE-ID-ATOM-FUNCTION-001 | `TDF.API.Types.isMetaReplyGraphNodeIdAtom` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-ASCII-META-REPLY-IDENTIFIER-CHAR-FUNCTION-001 | `TDF.API.Types.isAsciiMetaReplyIdentifierChar` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-UNSUPPORTED-META-REPLY-CONTROL-FUNCTION-001 | `TDF.API.Types.isUnsupportedMetaReplyControl` | `character-set`, `bounded-above` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-MARKETPLACE-PHONE-DIGIT-FUNCTION-001 | `TDF.API.Types.isMarketplacePhoneDigit` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-VALID-MARKETPLACE-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.API.Types.isValidMarketplaceEmailLocalChar`, `TDF.API.Types.isAsciiDigitChar` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-VALID-MARKETPLACE-EMAIL-DOMAIN-CHAR-FUNCTION-001 | `TDF.API.Types.isValidMarketplaceEmailDomainChar`, `TDF.API.Types.isAsciiDigitChar` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-PAY-PAL-CAPTURE-PAYPAL-ID-ATOM-FUNCTION-001 | `TDF.API.Types.isPayPalCapturePaypalIdAtom`, `TDF.API.Types.isAsciiDigitChar` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-PAY-PAL-CAPTURE-PAYPAL-ID-CHAR-FUNCTION-001 | `TDF.API.Types.isPayPalCapturePaypalIdChar`, `TDF.API.Types.isPayPalCapturePaypalIdAtom`, `TDF.API.Types.isAsciiDigitChar` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-ASCII-DIGIT-CHAR-FUNCTION-001 | `TDF.API.Types.isAsciiDigitChar` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| PRIV-API-WHATS-APP-IS-VALID-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.API.WhatsApp.isValidEmailLocalChar` | `character-set`, `ascii-only` | PRIV-WHATSAPP-001 |
| AUTH-CONFIG-IS-ASCII-DIGIT-FUNCTION-001 | `TDF.Config.isAsciiDigit` | `character-set`, `ascii-only` | AUTH-CORS-001 |
| COURSE-COURSE-PHONE-IS-ASCII-DIGIT-FUNCTION-001 | `TDF.CoursePhone.isAsciiDigit` | `character-set`, `ascii-only` | COURSE-ENROLL-001 |
| COURSE-COURSES-METADATA-IS-ASCII-PHONE-DIGIT-FUNCTION-001 | `TDF.Courses.Metadata.isAsciiPhoneDigit` | `character-set`, `ascii-only` | COURSE-ENROLL-001 |
| PRIV-COURSES-PUBLIC-METADATA-IS-ASCII-PHONE-DIGIT-FUNCTION-001 | `TDF.Courses.PublicMetadata.isAsciiPhoneDigit` | `character-set`, `ascii-only` | PRIV-RAG-001 |
| EVT-DTO-SOCIAL-EVENTS-DTO-IS-ASCII-DIGIT-TEXT-FUNCTION-001 | `TDF.DTO.SocialEventsDTO.isAsciiDigitText` | `character-set`, `ascii-only` | EVT-TICKET-MANUAL-001 |
| AUTH-PROFILES-ARTIST-IS-ARTIST-PROFILE-SLUG-CHAR-FUNCTION-001 | `TDF.Profiles.Artist.isArtistProfileSlugChar`, `TDF.Profiles.Artist.isArtistProfileSlugAtom` | `character-set`, `ascii-only` | AUTH-ARTIST-INVITE-001 |
| PRIV-PUBLIC-URL-IS-VALID-EMAIL-DOMAIN-CHAR-FUNCTION-001 | `TDF.PublicUrl.isValidEmailDomainChar` | `character-set`, `ascii-only` | PRIV-RAG-001 |
| AUTH-ROUTES-ACADEMY-IS-ACADEMY-SLUG-CHAR-FUNCTION-001 | `TDF.Routes.Academy.isAcademySlugChar`, `TDF.Routes.Academy.isAcademySlugAtom` | `character-set`, `ascii-only` | AUTH-PUBLIC-001 |
| PAY-SERVER-MUSIC-RELEASE-COMMERCE-IS-ASCII-UPPER-FUNCTION-001 | `TDF.Server.MusicReleaseCommerce.isAsciiUpper` | `character-set`, `ascii-only` | PAY-MUSIC-DOWNLOAD-001 |
| ID-SERVER-AUTH-IS-ASCII-PHONE-DIGIT-FUNCTION-001 | `TDF.ServerAuth.isAsciiPhoneDigit` | `character-set`, `ascii-only` | ID-ARTIST-CLAIM-001 |
| PRIV-SERVER-EXTRA-IS-VALID-CHECKOUT-HOLDER-EMAIL-LOCAL-CHAR-FUNCTION-001 | `TDF.ServerExtra.isValidCheckoutHolderEmailLocalChar` | `character-set`, `ascii-only` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-VALID-CHECKOUT-HOLDER-DOMAIN-CHAR-FUNCTION-001 | `TDF.ServerExtra.isValidCheckoutHolderDomainChar` | `character-set`, `ascii-only` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSUPPORTED-MESSAGE-CONTROL-FUNCTION-001 | `TDF.ServerExtra.isUnsupportedMessageControl` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-GRAPH-NODE-ID-CHAR-FUNCTION-001 | `TDF.ServerExtra.isGraphNodeIdChar`, `TDF.ServerExtra.isGraphNodeIdAtom` | `character-set`, `ascii-only` | PRIV-WEBHOOK-001 |
| AUTH-SERVER-INSTAGRAM-O-AUTH-IS-INSTAGRAM-USERNAME-CHAR-FUNCTION-001 | `TDF.ServerInstagramOAuth.isInstagramUsernameChar`, `TDF.ServerInstagramOAuth.isInstagramUsernameAtom` | `character-set`, `ascii-only` | AUTH-SOCIAL-OAUTH-001 |
| AUTH-SERVER-INSTAGRAM-O-AUTH-IS-ASCII-DIGIT-FUNCTION-001 | `TDF.ServerInstagramOAuth.isAsciiDigit` | `character-set`, `ascii-only` | AUTH-SOCIAL-OAUTH-001 |
| MEDIA-SERVER-LIVE-SESSIONS-IS-PATH-SEPARATOR-FUNCTION-001 | `TDF.ServerLiveSessions.isPathSeparator` | `character-set`, `ascii-only` | MEDIA-PERSIST-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-HEADER-TEXT-CHAR-FUNCTION-001 | `TDF.Services.FacebookMessaging.invalidHeaderTextChar` | `character-set`, `upper-range-whole` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-MESSAGE-BODY-CONTROL-CHAR-FUNCTION-001 | `TDF.Services.FacebookMessaging.invalidMessageBodyControlChar` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-IS-GRAPH-NODE-ID-CHAR-FUNCTION-001 | `TDF.Services.FacebookMessaging.isGraphNodeIdChar`, `TDF.Services.FacebookMessaging.isGraphNodeIdAtom` | `character-set`, `ascii-only` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-MESSAGE-BODY-CONTROL-CHAR-FUNCTION-001 | `TDF.Services.InstagramMessaging.invalidMessageBodyControlChar` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-INSTAGRAM-MESSAGING-IS-GRAPH-NODE-ID-CHAR-FUNCTION-001 | `TDF.Services.InstagramMessaging.isGraphNodeIdChar`, `TDF.Services.InstagramMessaging.isGraphNodeIdAtom` | `character-set`, `ascii-only` | MSG-STAFF-OUTBOUND-001 |
| SOCIAL-SERVICES-INSTAGRAM-SYNC-IS-VISIBLE-ASCII-TOKEN-CHAR-FUNCTION-001 | `TDF.Services.InstagramSync.isVisibleAsciiTokenChar` | `character-set`, `ascii-only` | SOCIAL-STAFF-TOOLS-001 |
| AUTH-SERVICES-STRIPE-IS-STRIPE-ID-CHAR-FUNCTION-001 | `TDF.Services.Stripe.isStripeIdChar`, `TDF.Services.Stripe.isAsciiLowerChar`, `TDF.Services.Stripe.isAsciiUpperChar`, `TDF.Services.Stripe.isAsciiDigitChar` | `character-set`, `ascii-only` | AUTH-PUBLIC-001 |
| AUTH-SERVICES-STRIPE-IS-ASCII-LOWER-CHAR-FUNCTION-001 | `TDF.Services.Stripe.isAsciiLowerChar` | `character-set`, `ascii-only` | AUTH-PUBLIC-001 |
| AUTH-SERVICES-STRIPE-IS-ASCII-UPPER-CHAR-FUNCTION-001 | `TDF.Services.Stripe.isAsciiUpperChar` | `character-set`, `ascii-only` | AUTH-PUBLIC-001 |
| AUTH-SERVICES-STRIPE-IS-ASCII-DIGIT-CHAR-FUNCTION-001 | `TDF.Services.Stripe.isAsciiDigitChar` | `character-set`, `ascii-only` | AUTH-PUBLIC-001 |
| MSG-WHATS-APP-CLIENT-INVALID-MESSAGE-BODY-CONTROL-CHAR-FUNCTION-001 | `TDF.WhatsApp.Client.invalidMessageBodyControlChar` | `character-set`, `bounded-above` | MSG-ADMIN-WHATSAPP-001 |
| MSG-WHATS-APP-CLIENT-IS-ASCII-DIGIT-FUNCTION-001 | `TDF.WhatsApp.Client.isAsciiDigit` | `character-set`, `ascii-only` | MSG-ADMIN-WHATSAPP-001 |
| MSG-WHATS-APP-CLIENT-IS-VISIBLE-ASCII-HEADER-CHAR-FUNCTION-001 | `TDF.WhatsApp.Client.isVisibleAsciiHeaderChar` | `character-set`, `ascii-only` | MSG-ADMIN-WHATSAPP-001 |
| MSG-WHATS-APP-HISTORY-IS-ASCII-DIGIT-FUNCTION-001 | `TDF.WhatsApp.History.isAsciiDigit` | `character-set`, `ascii-only` | MSG-WHATSAPP-REDELIVERY-001 |
| MSG-WHATS-APP-HISTORY-IS-WHATS-APP-DELIVERY-STATUS-CHAR-FUNCTION-001 | `TDF.WhatsApp.History.isWhatsAppDeliveryStatusChar`, `TDF.WhatsApp.History.isAsciiLower`, `TDF.WhatsApp.History.isAsciiDigit` | `character-set`, `ascii-only` | MSG-WHATSAPP-REDELIVERY-001 |
| MSG-WHATS-APP-HISTORY-IS-ASCII-LOWER-FUNCTION-001 | `TDF.WhatsApp.History.isAsciiLower` | `character-set`, `ascii-only` | MSG-WHATSAPP-REDELIVERY-001 |
| INTEG-API-CALENDAR-IS-HIDDEN-CALENDAR-ID-CHAR-FUNCTION-001 | `TDF.API.Calendar.isHiddenCalendarIdChar` | `character-set`, `bounded-above` | INTEG-GOOGLE-CALENDAR-001 |
| MEDIA-API-DRIVE-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001 | `TDF.API.Drive.isHiddenFormattingChar` | `character-set`, `bounded-above` | MEDIA-DRIVE-001 |
| EVT-API-SOCIAL-EVENTS-API-IS-STABLE-UPLOAD-BASE-NAME-ATOM-FUNCTION-001 | `TDF.API.SocialEventsAPI.isStableUploadBaseNameAtom` | `character-set`, `ascii-only` | EVT-TICKET-MANUAL-001 |
| AUTH-API-TYPES-IS-HIDDEN-META-REPLY-TEXT-CHAR-FUNCTION-001 | `TDF.API.Types.isHiddenMetaReplyTextChar` | `character-set`, `bounded-above` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-HIDDEN-DRIVE-O-AUTH-REQUEST-TOKEN-CHAR-FUNCTION-001 | `TDF.API.Types.isHiddenDriveOAuthRequestTokenChar` | `character-set`, `bounded-above` | AUTH-WEBHOOK-001 |
| PRIV-API-WHATS-APP-IS-VALID-DOMAIN-CHAR-FUNCTION-001 | `TDF.API.WhatsApp.isValidDomainChar` | `character-set`, `ascii-only` | PRIV-WHATSAPP-001 |
| PRIV-API-WHATS-APP-IS-VALID-LEAD-COMPLETION-TOKEN-CHAR-FUNCTION-001 | `TDF.API.WhatsApp.isValidLeadCompletionTokenChar` | `character-set`, `ascii-only` | PRIV-WHATSAPP-001 |
| PRIV-API-WHATS-APP-IS-UNSAFE-LEAD-COMPLETION-NAME-CHAR-FUNCTION-001 | `TDF.API.WhatsApp.isUnsafeLeadCompletionNameChar`, `TDF.API.WhatsApp.isHiddenFormattingChar`, `TDF.API.WhatsApp.isNonAsciiSpace` | `character-set`, `bounded-above` | PRIV-WHATSAPP-001 |
| PRIV-API-WHATS-APP-IS-NON-ASCII-SPACE-FUNCTION-001 | `TDF.API.WhatsApp.isNonAsciiSpace` | `character-set`, `bounded-above` | PRIV-WHATSAPP-001 |
| PRIV-API-WHATS-APP-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001 | `TDF.API.WhatsApp.isHiddenFormattingChar` | `character-set`, `bounded-above` | PRIV-WHATSAPP-001 |
| AUTH-CONFIG-IS-HIDDEN-CONNECTION-URL-CHAR-FUNCTION-001 | `TDF.Config.isHiddenConnectionUrlChar` | `character-set`, `bounded-above` | AUTH-CORS-001 |
| DIR-DIRECTORY-SEMANTIC-SEARCH-IS-PHONE-CHAR-FUNCTION-001 | `TDF.Directory.SemanticSearch.isPhoneChar` | `character-set`, `bounded-above` | DIR-SEMANTIC-SEARCH-001 |
| MEDIA-DRIVE-O-AUTH-CLIENT-IS-HIDDEN-DRIVE-O-AUTH-TOKEN-CHAR-FUNCTION-001 | `TDF.DriveOAuthClient.isHiddenDriveOAuthTokenChar` | `character-set`, `bounded-above` | MEDIA-STORAGE-WRITES-001 |
| MEDIA-MUSIC-RELEASE-DOMAIN-IS-ASCII-ALPHA-FUNCTION-001 | `TDF.MusicRelease.Domain.isAsciiAlpha` | `character-set`, `ascii-only` | MEDIA-MUSIC-RELEASE-001 |
| MEDIA-MUSIC-RELEASE-DOMAIN-IS-ASCII-ALPHA-NUM-FUNCTION-001 | `TDF.MusicRelease.Domain.isAsciiAlphaNum` | `character-set`, `ascii-only` | MEDIA-MUSIC-RELEASE-001 |
| AUTH-RAG-STORE-IS-OPEN-AI-EMBEDDING-SECRET-ATOM-FUNCTION-001 | `TDF.RagStore.isOpenAIEmbeddingSecretAtom` | `character-set`, `bounded-above` | AUTH-BOOK-001 |
| AUTH-RAG-STORE-IS-UNQUOTED-OPEN-AI-EMBEDDING-SECRET-VALUE-END-FUNCTION-001 | `TDF.RagStore.isUnquotedOpenAIEmbeddingSecretValueEnd` | `character-set`, `bounded-above` | AUTH-BOOK-001 |
| COURSE-SERVER-COURSE-CHECKOUT-UNSAFE-TEXT-CHARACTER-FUNCTION-001 | `TDF.Server.CourseCheckout.unsafeTextCharacter` | `character-set`, `bounded-above` | COURSE-ENROLL-001 |
| SOCIAL-SERVER-SOCIAL-SYNC-IS-HIDDEN-SOCIAL-SYNC-IDENTITY-CHAR-FUNCTION-001 | `TDF.Server.SocialSync.isHiddenSocialSyncIdentityChar` | `character-set`, `bounded-above` | SOCIAL-STAFF-TOOLS-001 |
| ID-SERVER-ADMIN-IS-ADMIN-HIDDEN-FORMAT-CHAR-FUNCTION-001 | `TDF.ServerAdmin.isAdminHiddenFormatChar` | `character-set`, `bounded-above` | ID-SESSION-001 |
| ID-SERVER-ADMIN-IS-HIDDEN-ADMIN-TEXT-CHAR-FUNCTION-001 | `TDF.ServerAdmin.isHiddenAdminTextChar` | `character-set`, `bounded-above` | ID-SESSION-001 |
| ID-SERVER-ADMIN-IS-ADMIN-USERNAME-CHAR-FUNCTION-001 | `TDF.ServerAdmin.isAdminUsernameChar` | `character-set`, `bounded-above` | ID-SESSION-001 |
| ID-SERVER-AUTH-IS-HIDDEN-PASSWORD-FORMATTING-CHAR-FUNCTION-001 | `TDF.ServerAuth.isHiddenPasswordFormattingChar` | `character-set`, `bounded-above` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-AUTH-IS-UNSAFE-SIGNUP-NAME-CHAR-FUNCTION-001 | `TDF.ServerAuth.isUnsafeSignupNameChar` | `character-set`, `bounded-above` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-AUTH-IS-UNSAFE-AUTH-PHONE-CHAR-FUNCTION-001 | `TDF.ServerAuth.isUnsafeAuthPhoneChar` | `character-set`, `bounded-above` | ID-ARTIST-CLAIM-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-CHECKOUT-CONTACT-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafeCheckoutContactChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-PIPELINE-CARD-TITLE-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafePipelineCardTitleChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-ASSET-LABEL-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafeAssetLabelChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-VALID-ASSET-PHOTO-PATH-CHAR-FUNCTION-001 | `TDF.ServerExtra.isValidAssetPhotoPathChar` | `character-set`, `ascii-only` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-SESSION-REQUIRED-TEXT-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafeSessionRequiredTextChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-PAYMENT-TEXT-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafePaymentTextChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-HIDDEN-SOCIAL-REPLY-BODY-CHAR-FUNCTION-001 | `TDF.ServerExtra.isHiddenSocialReplyBodyChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-HIDDEN-SOCIAL-REPLY-IDENTIFIER-CHAR-FUNCTION-001 | `TDF.ServerExtra.isHiddenSocialReplyIdentifierChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| ART-SERVER-FAN-CLUB-IS-HIDDEN-FAN-CLUB-MEDIA-URL-CHAR-FUNCTION-001 | `TDF.ServerFanClub.isHiddenFanClubMediaUrlChar` | `character-set`, `bounded-above` | ART-PUBLIC-VISIBILITY-001 |
| MEDIA-SERVER-FEEDBACK-IS-UNSAFE-FEEDBACK-SINGLE-LINE-CHAR-FUNCTION-001 | `TDF.ServerFeedback.isUnsafeFeedbackSingleLineChar`, `TDF.ServerFeedback.isHiddenFormattingChar` | `character-set`, `bounded-above` | MEDIA-PERSIST-001 |
| MEDIA-SERVER-FEEDBACK-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001 | `TDF.ServerFeedback.isHiddenFormattingChar` | `character-set`, `bounded-above` | MEDIA-PERSIST-001 |
| MEDIA-SERVER-FEEDBACK-IS-UNSAFE-ATTACHMENT-CONTENT-TYPE-CHAR-FUNCTION-001 | `TDF.ServerFeedback.isUnsafeAttachmentContentTypeChar` | `character-set`, `bounded-above` | MEDIA-PERSIST-001 |
| MEDIA-SERVER-FEEDBACK-IS-UNSAFE-ATTACHMENT-FILE-NAME-CHAR-FUNCTION-001 | `TDF.ServerFeedback.isUnsafeAttachmentFileNameChar` | `character-set`, `bounded-above` | MEDIA-PERSIST-001 |
| AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-FACEBOOK-ACCESS-TOKEN-CHAR-FUNCTION-001 | `TDF.ServerInstagramOAuth.isUnsafeFacebookAccessTokenChar` | `character-set`, `bounded-above` | AUTH-SOCIAL-OAUTH-001 |
| AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-FACEBOOK-GRAPH-TEXT-CHAR-FUNCTION-001 | `TDF.ServerInstagramOAuth.isUnsafeFacebookGraphTextChar` | `character-set`, `bounded-above` | AUTH-SOCIAL-OAUTH-001 |
| AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-INSTAGRAM-USERNAME-CHAR-FUNCTION-001 | `TDF.ServerInstagramOAuth.isUnsafeInstagramUsernameChar` | `character-set`, `bounded-above` | AUTH-SOCIAL-OAUTH-001 |
| AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-INSTAGRAM-MEDIA-URL-CHAR-FUNCTION-001 | `TDF.ServerInstagramOAuth.isUnsafeInstagramMediaUrlChar` | `character-set`, `upper-range-whole` | AUTH-SOCIAL-OAUTH-001 |
| AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNQUOTED-SECRET-VALUE-END-FUNCTION-001 | `TDF.ServerInstagramOAuth.isUnquotedSecretValueEnd` | `character-set`, `bounded-above` | AUTH-SOCIAL-OAUTH-001 |
| OPS-SERVER-INTERNSHIPS-IS-UNSAFE-INTERN-TITLE-CHAR-FUNCTION-001 | `TDF.ServerInternships.isUnsafeInternTitleChar` | `character-set`, `bounded-above` | OPS-INTERN-SELF-001 |
| MEDIA-SERVER-LIVE-SESSIONS-IS-UNSAFE-LIVE-SESSION-BAND-NAME-CHAR-FUNCTION-001 | `TDF.ServerLiveSessions.isUnsafeLiveSessionBandNameChar` | `character-set`, `bounded-above` | MEDIA-PERSIST-001 |
| MEDIA-SERVER-LIVE-SESSIONS-IS-UNSAFE-LIVE-SESSION-TERMS-VERSION-CHAR-FUNCTION-001 | `TDF.ServerLiveSessions.isUnsafeLiveSessionTermsVersionChar` | `character-set`, `bounded-above` | MEDIA-PERSIST-001 |
| MEDIA-SERVER-LIVE-SESSIONS-IS-UNSAFE-RIDER-FILE-NAME-CHAR-FUNCTION-001 | `TDF.ServerLiveSessions.isUnsafeRiderFileNameChar` | `character-set`, `bounded-above` | MEDIA-PERSIST-001 |
| PROPOSAL-SERVER-PROPOSALS-IS-UNSAFE-PROPOSAL-INLINE-TEXT-CHAR-FUNCTION-001 | `TDF.ServerProposals.isUnsafeProposalInlineTextChar`, `TDF.ServerProposals.isHiddenProposalFormattingChar` | `character-set`, `bounded-above` | PROPOSAL-AUTHORING-001 |
| PROPOSAL-SERVER-PROPOSALS-IS-HIDDEN-PROPOSAL-FORMATTING-CHAR-FUNCTION-001 | `TDF.ServerProposals.isHiddenProposalFormattingChar` | `character-set`, `bounded-above` | PROPOSAL-AUTHORING-001 |
| AUTH-SERVER-RADIO-IS-UNSAFE-RADIO-TEXT-CHAR-FUNCTION-001 | `TDF.ServerRadio.isUnsafeRadioTextChar`, `TDF.ServerRadio.isHiddenRadioFormatChar` | `character-set`, `bounded-above` | AUTH-RADIO-001 |
| AUTH-SERVER-RADIO-IS-HIDDEN-RADIO-FORMAT-CHAR-FUNCTION-001 | `TDF.ServerRadio.isHiddenRadioFormatChar` | `character-set`, `bounded-above` | AUTH-RADIO-001 |
| EVT-SERVICES-EVENT-DISCOVERY-IS-UNSUPPORTED-PROVIDER-TEXT-CHAR-FUNCTION-001 | `TDF.Services.EventDiscovery.isUnsupportedProviderTextChar` | `character-set`, `bounded-above` | EVT-VENUE-DISCOVERY-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-IS-FACEBOOK-GRAPH-BEARER-TOKEN-ATOM-FUNCTION-001 | `TDF.Services.FacebookMessaging.isFacebookGraphBearerTokenAtom` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-IS-UNQUOTED-SECRET-VALUE-END-FUNCTION-001 | `TDF.Services.FacebookMessaging.isUnquotedSecretValueEnd` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-HEADER-VALUE-CHAR-FUNCTION-001 | `TDF.Services.FacebookMessaging.invalidHeaderValueChar` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-HIDDEN-HEADER-VALUE-CHAR-FUNCTION-001 | `TDF.Services.FacebookMessaging.invalidHiddenHeaderValueChar` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-FACEBOOK-RECIPIENT-ID-CHAR-FUNCTION-001 | `TDF.Services.FacebookMessaging.invalidFacebookRecipientIdChar` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-MESSAGE-BODY-FORMAT-CHAR-FUNCTION-001 | `TDF.Services.FacebookMessaging.invalidMessageBodyFormatChar` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-HEADER-VALUE-CHAR-FUNCTION-001 | `TDF.Services.InstagramMessaging.invalidHeaderValueChar` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-HEADER-TEXT-CHAR-FUNCTION-001 | `TDF.Services.InstagramMessaging.invalidHeaderTextChar` | `character-set`, `upper-range-whole` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-MESSAGE-BODY-FORMAT-CHAR-FUNCTION-001 | `TDF.Services.InstagramMessaging.invalidMessageBodyFormatChar` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-INSTAGRAM-MESSAGING-IS-INSTAGRAM-GRAPH-BEARER-TOKEN-ATOM-FUNCTION-001 | `TDF.Services.InstagramMessaging.isInstagramGraphBearerTokenAtom` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-INSTAGRAM-MESSAGING-IS-UNQUOTED-SECRET-VALUE-END-FUNCTION-001 | `TDF.Services.InstagramMessaging.isUnquotedSecretValueEnd` | `character-set`, `bounded-above` | MSG-STAFF-OUTBOUND-001 |
| SOCIAL-SERVICES-INSTAGRAM-SYNC-IS-HIDDEN-INSTAGRAM-FORMATTING-CHAR-FUNCTION-001 | `TDF.Services.InstagramSync.isHiddenInstagramFormattingChar` | `character-set`, `bounded-above` | SOCIAL-STAFF-TOOLS-001 |
| SOCIAL-SERVICES-LLM-CHAT-IS-API-ERROR-SECRET-ATOM-FUNCTION-001 | `TDF.Services.LlmChat.isApiErrorSecretAtom` | `character-set`, `bounded-above` | SOCIAL-STAFF-TOOLS-001 |
| SOCIAL-SERVICES-LLM-CHAT-IS-UNQUOTED-API-ERROR-SECRET-VALUE-END-FUNCTION-001 | `TDF.Services.LlmChat.isUnquotedApiErrorSecretValueEnd` | `character-set`, `bounded-above` | SOCIAL-STAFF-TOOLS-001 |
| MSG-WHATS-APP-CLIENT-INVALID-MESSAGE-BODY-FORMAT-CHAR-FUNCTION-001 | `TDF.WhatsApp.Client.invalidMessageBodyFormatChar` | `character-set`, `bounded-above` | MSG-ADMIN-WHATSAPP-001 |
| MSG-WHATS-APP-CLIENT-IS-UNSAFE-HEADER-CHAR-FUNCTION-001 | `TDF.WhatsApp.Client.isUnsafeHeaderChar`, `TDF.WhatsApp.Client.isWhitespaceOrControlChar`, `TDF.WhatsApp.Client.isHiddenFormattingChar` | `character-set`, `bounded-above` | MSG-ADMIN-WHATSAPP-001 |
| MSG-WHATS-APP-CLIENT-IS-WHITESPACE-OR-CONTROL-CHAR-FUNCTION-001 | `TDF.WhatsApp.Client.isWhitespaceOrControlChar` | `character-set`, `bounded-above` | MSG-ADMIN-WHATSAPP-001 |
| MSG-WHATS-APP-CLIENT-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001 | `TDF.WhatsApp.Client.isHiddenFormattingChar` | `character-set`, `bounded-above` | MSG-ADMIN-WHATSAPP-001 |
| AUTH-API-IS-UNSUPPORTED-TIDAL-AGENT-PROMPT-CHAR-FUNCTION-001 | `TDF.API.isUnsupportedTidalAgentPromptChar` | `character-set`, `bounded-above` | AUTH-RADIO-001 |
| INV-API-INVENTORY-IS-UNSAFE-UPLOAD-NAME-CHAR-FUNCTION-001 | `TDF.API.Inventory.isUnsafeUploadNameChar` | `character-set`, `bounded-above` | INV-QR-PUBLIC-001 |
| EVT-API-SOCIAL-EVENTS-API-IS-UNSAFE-UPLOAD-NAME-CHAR-FUNCTION-001 | `TDF.API.SocialEventsAPI.isUnsafeUploadNameChar` | `character-set`, `bounded-above` | EVT-TICKET-MANUAL-001 |
| AUTH-API-TYPES-IS-UNSAFE-MARKETPLACE-BUYER-NAME-CHAR-FUNCTION-001 | `TDF.API.Types.isUnsafeMarketplaceBuyerNameChar` | `character-set`, `bounded-above` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-UNSAFE-BAND-MEMBER-ROLE-CHAR-FUNCTION-001 | `TDF.API.Types.isUnsafeBandMemberRoleChar` | `character-set`, `bounded-above` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-UNSAFE-TIME-ENTRY-NOTES-CHAR-FUNCTION-001 | `TDF.API.Types.isUnsafeTimeEntryNotesChar` | `character-set`, `bounded-above` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-ASCII-HEX-DIGIT-FUNCTION-001 | `TDF.API.Types.isAsciiHexDigit` | `character-set`, `ascii-only` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-UNSAFE-ARTIST-TIP-TEXT-CHAR-FUNCTION-001 | `TDF.API.Types.isUnsafeArtistTipTextChar` | `character-set`, `bounded-above` | AUTH-WEBHOOK-001 |
| AUTH-AUTH-INVALID-RESOLVED-USERNAME-LABEL-CHAR-FUNCTION-001 | `TDF.Auth.invalidResolvedUsernameLabelChar` | `character-set`, `bounded-above` | AUTH-REGISTRY-001 |
| AUTH-AUTH-INVALID-AUTH-TOKEN-CHAR-FUNCTION-001 | `TDF.Auth.invalidAuthTokenChar` | `character-set`, `upper-range-whole` | AUTH-REGISTRY-001 |
| AUTH-PROFILES-ARTIST-IS-UNSAFE-ARTIST-PROFILE-URL-CHAR-FUNCTION-001 | `TDF.Profiles.Artist.isUnsafeArtistProfileUrlChar` | `character-set`, `bounded-above` | AUTH-ARTIST-INVITE-001 |
| AUTH-ROUTES-ACADEMY-IS-UNSAFE-ACADEMY-PLATFORM-CHAR-FUNCTION-001 | `TDF.Routes.Academy.isUnsafeAcademyPlatformChar` | `character-set`, `bounded-above` | AUTH-PUBLIC-001 |
| AUTH-ROUTES-ACADEMY-IS-UNSAFE-ACADEMY-REFERRAL-CODE-BLANK-CHAR-FUNCTION-001 | `TDF.Routes.Academy.isUnsafeAcademyReferralCodeBlankChar` | `character-set`, `bounded-above` | AUTH-PUBLIC-001 |
| SOCIAL-SERVER-SOCIAL-SYNC-IS-UNSUPPORTED-SOCIAL-SYNC-CAPTION-CHAR-FUNCTION-001 | `TDF.Server.SocialSync.isUnsupportedSocialSyncCaptionChar` | `character-set`, `bounded-above` | SOCIAL-STAFF-TOOLS-001 |
| ID-SERVER-ADMIN-IS-UNSUPPORTED-ADMIN-AUDIT-CHAR-FUNCTION-001 | `TDF.ServerAdmin.isUnsupportedAdminAuditChar` | `character-set`, `bounded-above` | ID-SESSION-001 |
| ID-SERVER-ADMIN-IS-UNSUPPORTED-ADMIN-WHATS-APP-MESSAGE-CHAR-FUNCTION-001 | `TDF.ServerAdmin.isUnsupportedAdminWhatsAppMessageChar` | `character-set`, `bounded-above` | ID-SESSION-001 |
| ID-SERVER-ADMIN-IS-UNSUPPORTED-BRAIN-ENTRY-BODY-CHAR-FUNCTION-001 | `TDF.ServerAdmin.isUnsupportedBrainEntryBodyChar` | `character-set`, `bounded-above` | ID-SESSION-001 |
| ID-SERVER-AUTH-INVALID-PASSWORD-CHANGE-AUTH-TOKEN-CHAR-FUNCTION-001 | `TDF.ServerAuth.invalidPasswordChangeAuthTokenChar` | `character-set`, `upper-range-whole` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-AUTH-INVALID-LOGIN-IDENTIFIER-CHAR-FUNCTION-001 | `TDF.ServerAuth.invalidLoginIdentifierChar` | `character-set`, `bounded-above` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-AUTH-INVALID-GOOGLE-SUBJECT-CHAR-FUNCTION-001 | `TDF.ServerAuth.invalidGoogleSubjectChar` | `character-set`, `upper-range-whole` | ID-ARTIST-CLAIM-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-CHECKOUT-SELECTOR-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafeCheckoutSelectorChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-CHECKOUT-TARGET-PARTY-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafeCheckoutTargetPartyChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-INVENTORY-TEXT-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafeInventoryTextChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-ROOM-NAME-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafeRoomNameChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-ASSET-SEARCH-QUERY-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafeAssetSearchQueryChar` | `character-set`, `bounded-above` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-UNSAFE-ASSET-QR-TOKEN-CHAR-FUNCTION-001 | `TDF.ServerExtra.isUnsafeAssetQrTokenChar` | `character-set`, `upper-range-whole` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-GRAPH-NODE-ID-ATOM-FUNCTION-001 | `TDF.ServerExtra.isGraphNodeIdAtom` | `character-set`, `ascii-only` | PRIV-WEBHOOK-001 |
| ART-SERVER-FAN-CLUB-INVALID-FAN-CLUB-INBOX-STATUS-CHAR-FUNCTION-001 | `TDF.ServerFanClub.invalidFanClubInboxStatusChar` | `character-set`, `bounded-above` | ART-PUBLIC-VISIBILITY-001 |
| AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-INSTAGRAM-MEDIA-TIMESTAMP-CHAR-FUNCTION-001 | `TDF.ServerInstagramOAuth.isUnsafeInstagramMediaTimestampChar` | `character-set`, `bounded-above` | AUTH-SOCIAL-OAUTH-001 |
| OPS-SERVER-INTERNSHIPS-IS-UNSAFE-INTERN-LONG-TEXT-CHAR-FUNCTION-001 | `TDF.ServerInternships.isUnsafeInternLongTextChar` | `character-set`, `bounded-above` | OPS-INTERN-SELF-001 |
| EVT-SERVICES-EVENT-DISCOVERY-IS-UNSUPPORTED-PROVIDER-MULTILINE-CHAR-FUNCTION-001 | `TDF.Services.EventDiscovery.isUnsupportedProviderMultilineChar` | `character-set`, `bounded-above` | EVT-VENUE-DISCOVERY-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-IS-GRAPH-NODE-ID-ATOM-FUNCTION-001 | `TDF.Services.FacebookMessaging.isGraphNodeIdAtom` | `character-set`, `ascii-only` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-INSTAGRAM-MESSAGING-IS-GRAPH-NODE-ID-ATOM-FUNCTION-001 | `TDF.Services.InstagramMessaging.isGraphNodeIdAtom` | `character-set`, `ascii-only` | MSG-STAFF-OUTBOUND-001 |
| SOCIAL-SERVICES-INSTAGRAM-SYNC-IS-UNSUPPORTED-INSTAGRAM-MEDIA-CAPTION-CHAR-FUNCTION-001 | `TDF.Services.InstagramSync.isUnsupportedInstagramMediaCaptionChar` | `character-set`, `bounded-above` | SOCIAL-STAFF-TOOLS-001 |
| SOCIAL-SERVICES-LLM-CHAT-INVALID-MODEL-REPLY-CHAR-FUNCTION-001 | `TDF.Services.LlmChat.invalidModelReplyChar` | `character-set`, `bounded-above` | SOCIAL-STAFF-TOOLS-001 |
| PRIV-TRIALS-SERVER-IS-UNSAFE-PHONE-CHAR-FUNCTION-001 | `TDF.Trials.Server.isUnsafePhoneChar` | `character-set`, `bounded-above` | PRIV-RAG-001 |
| PRIV-TRIALS-SERVER-INVALID-PUBLIC-TEXT-CHAR-FUNCTION-001 | `TDF.Trials.Server.invalidPublicTextChar` | `character-set`, `bounded-above` | PRIV-RAG-001 |
| MSG-WHATS-APP-HISTORY-IS-UNSAFE-STORED-WHATS-APP-EXTERNAL-ID-CHAR-FUNCTION-001 | `TDF.WhatsApp.History.isUnsafeStoredWhatsAppExternalIdChar` | `character-set`, `bounded-above` | MSG-WHATSAPP-REDELIVERY-001 |
| AUTH-API-TYPES-IS-VALID-MARKETPLACE-EMAIL-DOMAIN-LABEL-FUNCTION-001 | `TDF.API.Types.isValidMarketplaceEmailDomainLabel`, `TDF.API.Types.isAsciiDigitChar`, `TDF.API.Types.isValidMarketplaceEmailDomainChar` | `accepted-texts`, `length-range` | AUTH-WEBHOOK-001 |
| AUTH-API-TYPES-IS-VALID-PAY-PAL-CAPTURE-PAYPAL-ID-FUNCTION-001 | `TDF.API.Types.isValidPayPalCapturePaypalId`, `TDF.API.Types.isPayPalCapturePaypalIdChar`, `TDF.API.Types.isAsciiDigitChar`, `TDF.API.Types.isPayPalCapturePaypalIdAtom` | `accepted-texts`, `length-range` | AUTH-WEBHOOK-001 |
| PRIV-API-WHATS-APP-IS-ENROLLMENT-COMMAND-TOKEN-FUNCTION-001 | `TDF.API.WhatsApp.isEnrollmentCommandToken` | `accepted-texts`, `length-range` | PRIV-WHATSAPP-001 |
| PRIV-API-WHATS-APP-IS-VALID-DOMAIN-LABEL-FUNCTION-001 | `TDF.API.WhatsApp.isValidDomainLabel`, `TDF.API.WhatsApp.isValidDomainChar`, `TDF.API.WhatsApp.maxLeadCompletionEmailDomainLabelChars` | `accepted-texts`, `length-range` | PRIV-WHATSAPP-001 |
| PRIV-API-WHATS-APP-IS-VALID-LEAD-COMPLETION-TOKEN-FUNCTION-001 | `TDF.API.WhatsApp.isValidLeadCompletionToken`, `TDF.API.WhatsApp.isValidLeadCompletionTokenChar`, `TDF.API.WhatsApp.leadCompletionTokenLength` | `accepted-texts`, `length-range` | PRIV-WHATSAPP-001 |
| PAY-COMMERCE-CHECKOUT-STORE-VALID-PROVIDER-REFERENCE-FUNCTION-001 | `TDF.Commerce.CheckoutStore.validProviderReference` | `required-character` | PAY-CHECKOUT-001 |
| PAY-COMMERCE-DOMO-REFUND-STORE-VALID-REFERENCE-FUNCTION-001 | `TDF.Commerce.DomoRefundStore.validReference` | `accepted-texts`, `length-range` | PAY-DOMO-CANCEL-001 |
| PAY-COMMERCE-PAYMENT-INTENT-STORE-VALID-IDEMPOTENCY-KEY-FUNCTION-001 | `TDF.Commerce.PaymentIntentStore.validIdempotencyKey` | `accepted-texts`, `length-range` | PAY-INTENT-EXPIRY-001 |
| PAY-COMMERCE-PAYMENT-INTENT-STORE-VALID-CORRELATION-ID-FUNCTION-001 | `TDF.Commerce.PaymentIntentStore.validCorrelationId` | `accepted-texts`, `length-range` | PAY-INTENT-EXPIRY-001 |
| MKT-COMMERCE-PROVIDER-ADAPTER-VALID-PROVIDER-IDENTIFIER-FUNCTION-001 | `TDF.Commerce.ProviderAdapter.validProviderIdentifier` | `accepted-texts`, `length-range` | MKT-AGREEMENT-PAYMENT-001 |
| EVT-COMMERCE-PROVIDER-EVENT-STORE-VALID-ENCRYPTION-KEY-FUNCTION-001 | `TDF.Commerce.ProviderEventStore.validEncryptionKey` | `length-range`, `required-character` | EVT-TICKET-001 |
| EVT-COMMERCE-PROVIDER-EVENT-STORE-VALID-EVENT-TYPE-FUNCTION-001 | `TDF.Commerce.ProviderEventStore.validEventType` | `required-character` | EVT-TICKET-001 |
| PAY-COMMERCE-PROVIDER-EXECUTION-STORE-VALID-IDEMPOTENCY-KEY-FUNCTION-001 | `TDF.Commerce.ProviderExecutionStore.validIdempotencyKey` | `accepted-texts`, `length-range` | PAY-RETRY-001 |
| PAY-COMMERCE-PROVIDER-EXECUTION-STORE-VALID-PROVIDER-REFERENCE-FUNCTION-001 | `TDF.Commerce.ProviderExecutionStore.validProviderReference` | `accepted-texts`, `length-range` | PAY-RETRY-001 |
| PAY-COMMERCE-PROVIDER-EXECUTION-STORE-VALID-ENCRYPTION-KEY-FUNCTION-001 | `TDF.Commerce.ProviderExecutionStore.validEncryptionKey` | `length-range`, `required-character` | PAY-RETRY-001 |
| REF-COMMERCE-REFUND-STORE-VALID-IDEMPOTENCY-KEY-FUNCTION-001 | `TDF.Commerce.RefundStore.validIdempotencyKey` | `length-range`, `required-character` | REF-RECOVERY-001 |
| REF-COMMERCE-REFUND-STORE-VALID-PROVIDER-REFERENCE-FUNCTION-001 | `TDF.Commerce.RefundStore.validProviderReference` | `required-character` | REF-RECOVERY-001 |
| AUTH-CONFIG-VALID-EMAIL-PART-FUNCTION-001 | `TDF.Config.validEmailPart` | `accepted-texts`, `length-range` | AUTH-CORS-001 |
| AUTH-CONFIG-VALID-DOMAIN-LABEL-FUNCTION-001 | `TDF.Config.validDomainLabel` | `accepted-texts`, `length-range` | AUTH-CORS-001 |
| CONTRACT-CONTRACTS-SERVER-IS-VALID-CONTRACT-EMAIL-DOMAIN-LABEL-FUNCTION-001 | `TDF.Contracts.Server.isValidContractEmailDomainLabel`, `TDF.Contracts.Server.isValidContractEmailDomainChar` | `accepted-texts`, `length-range` | CONTRACT-STORE-001 |
| CONTRACT-CONTRACTS-SERVER-IS-VALID-CONTRACT-EMAIL-FINAL-DOMAIN-LABEL-FUNCTION-001 | `TDF.Contracts.Server.isValidContractEmailFinalDomainLabel` | `accepted-texts`, `length-range` | CONTRACT-STORE-001 |
| PRIV-COURSES-PUBLIC-METADATA-IS-VALID-NORMALIZED-COURSE-SLUG-FUNCTION-001 | `TDF.Courses.PublicMetadata.isValidNormalizedCourseSlug` | `accepted-texts`, `length-range` | PRIV-RAG-001 |
| MEDIA-MUSIC-RELEASE-CONTENT-VALIDATION-VALID-TERRITORY-FUNCTION-001 | `TDF.MusicRelease.ContentValidation.validTerritory` | `accepted-texts`, `length-range` | MEDIA-MUSIC-RELEASE-001 |
| MEDIA-MUSIC-RELEASE-STORAGE-S3-VALID-UPLOAD-ID-FUNCTION-001 | `TDF.MusicRelease.Storage.S3.validUploadId` | `accepted-texts`, `length-range` | MEDIA-MUSIC-ASSET-001 |
| PRIV-PUBLIC-URL-IS-VALID-EMAIL-DOMAIN-LABEL-FUNCTION-001 | `TDF.PublicUrl.isValidEmailDomainLabel`, `TDF.PublicUrl.isValidEmailDomainChar`, `TDF.PublicUrl.maxPublicEmailDomainLabelChars` | `accepted-texts`, `length-range` | PRIV-RAG-001 |
| AUTH-ROUTES-ACADEMY-IS-VALID-ACADEMY-EMAIL-DOMAIN-LABEL-FUNCTION-001 | `TDF.Routes.Academy.isValidAcademyEmailDomainLabel`, `TDF.Routes.Academy.isValidAcademyEmailDomainChar`, `TDF.Routes.Academy.maxAcademyEmailDomainLabelChars` | `accepted-texts`, `length-range` | AUTH-PUBLIC-001 |
| PAY-SERVER-EVENT-TICKET-CHECKOUT-TICKET-CHECKOUT-AWAITS-PAYMENT-FUNCTION-001 | `TDF.Server.EventTicketCheckout.ticketCheckoutAwaitsPayment` | `accepted-texts`, `length-range` | PAY-RETRY-001 |
| MEDIA-SERVER-MUSIC-RELEASE-UPLOAD-VALID-SHA256-FUNCTION-001 | `TDF.Server.MusicReleaseUpload.validSha256` | `accepted-texts`, `length-range` | MEDIA-MUSIC-ASSET-001 |
| MEDIA-SERVER-MUSIC-RELEASE-UPLOAD-VALID-ETAG-FUNCTION-001 | `TDF.Server.MusicReleaseUpload.validEtag` | `accepted-texts`, `length-range` | MEDIA-MUSIC-ASSET-001 |
| PAY-SERVER-SERVICE-STOREFRONT-IS-DATAFAST-CHECKOUT-CREATION-SUCCESS-FUNCTION-001 | `TDF.Server.ServiceStorefront.isDatafastCheckoutCreationSuccess` | `fixed-part` | PAY-RETRY-001 |
| ID-SERVER-ADMIN-IS-VALID-ADMIN-EMAIL-DOMAIN-LABEL-FUNCTION-001 | `TDF.ServerAdmin.isValidAdminEmailDomainLabel`, `TDF.ServerAdmin.isValidAdminEmailDomainChar`, `TDF.ServerAdmin.maxAdminEmailDomainLabelChars` | `accepted-texts`, `length-range` | ID-SESSION-001 |
| ID-SERVER-AUTH-IS-VALID-AUTH-DOMAIN-LABEL-FUNCTION-001 | `TDF.ServerAuth.isValidAuthDomainLabel`, `TDF.ServerAuth.isValidAuthDomainChar`, `TDF.ServerAuth.maxAuthEmailDomainLabelChars` | `accepted-texts`, `length-range` | ID-ARTIST-CLAIM-001 |
| PRIV-SERVER-EXTRA-IS-VALID-CHECKOUT-HOLDER-DOMAIN-LABEL-FUNCTION-001 | `TDF.ServerExtra.isValidCheckoutHolderDomainLabel`, `TDF.ServerExtra.isValidCheckoutHolderDomainChar`, `TDF.ServerExtra.maxCheckoutHolderEmailDomainLabelChars` | `accepted-texts`, `length-range` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-IS-VALID-ASSET-PHOTO-PATH-SEGMENT-FUNCTION-001 | `TDF.ServerExtra.isValidAssetPhotoPathSegment`, `TDF.ServerExtra.isValidAssetPhotoPathChar` | `accepted-texts`, `length-range` | PRIV-WEBHOOK-001 |
| MEDIA-SERVER-FEEDBACK-IS-VALID-DOMAIN-LABEL-FUNCTION-001 | `TDF.ServerFeedback.isValidDomainLabel`, `TDF.ServerFeedback.isValidDomainChar`, `TDF.ServerFeedback.maxFeedbackEmailDomainLabelChars` | `accepted-texts`, `length-range` | MEDIA-PERSIST-001 |
| AUTH-SERVER-INSTAGRAM-O-AUTH-HAS-AMBIGUOUS-INSTAGRAM-USERNAME-DOTS-FUNCTION-001 | `TDF.ServerInstagramOAuth.hasAmbiguousInstagramUsernameDots` | `fixed-part` | AUTH-SOCIAL-OAUTH-001 |
| PROPOSAL-SERVER-PROPOSALS-IS-VALID-PROPOSAL-DOMAIN-LABEL-FUNCTION-001 | `TDF.ServerProposals.isValidProposalDomainLabel`, `TDF.ServerProposals.isValidProposalDomainChar`, `TDF.ServerProposals.maxProposalEmailDomainLabelLength` | `accepted-texts`, `length-range` | PROPOSAL-AUTHORING-001 |
| PROPOSAL-SERVER-PROPOSALS-IS-SAFE-TEMPLATE-KEY-FUNCTION-001 | `TDF.ServerProposals.isSafeTemplateKey` | `accepted-texts`, `characters` | PROPOSAL-AUTHORING-001 |
| EVT-SERVICES-EVENT-DISCOVERY-LINKED-DATA-IS-SITEMAP-DOCUMENT-FUNCTION-001 | `TDF.Services.EventDiscoveryLinkedData.isSitemapDocument` | `length-range` | EVT-VENUE-DISCOVERY-001 |
| MEDIA-STORAGE-VAULT-VALID-PROVIDER-TOKEN-FUNCTION-001 | `TDF.StorageVault.validProviderToken` | `accepted-texts`, `length-range` | MEDIA-STORAGE-WRITES-001 |
| PRIV-TRIALS-SERVER-IS-VALID-EMAIL-DOMAIN-LABEL-FUNCTION-001 | `TDF.Trials.Server.isValidEmailDomainLabel`, `TDF.Trials.Server.isValidEmailDomainChar`, `TDF.Trials.Server.maxPublicEmailDomainLabelChars` | `accepted-texts`, `length-range` | PRIV-RAG-001 |
| AUTH-API-INSTAGRAM-O-AUTH-NON-EMPTY-TEXT-FUNCTION-001 | `TDF.API.InstagramOAuth.nonEmptyText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | AUTH-SOCIAL-OAUTH-001 |
| AUTH-API-NORMALIZE-OPTIONAL-REQUEST-TEXT-FUNCTION-001 | `TDF.API.normalizeOptionalRequestText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | AUTH-RADIO-001 |
| AUTH-API-TYPES-NORMALIZE-MARKETPLACE-OPTIONAL-FIELD-FUNCTION-001 | `TDF.API.Types.normalizeMarketplaceOptionalField` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | AUTH-WEBHOOK-001 |
| ART-ARTISTS-ENRICHMENT-NON-BLANK-FUNCTION-001 | `TDF.Artists.Enrichment.nonBlank` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | ART-ENRICH-IDENTITY-001 |
| ART-ARTISTS-ENRICHMENT-SIGNAL-BUCKET-FUNCTION-001 | `TDF.Artists.Enrichment.signalBucket` | `case-1`, `case-2`, `case-3`, `case-4`, `case-5`, `case-6`, `case-7`, `case-8`, `case-9`, `case-10`, `case-11`, `case-12`, `case-13`, `case-14`, `case-15`, `case-16`, `case-17`, `case-18`, `case-19`, `case-20` | ART-ENRICH-IDENTITY-001 |
| PRIV-CAMPAIGN-AUTOMATION-NON-EMPTY-TEXT-FUNCTION-001 | `TDF.CampaignAutomation.nonEmptyText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | PRIV-WHATSAPP-001 |
| PAY-COMMERCE-CHECKOUT-STORE-NORMALIZE-CURRENCY-FUNCTION-001 | `TDF.Commerce.CheckoutStore.normalizeCurrency` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | PAY-CHECKOUT-001 |
| PAY-COMMERCE-PAYMENT-INTENT-STORE-NORMALIZED-CURRENCY-FUNCTION-001 | `TDF.Commerce.PaymentIntentStore.normalizedCurrency` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | PAY-INTENT-EXPIRY-001 |
| STORE-COMMERCE-PAYPAL-WEBHOOK-IS-PROVIDER-REFERENCE-FUNCTION-001 | `TDF.Commerce.PaypalWebhook.isProviderReference` | `accepted-texts`, `length-range` | STORE-PAYPAL-WEBHOOK-001 |
| STORE-COMMERCE-PAYPAL-WEBHOOK-VALID-PAYPAL-EVENT-TYPE-FUNCTION-001 | `TDF.Commerce.PaypalWebhook.validPaypalEventType` | `accepted-texts`, `length-range` | STORE-PAYPAL-WEBHOOK-001 |
| MKT-COMMERCE-PROVIDER-ADAPTER-NORMALIZED-CURRENCY-FUNCTION-001 | `TDF.Commerce.ProviderAdapter.normalizedCurrency` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | MKT-AGREEMENT-PAYMENT-001 |
| PAY-COMMERCE-PROVIDER-ADAPTER-PLACE-TO-PAY-VALID-HTTPS-URL-FUNCTION-001 | `TDF.Commerce.ProviderAdapter.PlaceToPay.validHttpsUrl` | `length-range` | PAY-ADAPTER-BINDING-001 |
| MKT-COMMERCE-PROVIDER-CAPABILITIES-NORMALIZE-CURRENCY-FUNCTION-001 | `TDF.Commerce.ProviderCapabilities.normalizeCurrency` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | MKT-AGREEMENT-PAYMENT-001 |
| MKT-COMMERCE-PROVIDER-CAPABILITIES-NORMALIZED-FUNCTION-001 | `TDF.Commerce.ProviderCapabilities.normalized` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | MKT-AGREEMENT-PAYMENT-001 |
| MKT-COMMERCE-PROVIDER-CAPABILITIES-PRODUCT-FLOW-FROM-TEXT-FUNCTION-001 | `TDF.Commerce.ProviderCapabilities.productFlowFromText`, `TDF.Commerce.ProviderCapabilities.normalized` | `case-1`, `case-2`, `case-3`, `case-4`, `case-5`, `case-6`, `case-7`, `case-8`, `other-texts` | MKT-AGREEMENT-PAYMENT-001 |
| REF-COMMERCE-REFUND-STORE-NORMALIZE-CURRENCY-FUNCTION-001 | `TDF.Commerce.RefundStore.normalizeCurrency` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | REF-RECOVERY-001 |
| AUTH-CONFIG-IS-VALID-CONNECTION-SSL-MODE-FUNCTION-001 | `TDF.Config.isValidConnectionSslMode` | `length-range`, `required-character` | AUTH-CORS-001 |
| AUTH-CONFIG-NON-EMPTY-FUNCTION-001 | `TDF.Config.nonEmpty` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | AUTH-CORS-001 |
| COURSE-COURSES-METADATA-NORMALIZE-SLUG-FUNCTION-001 | `TDF.Courses.Metadata.normalizeSlug` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | COURSE-ENROLL-001 |
| PRIV-COURSES-PRODUCTION-NORMALIZE-LOCALE-FUNCTION-001 | `TDF.Courses.Production.normalizeLocale` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result` | PRIV-RAG-001 |
| PRIV-COURSES-PUBLIC-METADATA-CLEAN-OPTIONAL-FUNCTION-001 | `TDF.Courses.PublicMetadata.cleanOptional` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | PRIV-RAG-001 |
| AUTH-CRON-BUILD-SUMMARY-FUNCTION-001 | `TDF.Cron.buildSummary` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text` | AUTH-SOCIAL-OAUTH-001 |
| AUTH-CRON-NON-EMPTY-TEXT-FUNCTION-001 | `TDF.Cron.nonEmptyText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | AUTH-SOCIAL-OAUTH-001 |
| AUTH-CRON-NORMALIZE-HANDLE-FUNCTION-001 | `TDF.Cron.normalizeHandle` | `part-of-the-text`, `dropped-characters`, `result-text` | AUTH-SOCIAL-OAUTH-001 |
| EVT-INVOICE-DATIL-PAYMENT-MEDIUM-FUNCTION-001 | `TDF.Invoice.Datil.paymentMedium` | `case-1`, `case-2`, `other-texts` | EVT-TICKET-INVOICE-001 |
| OPS-OPERATIONS-TYPES-PARSE-WORK-PRIORITY-FUNCTION-001 | `TDF.Operations.Types.parseWorkPriority` | `case-1`, `case-2`, `case-3`, `case-4`, `other-texts` | OPS-COMMAND-001 |
| OPS-OPERATIONS-TYPES-PARSE-WORK-STATUS-FUNCTION-001 | `TDF.Operations.Types.parseWorkStatus` | `case-1`, `case-2`, `case-3`, `case-4`, `case-5`, `case-6`, `case-7`, `other-texts` | OPS-COMMAND-001 |
| AUTH-RAG-STORE-NON-EMPTY-FUNCTION-001 | `TDF.RagStore.nonEmpty` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | AUTH-BOOK-001 |
| ID-SEED-NORMALIZE-EMAIL-FUNCTION-001 | `TDF.Seed.normalizeEmail` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | ID-SESSION-004 |
| ID-SEED-YOUTUBE-THUMBNAIL-URL-FUNCTION-001 | `TDF.Seed.youtubeThumbnailUrl` | `every-text` | ID-SESSION-004 |
| ID-SERVER-ADMIN-NORMALISE-CATEGORY-FUNCTION-001 | `TDF.ServerAdmin.normaliseCategory` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | ID-SESSION-001 |
| ID-SERVER-ADMIN-NORMALISE-TEXT-FUNCTION-001 | `TDF.ServerAdmin.normaliseText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | ID-SESSION-001 |
| ID-SERVER-AUTH-CLEAN-OPTIONAL-FUNCTION-001 | `TDF.ServerAuth.cleanOptional` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-AUTH-PROVIDER-ACCOUNT-EMAIL-IN-USE-ERROR-FUNCTION-001 | `TDF.ServerAuth.providerAccountEmailInUseError` | `every-text` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-AUTH-STRIP-OUTER-ASCII-SPACES-FUNCTION-001 | `TDF.ServerAuth.stripOuterAsciiSpaces` | `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | ID-ARTIST-CLAIM-001 |
| REC-SERVER-CATALOG-NON-EMPTY-FUNCTION-001 | `TDF.Server.Catalog.nonEmpty` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | REC-CATALOG-001 |
| REC-SERVER-CATALOG-UUID-TEXT-EXPR-FUNCTION-001 | `TDF.Server.Catalog.uuidTextExpr` | `case-1`, `case-2` | REC-CATALOG-001 |
| PAY-SERVER-COMMERCE-OPERATIONS-PROVIDER-QUERY-OUTCOME-FUNCTION-001 | `TDF.Server.CommerceOperations.providerQueryOutcome` | `case-1`, `case-2`, `case-3`, `case-4`, `case-5`, `case-6`, `case-7`, `case-8`, `case-9`, `case-10`, `case-11`, `case-12`, `case-13`, `other-texts` | PAY-MUSIC-OUTCOME-001 |
| REC-SERVER-DDEX-NON-EMPTY-FUNCTION-001 | `TDF.Server.DDEX.nonEmpty` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | REC-DDEX-001 |
| ID-SERVER-DIRECTORY-ACTIVE-OFFER-SQL-FUNCTION-001 | `TDF.Server.Directory.activeOfferSql` | `every-text` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-DIRECTORY-CLEAN-OPTIONAL-TEXT-FUNCTION-001 | `TDF.Server.Directory.cleanOptionalText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-DIRECTORY-FAVORITE-TARGET-ELIGIBILITY-SQL-FUNCTION-001 | `TDF.Server.Directory.favoriteTargetEligibilitySql` | `case-1`, `case-2`, `case-3`, `case-4`, `other-texts` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-DIRECTORY-NORMALIZE-OPTIONAL-FUNCTION-001 | `TDF.Server.Directory.normalizeOptional` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | ID-ARTIST-CLAIM-001 |
| ID-SERVER-DIRECTORY-SAFE-STORED-PROFILE-URL-SQL-FUNCTION-001 | `TDF.Server.Directory.safeStoredProfileUrlSql` | `every-text` | ID-ARTIST-CLAIM-001 |
| PRIV-SERVER-EXTRA-NON-EMPTY-TEXT-FUNCTION-001 | `TDF.ServerExtra.nonEmptyText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-NORMALIZE-ASSET-SEARCH-QUERY-FUNCTION-001 | `TDF.ServerExtra.normalizeAssetSearchQuery` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-NORMALIZE-OPTIONAL-TEXT-FIELD-FUNCTION-001 | `TDF.ServerExtra.normalizeOptionalTextField` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | PRIV-WEBHOOK-001 |
| PRIV-SERVER-EXTRA-STRIP-NON-EMPTY-TEXT-FUNCTION-001 | `TDF.ServerExtra.stripNonEmptyText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | PRIV-WEBHOOK-001 |
| MEDIA-SERVER-FEEDBACK-NORMALIZE-OPTIONAL-FEEDBACK-TEXT-FUNCTION-001 | `TDF.ServerFeedback.normalizeOptionalFeedbackText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | MEDIA-PERSIST-001 |
| MEDIA-SERVER-LIVE-SESSIONS-LIVE-SESSION-MUSICIAN-PARTY-NOTES-FUNCTION-001 | `TDF.ServerLiveSessions.liveSessionMusicianPartyNotes` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | MEDIA-PERSIST-001 |
| PAY-SERVER-MERCH-NON-BLANK-FUNCTION-001 | `TDF.Server.Merch.nonBlank` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | PAY-CHECKOUT-003 |
| PROPOSAL-SERVER-PROPOSALS-CANONICAL-TEMPLATE-KEY-FUNCTION-001 | `TDF.ServerProposals.canonicalTemplateKey` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | PROPOSAL-AUTHORING-001 |
| PROPOSAL-SERVER-PROPOSALS-NORMALIZE-PROPOSAL-STATUS-FUNCTION-001 | `TDF.ServerProposals.normalizeProposalStatus` | `case-1`, `case-2`, `other-texts` | PROPOSAL-AUTHORING-001 |
| PROPOSAL-SERVER-PROPOSALS-NORMALIZE-TEXT-FUNCTION-001 | `TDF.ServerProposals.normalizeText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | PROPOSAL-AUTHORING-001 |
| AUTH-SERVER-RADIO-FACET-COUNTS-FUNCTION-001 | `TDF.ServerRadio.facetCounts` | `every-text` | AUTH-RADIO-001 |
| WEB-SERVER-REVIEWS-MARKETPLACE-LISTING-PUBLIC-CLAUSE-FUNCTION-001 | `TDF.Server.Reviews.marketplaceListingPublicClause` | `every-text` | WEB-CONTENT-001 |
| SOCIAL-SERVER-SOCIAL-SYNC-BUILD-SUMMARY-FUNCTION-001 | `TDF.Server.SocialSync.buildSummary` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text` | SOCIAL-STAFF-TOOLS-001 |
| SOCIAL-SERVER-SOCIAL-SYNC-NON-EMPTY-TEXT-FUNCTION-001 | `TDF.Server.SocialSync.nonEmptyText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | SOCIAL-STAFF-TOOLS-001 |
| SOCIAL-SERVER-SOCIAL-SYNC-NORMALIZE-PLATFORM-FUNCTION-001 | `TDF.Server.SocialSync.normalizePlatform` | `part-of-the-text`, `dropped-characters`, `result-text`, `converted-result`, `settled-result`, `only-such-part` | SOCIAL-STAFF-TOOLS-001 |
| EVT-SERVICES-EVENT-DISCOVERY-PUBLICATION-IS-DRAFT-SOURCE-STATUS-FUNCTION-001 | `TDF.Services.EventDiscoveryPublication.isDraftSourceStatus` | `length-range`, `required-character` | EVT-RESEARCH-001 |
| EVT-SERVICES-EVENT-LOGISTICS-ROUTES-GOOGLE-TRAVEL-MODE-FUNCTION-001 | `TDF.Services.EventLogisticsRoutes.googleTravelMode` | `case-1`, `case-2`, `case-3`, `case-4`, `other-texts` | EVT-LOGISTICS-001 |
| MSG-SERVICES-FACEBOOK-MESSAGING-NON-EMPTY-TEXT-FUNCTION-001 | `TDF.Services.FacebookMessaging.nonEmptyText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | MSG-STAFF-OUTBOUND-001 |
| MSG-SERVICES-INSTAGRAM-MESSAGING-NON-EMPTY-TEXT-FUNCTION-001 | `TDF.Services.InstagramMessaging.nonEmptyText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | MSG-STAFF-OUTBOUND-001 |
| SOCIAL-SERVICES-LLM-CHAT-NON-EMPTY-TEXT-FUNCTION-001 | `TDF.Services.LlmChat.nonEmptyText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | SOCIAL-STAFF-TOOLS-001 |
| PRIV-TRIALS-SERVER-NORMALIZE-CLASS-SESSION-STATUS-FILTER-FUNCTION-001 | `TDF.Trials.Server.normalizeClassSessionStatusFilter` | `case-1`, `case-2`, `case-3`, `case-4`, `other-texts` | PRIV-RAG-001 |
| GROWTH-USER-ACTIVITY-CLEAN-DISPLAY-NAME-FUNCTION-001 | `TDF.UserActivity.cleanDisplayName` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | GROWTH-DASHBOARD-001 |
| MSG-WHATS-APP-HISTORY-CLEAN-MAYBE-TEXT-FUNCTION-001 | `TDF.WhatsApp.History.cleanMaybeText` | `present-when`, `part-of-the-text`, `dropped-characters`, `result-text`, `only-such-part` | MSG-WHATSAPP-REDELIVERY-001 |
| MSG-WHATS-APP-HISTORY-IS-WHATS-APP-TEMPLATE-PLACEHOLDER-FUNCTION-001 | `TDF.WhatsApp.History.isWhatsAppTemplatePlaceholder` | `fixed-part` | MSG-WHATSAPP-REDELIVERY-001 |
| AUTH-AUTH-MODULE-NAME-FUNCTION-001 | `TDF.Auth.moduleName` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `distinct-texts` | AUTH-REGISTRY-001 |
| AUTH-AUTH-MODULE-REGISTRY-CODE-FUNCTION-001 | `TDF.Auth.moduleRegistryCode` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `distinct-texts` | AUTH-REGISTRY-001 |
| AUTH-AUTH-THROTTLE-AUTH-THROTTLE-SCOPE-TEXT-FUNCTION-001 | `TDF.Auth.Throttle.authThrottleScopeText` | `value-1`, `value-2`, `value-3`, `distinct-texts` | AUTH-CREDENTIAL-INTAKE-001 |
| PAY-COMMERCE-CHECKOUT-STORE-CHECKOUT-ENVIRONMENT-TEXT-FUNCTION-001 | `TDF.Commerce.CheckoutStore.checkoutEnvironmentText` | `value-1`, `value-2`, `distinct-texts` | PAY-CHECKOUT-001 |
| PAY-COMMERCE-CHECKOUT-STORE-PAYMENT-ATTEMPT-STAGE-TEXT-FUNCTION-001 | `TDF.Commerce.CheckoutStore.paymentAttemptStageText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `distinct-texts` | PAY-CHECKOUT-001 |
| PAY-COMMERCE-CHECKOUT-STORE-PAYMENT-OPERATION-TEXT-FUNCTION-001 | `TDF.Commerce.CheckoutStore.paymentOperationText` | `value-1`, `value-2`, `value-3`, `value-4`, `distinct-texts` | PAY-CHECKOUT-001 |
| PAY-COMMERCE-CHECKOUT-STORE-PAYMENT-PROVIDER-TEXT-FUNCTION-001 | `TDF.Commerce.CheckoutStore.paymentProviderText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `value-9`, `distinct-texts` | PAY-CHECKOUT-001 |
| PAY-COMMERCE-COURSE-CHECKOUT-COURSE-ENROLLMENT-STATE-TEXT-FUNCTION-001 | `TDF.Commerce.CourseCheckout.courseEnrollmentStateText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `distinct-texts` | PAY-COURSE-PRICE-001 |
| PAY-COMMERCE-DOMO-QUOTES-DOMO-QUOTE-STATE-TEXT-FUNCTION-001 | `TDF.Commerce.DomoQuotes.domoQuoteStateText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `value-9`, `value-10`, `value-11`, `distinct-texts` | PAY-DOMO-QUOTE-001 |
| EVT-COMMERCE-EVENT-TICKETS-TICKET-FULFILLMENT-STATE-TEXT-FUNCTION-001 | `TDF.Commerce.EventTickets.ticketFulfillmentStateText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `distinct-texts` | EVT-TICKET-001 |
| MKT-COMMERCE-MARKETPLACE-OPERATIONS-MARKETPLACE-CUSTOMER-REQUEST-KIND-TEXT-FUNCTION-001 | `TDF.Commerce.MarketplaceOperations.marketplaceCustomerRequestKindText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `distinct-texts` | MKT-BUYER-REQUESTS-001 |
| MKT-COMMERCE-MARKETPLACE-OPERATIONS-MARKETPLACE-CUSTOMER-REQUEST-STATUS-TEXT-FUNCTION-001 | `TDF.Commerce.MarketplaceOperations.marketplaceCustomerRequestStatusText` | `value-1`, `value-2`, `value-3`, `value-4`, `distinct-texts` | MKT-BUYER-REQUESTS-001 |
| MKT-COMMERCE-MARKETPLACE-OPERATIONS-MARKETPLACE-DEPOSIT-SETTLEMENT-METHOD-TEXT-FUNCTION-001 | `TDF.Commerce.MarketplaceOperations.marketplaceDepositSettlementMethodText` | `value-1`, `value-2`, `value-3`, `value-4`, `distinct-texts` | MKT-BUYER-REQUESTS-001 |
| MKT-COMMERCE-MARKETPLACE-RENTALS-MARKETPLACE-DEPOSIT-STATE-TEXT-FUNCTION-001 | `TDF.Commerce.MarketplaceRentals.marketplaceDepositStateText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `value-9`, `value-10`, `distinct-texts` | MKT-OPS-ORDERS-001 |
| MKT-COMMERCE-MARKETPLACE-RENTALS-MARKETPLACE-RENTAL-STATE-TEXT-FUNCTION-001 | `TDF.Commerce.MarketplaceRentals.marketplaceRentalStateText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `value-9`, `value-10`, `value-11`, `value-12`, `value-13`, `value-14`, `value-15`, `distinct-texts` | MKT-OPS-ORDERS-001 |
| MKT-COMMERCE-MARKETPLACE-SALES-MARKETPLACE-FULFILLMENT-METHOD-TEXT-FUNCTION-001 | `TDF.Commerce.MarketplaceSales.marketplaceFulfillmentMethodText` | `value-1`, `value-2`, `value-3`, `distinct-texts` | MKT-OPS-ORDERS-001 |
| MKT-COMMERCE-MARKETPLACE-SALES-MARKETPLACE-FULFILLMENT-STATE-TEXT-FUNCTION-001 | `TDF.Commerce.MarketplaceSales.marketplaceFulfillmentStateText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `value-9`, `value-10`, `value-11`, `value-12`, `value-13`, `value-14`, `distinct-texts` | MKT-OPS-ORDERS-001 |
| MKT-COMMERCE-MERCH-PROCESSOR-FEE-PROCESSOR-FEE-SOURCE-TEXT-FUNCTION-001 | `TDF.Commerce.MerchProcessorFee.processorFeeSourceText` | `value-1`, `value-2`, `value-3`, `distinct-texts` | MKT-MERCH-FEE-001 |
| MKT-COMMERCE-MERCH-PROCESSOR-FEE-STAFF-FEE-REFUSAL-MESSAGE-FUNCTION-001 | `TDF.Commerce.MerchProcessorFee.staffFeeRefusalMessage` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `distinct-texts` | MKT-MERCH-FEE-001 |
| MKT-COMMERCE-MERCH-REFUND-EXECUTION-EXECUTION-STATE-TEXT-FUNCTION-001 | `TDF.Commerce.MerchRefundExecution.executionStateText` | `value-1`, `value-2`, `value-3`, `value-4`, `distinct-texts` | MKT-MERCH-REFUND-EXEC-001 |
| MKT-COMMERCE-MERCH-REFUND-EXECUTION-REFUND-RAIL-TEXT-FUNCTION-001 | `TDF.Commerce.MerchRefundExecution.refundRailText` | `value-1`, `value-2`, `distinct-texts` | MKT-MERCH-REFUND-EXEC-001 |
| PAY-COMMERCE-PAYMENT-INTENT-STORE-CAPTURE-METHOD-TEXT-FUNCTION-001 | `TDF.Commerce.PaymentIntentStore.captureMethodText` | `value-1`, `value-2`, `distinct-texts` | PAY-INTENT-EXPIRY-001 |
| MKT-COMMERCE-PROVIDER-CAPABILITIES-PAYMENT-CAPABILITY-TEXT-FUNCTION-001 | `TDF.Commerce.ProviderCapabilities.paymentCapabilityText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `value-9`, `value-10`, `value-11`, `value-12`, `value-13`, `value-14`, `value-15`, `value-16`, `value-17`, `value-18`, `distinct-texts` | MKT-AGREEMENT-PAYMENT-001 |
| MKT-COMMERCE-PROVIDER-CAPABILITIES-PAYMENT-METHOD-TEXT-FUNCTION-001 | `TDF.Commerce.ProviderCapabilities.paymentMethodText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `distinct-texts` | MKT-AGREEMENT-PAYMENT-001 |
| MKT-COMMERCE-PROVIDER-CAPABILITIES-PRODUCT-FLOW-TEXT-FUNCTION-001 | `TDF.Commerce.ProviderCapabilities.productFlowText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `distinct-texts` | MKT-AGREEMENT-PAYMENT-001 |
| PAY-COMMERCE-PROVIDER-EXECUTION-STORE-MERCH-RAIL-PROVIDER-FUNCTION-001 | `TDF.Commerce.ProviderExecutionStore.merchRailProvider` | `value-1`, `value-2`, `value-3`, `value-4` | PAY-RETRY-001 |
| PAY-COMMERCE-PROVIDER-EXECUTION-STORE-MERCH-RAIL-SWITCH-FUNCTION-001 | `TDF.Commerce.ProviderExecutionStore.merchRailSwitch` | `value-1`, `value-2`, `value-3`, `value-4` | PAY-RETRY-001 |
| BOOK-COMMERCE-SERVICE-BOOKINGS-SERVICE-BOOKING-STATE-TEXT-FUNCTION-001 | `TDF.Commerce.ServiceBookings.serviceBookingStateText` | `value-1`, `value-2`, `value-3`, `value-4`, `value-5`, `value-6`, `value-7`, `value-8`, `value-9`, `value-10`, `value-11`, `value-12`, `value-13`, `distinct-texts` | BOOK-PUBLIC-INTAKE-001 |
| COMMUNITY-FANS-ARTIST-RECOMMENDATIONS-RECOMMENDATION-REASON-CODE-FUNCTION-001 | `TDF.Fans.ArtistRecommendations.recommendationReasonCode` | `value-1`, `value-2`, `distinct-texts` | COMMUNITY-FAN-RECOMMENDATION-001 |
| PRIV-SERVER-EXTRA-META-CHANNEL-LABEL-FUNCTION-001 | `TDF.ServerExtra.metaChannelLabel` | `value-1`, `value-2`, `distinct-texts` | PRIV-WEBHOOK-001 |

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

The contracts below read whole function bodies, not one comparison. They share
`scripts/lib/haskell_expr.py`, which accepts a small set of expressions:
literals, names, `+ - *`, `div` by a positive literal, comparisons,
`&&`, `||`, `if`, `max`, `min`, `not`, `even`, `odd`, `toInteger`, `(maxBound :: Int)` style bounds
and functions the suite supplies.
Every value carries its Haskell type. `Int` and `Int64` results wrap at 64 bits,
`Integer` is exact, and operands of different types are refused, as the compiler
would refuse them. A number literal beside a fixed-width operand must fit in 64 bits.
A suite that supplies `fromInteger` chooses its result type; that choice is only an
assumption, so the result is refused wherever no operand of a declared type or the
function's signature confirms it (under `toInteger`, or in a comparison of two such
results), because the compiler would default it to `Integer` there and not wrap.
Guards must end in one `otherwise`; a second clause, an unknown name or any other
construct stops the suite. Comments are removed first by a small lexer that follows
the language's rules: line comments (a run of dashes followed by a symbol character
is an operator, not a comment), nested block comments, and string and character
literals, inside which a comment marker is text. The record and
constructor declarations are matched whole, so an added field or constructor also
stops it.

Three kinds of value that are not numbers are accepted, for `==`, `/=` and pattern
matching only. A data type whose constructors take no fields is read from its
declaration, which must derive `Eq`; a value of it is the position of its
constructor. A text is a string: a literal whose only escapes are `\\`, `\"`, `\'`,
`\n`, `\r` and `\t`, or an input of type
`Text` when the module imports the strict `Data.Text` type and enables string
literals for it. A `Maybe` of a number, a text or such a constructor is a presence
flag with a payload, built by `Just` and `Nothing`; a function may return one.

A character is its code point, from 0 to 1114111. Character literals (plain, the
escapes above, and `\xNN`) are compared with `==`, `/=`, `<`, `<=`, `>` and `>=`,
and `elem` and `notElem` accept a written-out list of characters or a string literal
annotated `:: String`. `isDigit`, `isAsciiLower`, `isAsciiUpper`, `isAscii` and
`isControl` are read as their fixed code-point ranges, and only when the module
imports the name from `Data.Char` (in an import list, or by importing the whole
module unqualified) and does not define it itself. The tests that
depend on the Unicode tables (`isSpace`, `isAlphaNum`, `isAlpha`, `isLetter`, `isUpper`,
`isLower`, `isPunctuation`, `isSymbol`, `isPrint`, `isSeparator`, `isMark`, `isNumber`,
`isHexDigit`, `isOctDigit`, `isLatin1`) and `generalCategory` with the constructors of
`GeneralCategory` are read from `scripts/lib/unicode_tables.json`, under the same import
rule (a constructor must be listed with the type, or the type imported with `(..)`).
That file was printed by `scripts/lib/unicode-tables.hs` compiled with the backend's
compiler, and it records the compiler, the version of `base` and the resolver; it is
used only while `tdf-hq/stack.yaml` names that resolver, so a compiler upgrade stops
these suites until the tables are generated again. Nothing in CI compiles the generator:
that the file is what the compiler prints is an assumption of every contract that uses
it. A category compared with a constructor is membership in that category's ranges.
Arithmetic on characters and comparison of a character with a number are
refused.

A function written as several clauses is read with `function`: each pattern is
`_`, a variable, a constructor, `True`, `False`, a string literal, `Nothing` or
`(Just variable)`, the first clause that matches decides, as in Haskell, and the
clauses with their guards must cover every case of the declared domain, which the
solver checks before anything is claimed. A clause may end in one `case` expression
on a value or on a tuple of values, with one alternative per line; alternatives are
read in order, a tuple pattern must have the size of the tuple, an alternative may
carry guards, and the alternatives must cover every case of their clause. The case
may be the whole body or the last operand of the body (`a && case ... of`). A
clause may close with a `where` block of plain `name = expression` bindings, read
in order; a binding that reuses a name already visible is refused. A binding with
one parameter (`isAtom ch = ...`) is read as a test of one character and is accepted
only where a character test is. `let name = expression in body` with one binding on
the line of `let` is read; a block of bindings is refused.

A text that a suite gives with `text_input` is read as characters: a length from 0 and
a function from positions to code points 0 to 1114111. No bound is put on the length
and no character is left out. On such a text these functions of strict `Data.Text` are
read, under the qualifier `T` when `T` names `Data.Text` and nothing else: `T.null`,
`T.length` (a count of characters), `T.all` and `T.any` with a character test,
`T.isPrefixOf`, `T.isSuffixOf` and `T.isInfixOf` with a string literal as the text
looked for, `T.take`, `T.drop`, `T.takeEnd`, `T.dropEnd`, `T.takeWhile`,
`T.dropWhile`, `T.takeWhileEnd`, `T.dropWhileEnd`, `T.dropAround`, and `T.strip`,
`T.stripStart` and `T.stripEnd`, which remove the characters for which
`Data.Char.isSpace` holds and so need the Unicode tables. A character test is a
function of one character by name, a lambda `(\c -> ...)` or a section `(== 'x')`
or `(/= 'x')`. `T.all` is a statement about every position of the text and `T.any`
about some position, so the solver inputs of these suites contain quantifiers. A
function that cuts a text gives another run of the same characters; where its length
depends on the characters (`T.strip`, `T.dropWhile`, ...) the number of removed
characters is a new integer with the constraints that define it, and there is exactly
one such number for every text. Equality of such a text with a string literal is the
same length and the same characters; with another such text, the same length and the
same character at every position. `<>` between texts, and a choice (`if`, guards,
clauses) between texts that are not runs of the same characters, give a text that is
computed from its parts position by position; a choice between two runs of the same
characters is the choice of where the run starts and how long it is.

`T.toLower`, `T.toUpper` and `T.toCaseFold` are read from
`scripts/lib/case_tables.json`, which `scripts/lib/case-tables.hs` printed with the
compiler and the `text` package of the backend's resolver; a resolver other than the
recorded one makes them unavailable. The package converts a text character by
character, each to one, two or three characters, so a converted text is not a run of
the source's characters and its positions are not the source's. Everything said of it
is said through the source: `T.null`; `T.all` and `T.any`, as a test of what each
source character becomes; equality with a string literal, `T.isPrefixOf` and
`T.isSuffixOf`, as the source being one of the spellings that convert to the literal
(a literal with more than 256 spellings is refused); `T.length`, through a count kept
for every source position; and `T.strip` and its halves, because the table shows that
white space stays white space. Converting twice, cutting a converted text by
position, joining it and comparing it with a text that is not a literal are refused.

A contract that describes a result as a part of its input states it with
`hs.part_of`: the result is consecutive characters of the input, in their places.
Where the part starts and how long it is would say nothing of a text built or chosen
apart from the input. A contract over an optional input reads the returned flag as
it is and has a witness without an input.

An optional text (`Maybe Text`) is a flag and a text. `f <$> x` and `fmap f x` apply a
function to the text of an optional value; `x >>= f` applies a function that gives an
optional value, and `f` may be a name, a partial application or a lambda. A
definition written without its one parameter is read when it is a composition of
plain applications, `name = f . g x . h`, of which a stage may be the section
`(>>= f)`: it means `name v = f (g x (h v))`. Any other definition without parameters,
a text function applied to a text that is only compared with literals, and every other
function of `Data.Text` are refused. `scripts/test-function-suites.py` holds written
cases for each function, including white space outside ASCII; their expected values
are what GHC 9.10.3 printed for the same expressions, and CI does not compile them
again.

Membership in a written-out, non-empty list (``x `elem` [a, b]``) is the
disjunction of the equalities. A set written out in full with `Set.fromList [...]`
of constructors, texts or tuples of them is read the same way for
`` `Set.member` ``, when `Set` is the qualified name of `Data.Set` and of nothing
else; a top-level set of constructors may be named by the suite. A list or set
given any other way, a nested or second `case`, a `case` under guards, an ordering
comparison of such values, records with fields or a clause placed after another
definition are refused.
`scripts/test-function-suites.py` checks the translator on concrete values
(wrap at both ends, rounding, precedence, bounds) and on the refused expressions.
The translator is trusted: nothing proves it agrees with GHC.

## Shared contract library and source pins

The contracts from "Basis-point rounding" onward are built on
`scripts/lib/function_contract.py`. A producer declares its inputs by their written
types, applies the named definitions and states its claims; the library reads each
one-line type signature, reads a data type from its declaration, keeps every
fixed-width input inside its 64-bit range and every constructor input inside its
declaration, and lowers the bodies with the translator above. Definitions that a
body refers to (a constant, another function of the module) are named by the
producer and read the same way. `even` and `odd` are recognized. Suites whose
inputs include texts are written in the solver's combined logic (`ALL`) so strings
and integers can be mixed; CVC5 replays them the same way.

For these suites the surrounding module is checked mechanically on every run, in
place of a person reading the file: the module must not redefine a name the
translator gives a fixed meaning (`max`, `min`, `not`, `otherwise`, `even`, `elem`
and the like), define an operator or a fixity, import the Prelude explicitly, use
the C preprocessor, or enable `NoImplicitPrelude`, `RebindableSyntax`,
`OverloadedLists`, `Strict`, `QuasiQuotes` or `TemplateHaskell`. A data type is read only when its own declaration
derives `Eq`, so the equality of its constructors is the built-in one: a hand-written
instance anywhere would then be a duplicate that does not compile. For the same reason a
type whose constructors are members of a `Data.Set` must derive `Ord` in its declaration:
the set finds a member with `compare`, and membership is read as equality with a listed member. The project's cabal file sets no default extension;
that file is not read by the check.

Every suite pins its whole source file by hash, so any edit to a pinned file,
even far from the function, makes the suite refuse to run and its requirement
UNPROVEN until the pin is updated. After reviewing the change run:

```
python3 scripts/repin-function-contracts.py
```

It reruns each affected producer of this library on the new text and rewrites the
pin only if every claim, witness and mutation control still comes out as the report
expects. If the function itself changed so that the contract no longer holds, or a
mutation control no longer applies, nothing is rewritten and the contract needs a
person. `--check` lists stale pins without changing anything. The older,
hand-written suites are not handled by the tool; their pins still need the manual
review recorded in their contract files.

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

## Basis-point rounding, course checkout — PAY-COURSE-BASIS-POINTS-FUNCTION-001

Contract [course-basis-points-function.json](course-basis-points-function.json), producer
`scripts/verify-course-basis-points.py`. The amount ranges over every integer and the rate over every signed 64-bit value;
the product is computed in Integer, so nothing wraps.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| rounding | 10000 r <= a b + 5000 < 10000 r + 10000 |
| whole-and-nothing | b = 10000 implies r = a; b = 0 implies r = 0 |
| bounds | 0 <= a <= 10^18 and 0 <= b <= 10000 imply 0 <= r <= a |

Witnesses: half rounds up; below half rounds down; fifteen percent; negative half
rounds up. Controls: truncates; rounds up; per mille; above the amount. Which
amounts and rates callers pass, and the prices, taxes and fees computed from the
result are outside this contract.

## Basis-point rounding, Domo quotes — PAY-DOMO-BASIS-POINTS-FUNCTION-001

Contract [domo-basis-points-function.json](domo-basis-points-function.json), producer
`scripts/verify-domo-basis-points.py`. The amount ranges over every integer and the rate over every signed 64-bit value;
the product is computed in Integer, so nothing wraps.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| rounding | 10000 r <= a b + 5000 < 10000 r + 10000 |
| whole-and-nothing | b = 10000 implies r = a; b = 0 implies r = 0 |
| bounds | 0 <= a <= 10^18 and 0 <= b <= 10000 imply 0 <= r <= a |

Witnesses: half rounds up; below half rounds down; fifteen percent; negative half
rounds up. Controls: truncates; rounds up; per mille; above the amount. Which
amounts and rates callers pass, and the prices, taxes and fees computed from the
result are outside this contract.

## Basis-point rounding, event tickets — EVT-TICKET-BASIS-POINTS-FUNCTION-001

Contract [ticket-basis-points-function.json](ticket-basis-points-function.json), producer
`scripts/verify-ticket-basis-points.py`. The amount ranges over every integer and the rate over every signed 64-bit value;
the product is computed in Integer, so nothing wraps.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| rounding | 10000 r <= a b + 5000 < 10000 r + 10000 |
| whole-and-nothing | b = 10000 implies r = a; b = 0 implies r = 0 |
| bounds | 0 <= a <= 10^18 and 0 <= b <= 10000 imply 0 <= r <= a |

Witnesses: half rounds up; below half rounds down; fifteen percent; negative half
rounds up. Controls: truncates; rounds up; per mille; above the amount. Which
amounts and rates callers pass, and the prices, taxes and fees computed from the
result are outside this contract.

## Basis-point rounding, service bookings — BOOK-SERVICE-BASIS-POINTS-FUNCTION-001

Contract [service-basis-points-function.json](service-basis-points-function.json), producer
`scripts/verify-service-basis-points.py`. The amount ranges over every integer and the rate over every signed 64-bit value;
the product is computed in Integer, so nothing wraps.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| rounding | 10000 r <= a b + 5000 < 10000 r + 10000 |
| whole-and-nothing | b = 10000 implies r = a; b = 0 implies r = 0 |
| bounds | 0 <= a <= 10^18 and 0 <= b <= 10000 imply 0 <= r <= a |

Witnesses: half rounds up; below half rounds down; fifteen percent; negative half
rounds up. Controls: truncates; rounds up; per mille; above the amount. Which
amounts and rates callers pass, and the prices, taxes and fees computed from the
result are outside this contract.

## Store settlement order net — MKT-MERCH-SETTLEMENT-NET-FUNCTION-001

Contract [merch-settlement-net-function.json](merch-settlement-net-function.json), producer
`scripts/verify-merch-settlement-net.py`. The three amounts range over every signed 64-bit value and the result is an exact
Integer, so it cannot wrap.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| net-exact | net = s - f + a over the integers |
| net-sign | net < 0 iff s + a < f |

Witnesses: refund beyond the net; no refund; beyond 64 bits. Controls: refund added;
adjustment dropped; computed in 64 bits. How the three amounts are read from the
settlement rows and what a negative line does to a settlement are outside this
contract.

## Event operations safe identifier — EVT-OPERATIONS-SAFE-ID-FUNCTION-001

Contract [operations-safe-id-function.json](operations-safe-id-function.json), producer
`scripts/verify-operations-safe-id.py`. The identifier ranges over every signed 64-bit value.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| safe-range | safe(v) iff 1 <= v <= 2^53 - 1 |

Witnesses: largest safe; first unsafe; zero refused. Controls: zero accepted; two to
the 53 accepted; no upper limit. The handlers that call the function and whether an
identifier in range exists are outside this contract.

## Tournament third-place match — EVT-TOURNAMENT-THIRD-PLACE-FUNCTION-001

Contract [tournament-third-place-function.json](tournament-third-place-function.json), producer
`scripts/verify-tournament-third-place.py`. The request flag takes both truth values and the number of pairs ranges over every
signed 64-bit value.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| requested-with-four-pairs | effective iff requested and pairs >= 4 |
| never-below-four-pairs | pairs <= 3 implies not effective |

Witnesses: four pairs requested; three pairs requested; not requested. Controls:
three pairs enough; request ignored; five pairs needed. The draw size limits and how
the bracket places the match are outside this contract.

## Tournament bracket side — EVT-TOURNAMENT-SIDE-FUNCTION-001

Contract [tournament-side-function.json](tournament-side-function.json), producer
`scripts/verify-tournament-side.py`. The position ranges over every signed 64-bit value; the constructors of Side are
read from the source.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| even-on-side-a | sideFor(p) = A iff p mod 2 = 0 |
| only-two-sides | sideFor(p) is A or B |
| neighbours-on-opposite-sides | q = p + 1 implies sideFor(p) /= sideFor(q) |

Witnesses: position zero on a; position one on b; negative odd on b. Controls: sides
swapped; everyone on a; odd on a. How positions are assigned to matches and pairs
are outside this contract.

## Artist similarity play points — COMMUNITY-SIMILARITY-PLAY-POINTS-FUNCTION-001

Contract [similarity-play-points-function.json](similarity-play-points-function.json), producer
`scripts/verify-similarity-play-points.py`. The number of plays ranges over every signed 64-bit value; the four guards are read
in order.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| points-table | points = 3 if n >= 10; 2 if n >= 3; 1 if n >= 1; else 0 |
| saturates-at-three | 0 <= points <= 3 |
| never-fewer-for-more | n <= k implies points(n) <= points(k) |

Witnesses: ten plays; three plays; one play; no play. Controls: four points; two
plays count as three; bands out of order. Which plays are eligible, the window and
how the points enter the similarity weight are outside this contract.

## Buyer identification province code — EVT-INVOICE-PROVINCE-FUNCTION-001

Contract [invoice-province-function.json](invoice-province-function.json), producer
`scripts/verify-invoice-province.py`. The province code ranges over every signed 64-bit value.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| province-codes | valid(p) iff 1 <= p <= 24 or p = 30 |
| gap-refused | 25 <= p <= 29 implies not valid(p) |

Witnesses: first province; last province; issued abroad; zero refused. Controls:
twenty five accepted; abroad refused; zero accepted. How the code is taken from an
identification number and the check digit are outside this contract.

## Reputation confidence band — REP-CONFIDENCE-FUNCTION-001

Contract [reputation-confidence-function.json](reputation-confidence-function.json), producer
`scripts/verify-reputation-confidence.py`. The number of ratings ranges over every signed 64-bit value; the constructors of
Confidence are read from the source and compared in declaration order.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| confidence-bands | band = Forming if n <= 2; Low if n <= 7; Moderate if n <= 24; else High |
| never-lower-for-more | n <= k implies band(n) <= band(k) |

Witnesses: two ratings forming; three ratings low; eight ratings moderate; twenty
five ratings high. Controls: low from two; high from twenty; bands out of order.
Which ratings count and how the band is shown are outside this contract.

## PayPhone Button confirmation readiness — PAY-PAYPHONE-CONFIRMATION-READY-FUNCTION-001

Contract [payphone-confirmation-ready-function.json](payphone-confirmation-ready-function.json), producer
`scripts/verify-payphone-confirmation-ready.py`. The four flags take every combination of truth values.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| all-four-parts | ready iff worker and permitted and intake and key |
| any-missing-part-blocks | any part missing implies not ready |

Witnesses: everything available; worker missing; key missing. Controls: worker not
needed; key not needed; either intake part. How each flag is determined and what the
checkout does with the result are outside this contract.

## Social account delivery eligibility — AUTH-SOCIAL-DELIVERY-ELIGIBLE-FUNCTION-001

Contract [social-delivery-eligible-function.json](social-delivery-eligible-function.json), producer
`scripts/verify-social-delivery-eligible.py`. The three flags take every combination of truth values.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| all-three-conditions | eligible iff designated and connected and hasToken |
| undesignated-never-delivers | not designated implies not eligible |

Witnesses: designated connected with token; disconnected; no token. Controls:
designation not needed; token not needed; connected or token. How the flags are read
from the stored account and whether the token is still valid are outside this
contract.

## Discover promoted candidate count — SOCIAL-DISCOVER-PROMOTED-COUNT-FUNCTION-001

Contract [discover-promoted-count-function.json](discover-promoted-count-function.json), producer
`scripts/verify-discover-promoted-count.py`. The page size ranges over every signed 64-bit value.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| at-most-half-a-page | c >= 0 and 2 c <= max(0, s) |
| half-rounded-down | s >= 0 implies 2 c <= s < 2 c + 2 |

Witnesses: page of twenty; page of seven; page of one; negative page size. Controls:
rounded up; negative size kept; a third. The page size limits and which candidates
are promoted are outside this contract.

## Discover affinity statement gate — SOCIAL-DISCOVER-AFFINITY-GATE-FUNCTION-001

Contract [discover-affinity-gate-function.json](discover-affinity-gate-function.json), producer
`scripts/verify-discover-affinity-gate.py`. Both flags take both truth values.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| gate-and-installation | runs iff gateOn and installed |
| gate-off-never-runs | not gateOn implies not runs |

Witnesses: gate on and installed; not installed; gate off. Controls: gate ignored;
installation ignored; either is enough. How the gate and the installation are
detected, and the opt-out of the actor are outside this contract.

## Discover interaction evidence units — SOCIAL-DISCOVER-EVIDENCE-UNITS-FUNCTION-001

Contract [discover-evidence-units-function.json](discover-evidence-units-function.json), producer
`scripts/verify-discover-evidence-units.py`. The cap and the reply weight are read from their own definitions. The counts range
over every signed 64-bit value with wrapping arithmetic; the claims about the sum
assume counts between minus and plus one thousand million.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| cap-and-weight | interactionCap = 20 and replyWeight = 2 |
| capped-weighted-sum | units = min(20, max(0, x) + 2 max(0, y)) |
| unit-bounds | 0 <= units <= 20 |

Witnesses: capped; reply counts twice; negative counts ignored; huge reply count
wraps. Controls: uncapped; replies unweighted; negative reactions subtract; cap of
thirty. How reactions and replies are counted, the window and how units order
candidates are outside this contract.

## Negotiation next round actor — MKT-NEGOTIATION-NEXT-ACTOR-FUNCTION-001

Contract [negotiation-next-actor-function.json](negotiation-next-actor-function.json), producer
`scripts/verify-negotiation-next-actor.py`. The actor ranges over the two constructors of NegotiationActor, read from the
source; the function is applied twice for the round-trip claim.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| other-participant | next(a) /= a |
| turn-returns-after-two-rounds | next(next(a)) = a |

Witnesses: author follows applicant; applicant follows author. Controls: applicant
moves twice; author moves twice. The validity of a whole chain of rounds and who a
session stands for are outside this contract.

## Classified states that close offers — MKT-CLASSIFIED-CLOSES-OFFERS-FUNCTION-001

Contract [classified-closes-offers-function.json](classified-closes-offers-function.json), producer
`scripts/verify-classified-closes-offers.py`. The status ranges over the nine constructors of ClassifiedStatus, read from the
source with the written-out list of closing states.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| closing-states | closes(s) iff s in {filled, expired, withdrawn, moderated, rejected} |
| open-states-keep-offers | s in {draft, pending moderation, published, paused} implies not closes(s) |
| every-state-decided | every status is in one of the two groups |

Witnesses: filled closes; paused keeps; published keeps. Controls: pausing closes;
expired keeps; tenth state. The reason recorded on a closed offer and the statements
that close the offers are outside this contract.

## Directory profile moves — DIR-PROFILE-TRANSITION-FUNCTION-001

Contract [profile-transition-function.json](profile-transition-function.json), producer
`scripts/verify-profile-transition.py`. Both states range over the 7 constructors of ProfileStatus, read from the source
together with the written-out set of moves.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| listed-moves | allowed(a, b) iff a = b or (a, b) is a listed move |
| final-states-stay | a final and a /= b implies not allowed(a, b) |
| same-state-allowed | allowed(a, a) |

Moves: ProfileDraft to ProfilePendingReview; ProfileDraft to ProfilePublished;
ProfileDraft to ProfileArchived; ProfilePendingReview to ProfileDraft;
ProfilePendingReview to ProfilePublished; ProfilePendingReview to ProfileSuspended;
ProfilePublished to ProfilePaused; ProfilePublished to ProfileArchived;
ProfilePublished to ProfileSuspended; ProfilePublished to ProfileMerged;
ProfilePaused to ProfilePublished; ProfilePaused to ProfileArchived; ProfilePaused
to ProfileSuspended; ProfileSuspended to ProfilePublished; ProfileSuspended to
ProfileArchived. Witnesses: listed move allowed; reverse move refused; final state
kept. Controls: move reversed; final state left; same state refused. Who may request
a move, the conditions the handlers add and the database constraints on the stored
state are outside this contract.

## Classified moves — DIR-CLASSIFIED-TRANSITION-FUNCTION-001

Contract [classified-transition-function.json](classified-transition-function.json), producer
`scripts/verify-classified-transition.py`. Both states range over the 9 constructors of ClassifiedStatus, read from the source
together with the written-out set of moves.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| listed-moves | allowed(a, b) iff a = b or (a, b) is a listed move |
| final-states-stay | a final and a /= b implies not allowed(a, b) |
| same-state-allowed | allowed(a, a) |

Moves: Draft to PendingModeration; Draft to Published; Draft to Withdrawn;
PendingModeration to Published; PendingModeration to Withdrawn; PendingModeration to
Rejected; Published to Paused; Published to Filled; Published to Expired; Published
to Withdrawn; Published to Moderated; Paused to Published; Paused to Filled; Paused
to Expired; Paused to Withdrawn; Paused to Moderated; Filled to Published; Expired
to Published; Expired to Withdrawn; Rejected to Draft; Rejected to Withdrawn;
Moderated to Draft; Moderated to Withdrawn. Witnesses: listed move allowed; reverse
move refused; final state kept. Controls: move reversed; final state left; same
state refused. Who may request a move, the conditions the handlers add and the
database constraints on the stored state are outside this contract.

## Agreement moves — MKT-AGREEMENT-TRANSITION-FUNCTION-001

Contract [agreement-transition-function.json](agreement-transition-function.json), producer
`scripts/verify-agreement-transition.py`. Both states range over the 8 constructors of AgreementStatus, read from the source
together with the written-out set of moves.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| listed-moves | allowed(a, b) iff a = b or (a, b) is a listed move |
| final-states-stay | a final and a /= b implies not allowed(a, b) |
| same-state-allowed | allowed(a, a) |

Moves: AgreementPendingDeposit to AgreementConfirmed; AgreementPendingDeposit to
AgreementCancelled; AgreementPendingDeposit to AgreementExpired; AgreementConfirmed
to AgreementInProgress; AgreementConfirmed to AgreementBalanceDue;
AgreementConfirmed to AgreementCompleted; AgreementConfirmed to AgreementCancelled;
AgreementConfirmed to AgreementDisputed; AgreementInProgress to AgreementBalanceDue;
AgreementInProgress to AgreementCompleted; AgreementInProgress to
AgreementCancelled; AgreementInProgress to AgreementDisputed; AgreementBalanceDue to
AgreementCompleted; AgreementBalanceDue to AgreementDisputed; AgreementDisputed to
AgreementCompleted; AgreementDisputed to AgreementCancelled. Witnesses: listed move
allowed; reverse move refused; final state kept. Controls: move reversed; final
state left; same state refused. Who may request a move, the conditions the handlers
add and the database constraints on the stored state are outside this contract.

## Agreement payment moves — MKT-AGREEMENT-PAYMENT-TRANSITION-FUNCTION-001

Contract [agreement-payment-transition-function.json](agreement-payment-transition-function.json), producer
`scripts/verify-agreement-payment-transition.py`. Both states range over the 4 constructors of AgreementPaymentStatus, read from the
source together with the written-out set of moves.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| listed-moves | allowed(a, b) iff a = b or (a, b) is a listed move |
| final-states-stay | a final and a /= b implies not allowed(a, b) |
| same-state-allowed | allowed(a, a) |

Moves: AgreementPaymentPending to AgreementPaymentPaid; AgreementPaymentPending to
AgreementPaymentExpired; AgreementPaymentPending to AgreementPaymentCancelled.
Witnesses: listed move allowed; reverse move refused; final state kept. Controls:
move reversed; final state left; same state refused. Who may request a move, the
conditions the handlers add and the database constraints on the stored state are
outside this contract.

## Application moves — MKT-APPLICATION-TRANSITION-FUNCTION-001

Contract [application-transition-function.json](application-transition-function.json), producer
`scripts/verify-application-transition.py`. Both states range over the 11 constructors of ApplicationStatus, read from the
source together with the written-out set of moves.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| listed-moves | allowed(a, b) iff a = b or (a, b) is a listed move |
| final-states-stay | a final and a /= b implies not allowed(a, b) |
| same-state-allowed | allowed(a, a) |

Moves: ApplicationSubmitted to ApplicationViewed; ApplicationSubmitted to
ApplicationShortlisted; ApplicationSubmitted to ApplicationCounteredByAuthor;
ApplicationSubmitted to ApplicationAccepted; ApplicationSubmitted to
ApplicationRejected; ApplicationSubmitted to ApplicationWithdrawn;
ApplicationSubmitted to ApplicationExpired; ApplicationViewed to
ApplicationShortlisted; ApplicationViewed to ApplicationCounteredByAuthor;
ApplicationViewed to ApplicationAccepted; ApplicationViewed to ApplicationRejected;
ApplicationViewed to ApplicationWithdrawn; ApplicationViewed to ApplicationExpired;
ApplicationShortlisted to ApplicationCounteredByAuthor; ApplicationShortlisted to
ApplicationAccepted; ApplicationShortlisted to ApplicationRejected;
ApplicationShortlisted to ApplicationWithdrawn; ApplicationShortlisted to
ApplicationExpired; ApplicationCounteredByAuthor to ApplicationCounteredByApplicant;
ApplicationCounteredByAuthor to ApplicationAccepted; ApplicationCounteredByAuthor to
ApplicationRejected; ApplicationCounteredByAuthor to ApplicationWithdrawn;
ApplicationCounteredByAuthor to ApplicationExpired; ApplicationCounteredByApplicant
to ApplicationCounteredByAuthor; ApplicationCounteredByApplicant to
ApplicationAccepted; ApplicationCounteredByApplicant to ApplicationRejected;
ApplicationCounteredByApplicant to ApplicationWithdrawn;
ApplicationCounteredByApplicant to ApplicationExpired; ApplicationAccepted to
ApplicationWithdrawn; ApplicationAccepted to ApplicationConversationOpen;
ApplicationAccepted to ApplicationConverted; ApplicationConversationOpen to
ApplicationWithdrawn; ApplicationConversationOpen to ApplicationConverted.
Witnesses: listed move allowed; reverse move refused; final state kept. Controls:
move reversed; final state left; same state refused. Who may request a move, the
conditions the handlers add and the database constraints on the stored state are
outside this contract.

## Directory invitation moves — DIR-INVITATION-TRANSITION-FUNCTION-001

Contract [invitation-transition-function.json](invitation-transition-function.json), producer
`scripts/verify-invitation-transition.py`. Both states range over the 8 constructors of InvitationStatus, read from the source
together with the written-out set of moves.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| listed-moves | allowed(a, b) iff a = b or (a, b) is a listed move |
| final-states-stay | a final and a /= b implies not allowed(a, b) |
| same-state-allowed | allowed(a, a) |

Moves: InvitationPending to InvitationAccepted; InvitationPending to
InvitationDeclined; InvitationPending to InvitationWithdrawn; InvitationPending to
InvitationBlocked; InvitationPending to InvitationExpired; InvitationAccepted to
InvitationWithdrawn; InvitationAccepted to InvitationBlocked; InvitationAccepted to
InvitationConversationOpen; InvitationAccepted to InvitationConverted;
InvitationConversationOpen to InvitationWithdrawn; InvitationConversationOpen to
InvitationBlocked; InvitationConversationOpen to InvitationConverted. Witnesses:
listed move allowed; reverse move refused; final state kept. Controls: move
reversed; final state left; same state refused. Who may request a move, the
conditions the handlers add and the database constraints on the stored state are
outside this contract.

## Price mode text — MKT-PRICE-MODE-TEXT-FUNCTION-001

Contract [price-mode-text-function.json](price-mode-text-function.json), producer
`scripts/verify-price-mode-text.py`. The value ranges over the 3 constructors of PriceMode, read from the source; the
texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | priceModeText(v) is the listed text of v |
| distinct-values | v /= w implies priceModeText(v) /= priceModeText(w) |

Witnesses: price open written; price fixed written. Controls: two values share a
text; text changed. The columns, constraints and clients that use the texts, and any
parser of the same texts are outside this contract.

## Event lifecycle state text — EVT-OPERATIONS-LIFECYCLE-TEXT-FUNCTION-001

Contract [operations-lifecycle-text-function.json](operations-lifecycle-text-function.json), producer
`scripts/verify-operations-lifecycle-text.py`. The value ranges over the 14 constructors of EventLifecycleState, read from the
source; the texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | eventLifecycleStateText(v) is the listed text of v |
| distinct-values | v /= w implies eventLifecycleStateText(v) /= eventLifecycleStateText(w) |

Witnesses: draft written; cancelled written. Controls: two values share a text; text
changed. The columns, constraints and clients that use the texts, and any parser of
the same texts are outside this contract.

## Event task status text — EVT-OPERATIONS-TASK-STATUS-TEXT-FUNCTION-001

Contract [operations-task-status-text-function.json](operations-task-status-text-function.json), producer
`scripts/verify-operations-task-status-text.py`. The value ranges over the 5 constructors of EventTaskStatus, read from the source;
the texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | taskStatusText(v) is the listed text of v |
| distinct-values | v /= w implies taskStatusText(v) /= taskStatusText(w) |

Witnesses: task planned written; task cancelled written. Controls: two values share
a text; text changed. The columns, constraints and clients that use the texts, and
any parser of the same texts are outside this contract.

## RACI role text — EVT-OPERATIONS-RACI-ROLE-TEXT-FUNCTION-001

Contract [operations-raci-role-text-function.json](operations-raci-role-text-function.json), producer
`scripts/verify-operations-raci-role-text.py`. The value ranges over the 4 constructors of EventRaciRole, read from the source; the
texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | raciRoleText(v) is the listed text of v |
| distinct-values | v /= w implies raciRoleText(v) /= raciRoleText(w) |

Witnesses: raci responsible written; raci informed written. Controls: two values
share a text; text changed. The columns, constraints and clients that use the texts,
and any parser of the same texts are outside this contract.

## ERN release kind text — MEDIA-DDEX-RELEASE-KIND-TEXT-FUNCTION-001

Contract [ern-release-kind-text-function.json](ern-release-kind-text-function.json), producer
`scripts/verify-ern-release-kind-text.py`. The value ranges over the 3 constructors of Ern432ReleaseKind, read from the source;
the texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | releaseKindText(v) is the listed text of v |
| distinct-values | v /= w implies releaseKindText(v) /= releaseKindText(w) |

Witnesses: ern single written; ern album written. Controls: two values share a text;
text changed. The columns, constraints and clients that use the texts, and any
parser of the same texts are outside this contract.

## Loudness flag text — MEDIA-LOUDNESS-FLAG-TEXT-FUNCTION-001

Contract [loudness-flag-text-function.json](loudness-flag-text-function.json), producer
`scripts/verify-loudness-flag-text.py`. The value ranges over the 3 constructors of LoudnessFlag, read from the source; the
texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | loudnessFlagText(v) is the listed text of v |
| distinct-values | v /= w implies loudnessFlagText(v) /= loudnessFlagText(w) |

Witnesses: too loud written; true peak over written. Controls: two values share a
text; text changed. The columns, constraints and clients that use the texts, and any
parser of the same texts are outside this contract.

## Loudness measurement state text — MEDIA-LOUDNESS-MEASUREMENT-STATE-TEXT-FUNCTION-001

Contract [loudness-measurement-state-text-function.json](loudness-measurement-state-text-function.json), producer
`scripts/verify-loudness-measurement-state-text.py`. The value ranges over the 4 constructors of MeasurementState, read from the source;
the texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | measurementStateText(v) is the listed text of v |
| distinct-values | v /= w implies measurementStateText(v) /= measurementStateText(w) |

Witnesses: pending written; superseded written. Controls: two values share a text;
text changed. The columns, constraints and clients that use the texts, and any
parser of the same texts are outside this contract.

## Loudness check status text — MEDIA-LOUDNESS-CHECK-STATUS-TEXT-FUNCTION-001

Contract [loudness-check-status-text-function.json](loudness-check-status-text-function.json), producer
`scripts/verify-loudness-check-status-text.py`. The value ranges over the 5 constructors of CheckStatus, read from the source; the
texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | checkStatusText(v) is the listed text of v |
| distinct-values | v /= w implies checkStatusText(v) /= checkStatusText(w) |

Witnesses: check pass written; check not measured written. Controls: two values
share a text; text changed. The columns, constraints and clients that use the texts,
and any parser of the same texts are outside this contract.

## Work item status text — OPS-WORK-STATUS-TEXT-FUNCTION-001

Contract [work-status-text-function.json](work-status-text-function.json), producer
`scripts/verify-work-status-text.py`. The value ranges over the 7 constructors of WorkStatus, read from the source; the
texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | workStatusText(v) is the listed text of v |
| distinct-values | v /= w implies workStatusText(v) /= workStatusText(w) |

Witnesses: work new written; work archived written. Controls: two values share a
text; text changed. The columns, constraints and clients that use the texts, and any
parser of the same texts are outside this contract.

## Work item priority text — OPS-WORK-PRIORITY-TEXT-FUNCTION-001

Contract [work-priority-text-function.json](work-priority-text-function.json), producer
`scripts/verify-work-priority-text.py`. The value ranges over the 4 constructors of WorkPriority, read from the source; the
texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | workPriorityText(v) is the listed text of v |
| distinct-values | v /= w implies workPriorityText(v) /= workPriorityText(w) |

Witnesses: urgent written; low written. Controls: two values share a text; text
changed. The columns, constraints and clients that use the texts, and any parser of
the same texts are outside this contract.

## Incentive action code — EVT-INCENTIVE-ACTION-CODE-FUNCTION-001

Contract [incentive-action-code-function.json](incentive-action-code-function.json), producer
`scripts/verify-incentive-action-code.py`. The value ranges over the 3 constructors of IncentiveAction, read from the source;
the texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | actionCode(v) is the listed text of v |
| distinct-values | v /= w implies actionCode(v) /= actionCode(w) |

Witnesses: account action written; moment action written. Controls: two values share
a text; text changed. The columns, constraints and clients that use the texts, and
any parser of the same texts are outside this contract.

## DDEX message family text — REC-DDEX-FAMILY-TEXT-FUNCTION-001

Contract [ddex-family-text-function.json](ddex-family-text-function.json), producer
`scripts/verify-ddex-family-text.py`. The value ranges over the 4 constructors of DdexFamily, read from the source; the
texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| wire-values | familyToText(v) is the listed text of v |
| distinct-values | v /= w implies familyToText(v) /= familyToText(w) |

Witnesses: family e r n written; family m e a d written. Controls: two values share
a text; text changed. The columns, constraints and clients that use the texts, and
any parser of the same texts are outside this contract.

## DDEX message family parser — REC-DDEX-FAMILY-PARSE-FUNCTION-001

Contract [ddex-family-parse-function.json](ddex-family-parse-function.json), producer
`scripts/verify-ddex-family-parse.py`. The text ranges over every string and the family over the four constructors of
DdexFamily, read from the source; the parser is applied to the result of the writer
for the round trip.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| parse-table | textToFamily(t) = Just f iff t is the listed text of f |
| round-trip | textToFamily(familyToText(f)) = Just f |

Witnesses: ern read; lower case refused; empty text refused. Controls: rin read as
ern; everything read; writer in lower case. Normalization by callers and the
documents the family is taken from are outside this contract.

## ERN parental warning text — MEDIA-DDEX-EXPLICIT-TEXT-FUNCTION-001

Contract [ern-explicit-text-function.json](ern-explicit-text-function.json), producer
`scripts/verify-ern-explicit-text.py`. The flag takes both truth values; the texts are compared as strings.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| explicit-values | explicitText(True) = "Explicit" and explicitText(False) = "NotExplicit" |
| distinct-values | explicitText(True) /= explicitText(False) |

Witnesses: explicit written; not explicit written. Controls: both not explicit;
spaced text. Where the flag comes from and the other parental warning values of the
standard are outside this contract.

## Open application states — MKT-APPLICATION-OPEN-FUNCTION-001

Contract [application-open-function.json](application-open-function.json), producer
`scripts/verify-application-open.py`. The status ranges over the eleven constructors of ApplicationStatus, read from the
source with the written-out set openApplicationStatuses.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| open-states | open(s) iff s is one of the five open states |
| decided-states-not-open | s in the six other states implies not open(s) |
| every-state-decided | every status is in one of the two groups |

Witnesses: submitted open; countered open; accepted not open. Controls: counter by
applicant closed; accepted open; twelfth state. What the callers do with an open
application are outside this contract.

## Agreement moves by party — MKT-AGREEMENT-PARTY-TRANSITION-FUNCTION-001

Contract [agreement-party-transition-function.json](agreement-party-transition-function.json), producer
`scripts/verify-agreement-party-transition.py`. The party ranges over the three constructors of AgreementParty and both states over
the eight of AgreementStatus, read from the source; the case expression is read with
its wildcard alternatives in order, and allowedAgreementTransition is read from its
own definition.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| party-moves | allowedFor(p, a, b) iff (p, a, b) is one of the 17 listed triples |
| within-agreement-moves | allowedFor(p, a, b) implies a /= b and allowedAgreementTransition(a, b) |
| administrator-only-resolves-disputes | allowedFor(p, a, b) implies (p = administrator iff a = disputed) |
| provider-starts-buyer-completes | allowedFor and b = in progress implies p = provider; allowedFor and b = completed and a /= disputed implies p = buyer |

Buyer: pending deposit to cancelled; confirmed to completed, cancelled or disputed;
in progress to completed, cancelled or disputed; balance due to disputed. Provider:
pending deposit to cancelled; confirmed to in progress, cancelled or disputed; in
progress to cancelled or disputed; balance due to disputed. Administrator: disputed
to completed or cancelled. Witnesses: provider starts work; buyer completes;
administrator resolves dispute; buyer cannot start work. Controls: buyer starts
work; administrator acts anywhere; balance dispute refused; agreement moves not
checked. The moves the system makes by itself, the handlers and the payments tied to
a move are outside this contract.

## Directory claim moves — ID-CLAIM-TRANSITION-FUNCTION-001

Contract [claim-transition-function.json](claim-transition-function.json), producer
`scripts/verify-claim-transition.py`. Both states range over every string; the eight states and the twelve moves are the
written-out sets of the where block, read from the source.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| claim-moves | allowed(a, b) iff (a = b and a is a state) or (a, b) is a listed move |
| unknown-states-refused | allowed(a, b) implies a and b are states |
| final-states-stay | a in {withdrawn, revoked} and a /= b implies not allowed(a, b) |
| approved-only-revoked | a = approved and allowed(a, b) implies b in {approved, revoked} |

Moves: draft to submitted or withdrawn; submitted to under_review or withdrawn;
under_review to approved, rejected, more_evidence_requested or withdrawn;
more_evidence_requested to submitted or withdrawn; rejected to submitted; approved
to revoked. Witnesses: draft submitted; approved revoked; revoked stays revoked;
unknown state refused against itself. Controls: revocation reversed; rejected
approved directly; unknown state kept; approved resubmitted. Who may decide a claim,
the evidence required and the database constraint on the stored state are outside
this contract.

## Public search eligibility — DIR-PUBLIC-SEARCH-ELIGIBLE-FUNCTION-001

Contract [public-search-eligible-function.json](public-search-eligible-function.json), producer
`scripts/verify-public-search-eligible.py`. The three texts range over every string and the flag over both truth values.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| all-four-conditions | eligible iff l = "published" and v = "public" and m = "allowed" and current |
| unpublished-never-listed | l /= "published" implies not eligible |
| moderated-never-listed | m /= "allowed" implies not eligible |

Witnesses: published public allowed current; draft kept out; capitalized text kept
out; stale record kept out. Controls: lifecycle ignored; currency ignored;
moderation ignored. How the callers compute the three texts and the flag, and the
search queries themselves are outside this contract.

## Age assurance gate — DIR-AGE-ASSURANCE-GATE-FUNCTION-001

Contract [age-assurance-gate-function.json](age-assurance-gate-function.json), producer
`scripts/verify-age-assurance-gate.py`. The assurance value ranges over every string; the accepted values are the written-
out list in the source.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-assurances | may(a) iff a in {"adult_attested", "adult_verified", "guardian_approved"} |
| missing-assurance-refused | a in {"", "unknown", "guardian_pending"} implies not may(a) |

Witnesses: guardian approved accepted; adult attested accepted; empty value refused.
Controls: guardian approval not accepted; pending guardian accepted; empty value
accepted. How an assurance value is recorded and which actions the callers gate with
it are outside this contract.

## Payment provider fallback safety — PAY-PROVIDER-FALLBACK-SAFE-FUNCTION-001

Contract [provider-fallback-safe-function.json](provider-fallback-safe-function.json), producer
`scripts/verify-provider-fallback-safe.py`. The outcome ranges over the five constructors of ProviderOutcomeCertainty, read from
the source; the case expression is read alternative by alternative.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| safe-outcomes | safe(o) iff o in {not contacted, rejected before creation, confirmed no charge} |
| possible-charge-never-retried | o in {ambiguous, succeeded} implies not safe(o) |

Witnesses: not contacted safe; ambiguous not safe; succeeded not safe. Controls:
ambiguous retried; confirmed no charge blocked. How provider answers are classified
and what the caller does after a refusal are outside this contract.

## Loudness measurement lifecycle — MEDIA-LOUDNESS-MEASUREMENT-STEP-FUNCTION-001

Contract [loudness-measurement-step-function.json](loudness-measurement-step-function.json), producer
`scripts/verify-loudness-measurement-step.py`. The state ranges over the four constructors of MeasurementState and the event over
the three of MeasurementEvent, read from the source; the case expression on the pair
is read with its wildcard alternatives in order.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| measurement-steps | stepMeasurement(s, e) is the listed next state or Nothing, for all twelve pairs |
| superseded-is-final | s = superseded implies stepMeasurement(s, e) = Nothing |
| result-recorded-once | e /= supersede and s /= pending implies stepMeasurement(s, e) = Nothing |

Witnesses: pending measured; failed superseded; measured not measured again.
Controls: superseded reopened; failure recorded anywhere; superseding marks failed.
The database trigger, the worker that produces results and what superseding does to
the files are outside this contract.

## Store refund execution lifecycle — MKT-MERCH-REFUND-EXECUTION-STEP-FUNCTION-001

Contract [refund-execution-step-function.json](refund-execution-step-function.json), producer
`scripts/verify-refund-execution-step.py`. The state ranges over the four constructors of ExecutionState and the event over the
three of ExecutionEvent, read from the source; the clauses are read in order, the
last one refusing everything else.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| execution-steps | advanceExecution(s, e) is the listed next state or Nothing, for all twelve pairs |
| succeeded-is-final | s = succeeded implies advanceExecution(s, e) = Nothing |
| success-needs-verification | advanceExecution(s, e) = Just succeeded implies e = verified complete |
| never-back-to-executing | advanceExecution(s, e) /= Just executing |

Witnesses: provider named refund; readback verified; readback does not become
unknown. Controls: unlisted steps restart; named refund counts as success; succeeded
verified again. The provider transport, the permit that starts an execution and the
balances a refund holds are outside this contract.

## Google identity token segment characters — ID-GOOGLE-TOKEN-SEGMENT-CHAR-FUNCTION-001

Contract [google-token-segment-char-function.json](google-token-segment-char-function.json), producer
`scripts/verify-google-token-segment-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | validGoogleIdTokenSegmentChar(c) iff c is one of A to Z, a to z, 0 to 9 and the characters - _ |
| ascii-only | c beyond code point 127 implies not validGoogleIdTokenSegmentChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Sign-in email local part characters — AUTH-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [auth-email-local-char-function.json](auth-email-local-char-function.json), producer
`scripts/verify-auth-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidAuthEmailLocalChar(c) iff c is one of a to z, 0 to 9 and the characters ! # $ % & apostrophe * + / = ? ^ _ backtick { vertical bar } ~ . - |
| ascii-only | c beyond code point 127 implies not isValidAuthEmailLocalChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Sign-in email domain label characters — AUTH-EMAIL-DOMAIN-CHAR-FUNCTION-001

Contract [auth-email-domain-char-function.json](auth-email-domain-char-function.json), producer
`scripts/verify-auth-email-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidAuthDomainChar(c) iff c is one of a to z, 0 to 9 and the character - |
| ascii-only | c beyond code point 127 implies not isValidAuthDomainChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Tournament ASCII digit — EVT-TOURNAMENT-DIGIT-CHAR-FUNCTION-001

Contract [tournament-digit-char-function.json](tournament-digit-char-function.json), producer
`scripts/verify-tournament-digit-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiDigit(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Contract recipient email local part characters — CONTRACT-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [contract-email-local-char-function.json](contract-email-local-char-function.json), producer
`scripts/verify-contract-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidContractEmailLocalChar(c) iff c is one of a to z, 0 to 9 and the characters ! # $ % & apostrophe * + / = ? ^ _ backtick { vertical bar } ~ . - |
| ascii-only | c beyond code point 127 implies not isValidContractEmailLocalChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Contract recipient email domain label characters — CONTRACT-EMAIL-DOMAIN-CHAR-FUNCTION-001

Contract [contract-email-domain-char-function.json](contract-email-domain-char-function.json), producer
`scripts/verify-contract-email-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidContractEmailDomainChar(c) iff c is one of a to z, 0 to 9 and the character - |
| ascii-only | c beyond code point 127 implies not isValidContractEmailDomainChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Release identifier alphanumeric characters — MEDIA-RELEASE-ALPHANUMERIC-CHAR-FUNCTION-001

Contract [release-alphanumeric-char-function.json](release-alphanumeric-char-function.json), producer
`scripts/verify-release-alphanumeric-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiAlphaNum(c) iff c is one of a to z, A to Z and 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiAlphaNum(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Artist profile slug characters — ART-PROFILE-SLUG-CHAR-FUNCTION-001

Contract [artist-slug-char-function.json](artist-slug-char-function.json), producer
`scripts/verify-artist-slug-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isArtistProfileSlugAtom(c) iff c is one of a to z and 0 to 9 |
| ascii-only | c beyond code point 127 implies not isArtistProfileSlugAtom(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Academy slug characters — ACADEMY-SLUG-CHAR-FUNCTION-001

Contract [academy-slug-char-function.json](academy-slug-char-function.json), producer
`scripts/verify-academy-slug-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAcademySlugAtom(c) iff c is one of a to z and 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAcademySlugAtom(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Academy email local part characters — ACADEMY-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [academy-email-local-char-function.json](academy-email-local-char-function.json), producer
`scripts/verify-academy-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidAcademyEmailLocalChar(c) iff c is one of a to z, 0 to 9 and the characters ! # $ % & apostrophe * + / = ? ^ _ backtick { vertical bar } ~ . - |
| ascii-only | c beyond code point 127 implies not isValidAcademyEmailLocalChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Academy email domain label characters — ACADEMY-EMAIL-DOMAIN-CHAR-FUNCTION-001

Contract [academy-email-domain-char-function.json](academy-email-domain-char-function.json), producer
`scripts/verify-academy-email-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidAcademyEmailDomainChar(c) iff c is one of a to z, 0 to 9 and the character - |
| ascii-only | c beyond code point 127 implies not isValidAcademyEmailDomainChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Social sync label characters — SOCIAL-SYNC-LABEL-CHAR-FUNCTION-001

Contract [social-sync-label-char-function.json](social-sync-label-char-function.json), producer
`scripts/verify-social-sync-label-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isSocialSyncLabelChar(c) iff c is one of 0 to 9, a to z, A to Z and the characters - _ |
| ascii-only | c beyond code point 127 implies not isSocialSyncLabelChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Attachment content type parameter key characters — FEEDBACK-CONTENT-TYPE-KEY-CHAR-FUNCTION-001

Contract [feedback-content-type-key-char-function.json](feedback-content-type-key-char-function.json), producer
`scripts/verify-feedback-content-type-key-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isContentTypeParameterKeyChar(c) iff c is one of a to z, 0 to 9 and the characters - * |
| ascii-only | c beyond code point 127 implies not isContentTypeParameterKeyChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Attachment name path separators — FEEDBACK-PATH-SEPARATOR-CHAR-FUNCTION-001

Contract [feedback-path-separator-char-function.json](feedback-path-separator-char-function.json), producer
`scripts/verify-feedback-path-separator-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isPathSeparator(c) iff c is one of / to / and the character backslash |
| ascii-only | c beyond code point 127 implies not isPathSeparator(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Feedback email local part characters — FEEDBACK-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [feedback-email-local-char-function.json](feedback-email-local-char-function.json), producer
`scripts/verify-feedback-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidFeedbackEmailLocalChar(c) iff c is one of a to z, 0 to 9 and the characters ! # $ % & apostrophe * + / = ? ^ _ backtick { vertical bar } ~ . - |
| ascii-only | c beyond code point 127 implies not isValidFeedbackEmailLocalChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Feedback email domain label characters — FEEDBACK-EMAIL-DOMAIN-CHAR-FUNCTION-001

Contract [feedback-email-domain-char-function.json](feedback-email-domain-char-function.json), producer
`scripts/verify-feedback-email-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidDomainChar(c) iff c is one of a to z, 0 to 9 and the character - |
| ascii-only | c beyond code point 127 implies not isValidDomainChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Facebook Graph identifier characters — AUTH-FACEBOOK-GRAPH-ID-CHAR-FUNCTION-001

Contract [facebook-graph-id-char-function.json](facebook-graph-id-char-function.json), producer
`scripts/verify-facebook-graph-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isFacebookGraphIdChar(c) iff c is one of a to z, A to Z, 0 to 9 and the characters - _ |
| ascii-only | c beyond code point 127 implies not isFacebookGraphIdChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Instagram username letters and digits — AUTH-INSTAGRAM-USERNAME-CHAR-FUNCTION-001

Contract [instagram-username-char-function.json](instagram-username-char-function.json), producer
`scripts/verify-instagram-username-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isInstagramUsernameAtom(c) iff c is one of a to z and 0 to 9 |
| ascii-only | c beyond code point 127 implies not isInstagramUsernameAtom(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Proposal email local part characters — PROPOSAL-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [proposal-email-local-char-function.json](proposal-email-local-char-function.json), producer
`scripts/verify-proposal-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidProposalEmailLocalChar(c) iff c is one of a to z, 0 to 9 and the characters ! # $ % & apostrophe * + / = ? ^ _ backtick { vertical bar } ~ . - |
| ascii-only | c beyond code point 127 implies not isValidProposalEmailLocalChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Proposal email domain label characters — PROPOSAL-EMAIL-DOMAIN-CHAR-FUNCTION-001

Contract [proposal-email-domain-char-function.json](proposal-email-domain-char-function.json), producer
`scripts/verify-proposal-email-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidProposalDomainChar(c) iff c is one of a to z, 0 to 9 and the character - |
| ascii-only | c beyond code point 127 implies not isValidProposalDomainChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## School intake email local part characters — SCHOOL-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [school-email-local-char-function.json](school-email-local-char-function.json), producer
`scripts/verify-school-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidEmailLocalChar(c) iff c is one of a to z, 0 to 9 and the characters ! # $ % & apostrophe * + / = ? ^ _ backtick { vertical bar } ~ . - |
| ascii-only | c beyond code point 127 implies not isValidEmailLocalChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## School intake email domain label characters — SCHOOL-EMAIL-DOMAIN-CHAR-FUNCTION-001

Contract [school-email-domain-char-function.json](school-email-domain-char-function.json), producer
`scripts/verify-school-email-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidEmailDomainChar(c) iff c is one of a to z, 0 to 9 and the character - |
| ascii-only | c beyond code point 127 implies not isValidEmailDomainChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Inventory upload name path separators — INV-UPLOAD-PATH-SEPARATOR-CHAR-FUNCTION-001

Contract [inventory-path-separator-char-function.json](inventory-path-separator-char-function.json), producer
`scripts/verify-inventory-path-separator-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isPathSeparator(c) iff c is one of / to / and the character backslash |
| ascii-only | c beyond code point 127 implies not isPathSeparator(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Inventory upload name URL delimiters — INV-UPLOAD-URL-DELIMITER-CHAR-FUNCTION-001

Contract [inventory-url-delimiter-char-function.json](inventory-url-delimiter-char-function.json), producer
`scripts/verify-inventory-url-delimiter-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUrlDelimiterUploadNameChar(c) iff c is one of ? to ? and the characters # % |
| ascii-only | c beyond code point 127 implies not isUrlDelimiterUploadNameChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Inventory upload base name letters and digits — INV-UPLOAD-BASE-NAME-CHAR-FUNCTION-001

Contract [inventory-base-name-char-function.json](inventory-base-name-char-function.json), producer
`scripts/verify-inventory-base-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUploadBaseNameAtom(c) iff c is one of A to Z, a to z and 0 to 9 |
| ascii-only | c beyond code point 127 implies not isUploadBaseNameAtom(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Administrator-entered email local part characters — ADMIN-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [admin-email-local-char-function.json](admin-email-local-char-function.json), producer
`scripts/verify-admin-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidAdminEmailLocalChar(c) iff c is one of a to z, 0 to 9 and the characters ! # $ % & apostrophe * + / = ? ^ _ backtick { vertical bar } ~ . - |
| ascii-only | c beyond code point 127 implies not isValidAdminEmailLocalChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Administrator-entered email domain label characters — ADMIN-EMAIL-DOMAIN-CHAR-FUNCTION-001

Contract [admin-email-domain-char-function.json](admin-email-domain-char-function.json), producer
`scripts/verify-admin-email-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidAdminEmailDomainChar(c) iff c is one of a to z, 0 to 9 and the character - |
| ascii-only | c beyond code point 127 implies not isValidAdminEmailDomainChar(c) |

Witnesses: listed character accepted; space refused; accented letter refused.
Controls: listed character refused; accented letter accepted. The rules on the whole
value (length, first and last character, structure) and what callers do with a
refusal are outside this contract.

## Academy non-visible characters — ACADEMY-NON-VISIBLE-CHAR-FUNCTION-001

Contract [academy-non-visible-char-function.json](academy-non-visible-char-function.json), producer
`scripts/verify-academy-non-visible-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| outside-visible-ascii | flagged(c) iff c <= 32 or c >= 127 |
| visible-ascii-passes | 33 <= c <= 126 implies not flagged(c) |

Witnesses: space flagged; delete flagged; accented letter flagged; tilde passes.
Controls: space passes; tilde flagged. Which fields the callers check with it and
what they do with a flagged character are outside this contract.

## Sign-in throttle limits — AUTH-THROTTLE-LIMIT-FUNCTION-001

Contract [throttle-limit-function.json](throttle-limit-function.json), producer
`scripts/verify-throttle-limit.py`. The scope ranges over the three constructors of AuthThrottleScope, read from the
source.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| listed-limits | limit(login failure) = 10, limit(sign-up) = 5, limit(password reset) = 5 |
| limits-positive | limit(s) >= 1 |

Witnesses: ten failed logins; five sign ups. Controls: hundred failed logins; no
sign ups. What counts as an attempt, the keys the attempts are counted under and the
window are outside this contract.

## Sign-in throttle windows — AUTH-THROTTLE-WINDOW-FUNCTION-001

Contract [throttle-window-function.json](throttle-window-function.json), producer
`scripts/verify-throttle-window.py`. The scope ranges over the three constructors of AuthThrottleScope, read from the
source; the products are computed in Integer.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| listed-windows | window(login failure) = 900, window(sign-up) = 3600, window(password reset) = 3600 |
| window-bounds | 900 <= window(s) <= 3600 |

Witnesses: quarter hour for logins; hour for resets. Controls: minute and a half for
logins; half hour for sign ups. The alignment of a window to the clock and the retry
time reported to the client are outside this contract.

## Sign-in throttle lock-out — AUTH-THROTTLE-LOCKED-OUT-FUNCTION-001

Contract [throttle-locked-out-function.json](throttle-locked-out-function.json), producer
`scripts/verify-throttle-locked-out.py`. The scope ranges over the three constructors of AuthThrottleScope and the count over
every signed 64-bit value; authThrottleLimit is read from its own definition.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| locked-at-the-limit | lockedOut(s, n) iff n >= limit(s) |
| not-locked-below-five | n <= 4 implies not lockedOut(s, n) |

Witnesses: tenth failed login locks; ninth failed login does not; fifth sign up
locks. Controls: one attempt more; three sign ups. When the count is read and what
the client is told are outside this contract.

## Sign-in throttle over the limit — AUTH-THROTTLE-OVER-LIMIT-FUNCTION-001

Contract [throttle-over-limit-function.json](throttle-over-limit-function.json), producer
`scripts/verify-throttle-over-limit.py`. The scope ranges over the three constructors of AuthThrottleScope and the count over
every signed 64-bit value; authThrottleLimit is read from its own definition.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| over-beyond-the-limit | overLimit(s, n) iff n > limit(s) |
| limit-itself-served | n <= 5 implies not overLimit(s, n) |

Witnesses: sixth sign up refused; fifth sign up served; tenth failed login served.
Controls: limit itself refused; twenty failed logins. When an attempt is consumed
and what the client is told are outside this contract.

## Login counter limits — AUTH-LOGIN-COUNTER-LIMIT-FUNCTION-001

Contract [login-counter-limit-function.json](login-counter-limit-function.json), producer
`scripts/verify-login-counter-limit.py`. The counter ranges over the three constructors of LoginCounter, read from the source
and compared in declaration order.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| listed-limits | limit(identifier at address) = 10, limit(address) = 50, limit(identifier) = 100 |
| wider-counter-not-lower | a declared before b implies limit(a) <= limit(b) |

Witnesses: ten for identifier at address; hundred for identifier. Controls: address
below pair; thousand for identifier. How the address and the identifier of a request
are derived and which counters a request touches are outside this contract.

## Calendar: is calendar id url delimiter — INTEG-API-CALENDAR-IS-CALENDAR-ID-URL-DELIMITER-FUNCTION-001

Contract [api-calendar-is-calendar-id-url-delimiter-function.json](api-calendar-is-calendar-id-url-delimiter-function.json), producer
`scripts/verify-api-calendar-is-calendar-id-url-delimiter.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isCalendarIdUrlDelimiter(c) iff c is one of / and ? |
| ascii-only | c beyond code point 127 implies not isCalendarIdUrlDelimiter(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## SocialEventsAPI: is path separator — EVT-API-SOCIAL-EVENTS-API-IS-PATH-SEPARATOR-FUNCTION-001

Contract [api-social-events-api-is-path-separator-function.json](api-social-events-api-is-path-separator-function.json), producer
`scripts/verify-api-social-events-api-is-path-separator.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isPathSeparator(c) iff c is one of / and backslash |
| ascii-only | c beyond code point 127 implies not isPathSeparator(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## SocialEventsAPI: is url delimiter upload name char — EVT-API-SOCIAL-EVENTS-API-IS-URL-DELIMITER-UPLOAD-NAME-CHAR-FUNCTION-001

Contract [api-social-events-api-is-url-delimiter-upload-name-char-function.json](api-social-events-api-is-url-delimiter-upload-name-char-function.json), producer
`scripts/verify-api-social-events-api-is-url-delimiter-upload-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUrlDelimiterUploadNameChar(c) iff c is one of #, % and ? |
| ascii-only | c beyond code point 127 implies not isUrlDelimiterUploadNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is meta reply graph node id char — AUTH-API-TYPES-IS-META-REPLY-GRAPH-NODE-ID-CHAR-FUNCTION-001

Contract [api-types-is-meta-reply-graph-node-id-char-function.json](api-types-is-meta-reply-graph-node-id-char-function.json), producer
`scripts/verify-api-types-is-meta-reply-graph-node-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isMetaReplyGraphNodeIdAtom is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isMetaReplyGraphNodeIdChar(c) iff c is one of - to ., 0 to 9, A to Z, _ and a to z |
| ascii-only | c beyond code point 127 implies not isMetaReplyGraphNodeIdChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is meta reply graph node id atom — AUTH-API-TYPES-IS-META-REPLY-GRAPH-NODE-ID-ATOM-FUNCTION-001

Contract [api-types-is-meta-reply-graph-node-id-atom-function.json](api-types-is-meta-reply-graph-node-id-atom-function.json), producer
`scripts/verify-api-types-is-meta-reply-graph-node-id-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isMetaReplyGraphNodeIdAtom(c) iff c is one of 0 to 9, A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isMetaReplyGraphNodeIdAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is ascii meta reply identifier char — AUTH-API-TYPES-IS-ASCII-META-REPLY-IDENTIFIER-CHAR-FUNCTION-001

Contract [api-types-is-ascii-meta-reply-identifier-char-function.json](api-types-is-ascii-meta-reply-identifier-char-function.json), producer
`scripts/verify-api-types-is-ascii-meta-reply-identifier-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiMetaReplyIdentifierChar(c) iff c is one of U+0000 to U+007F |
| ascii-only | c beyond code point 127 implies not isAsciiMetaReplyIdentifierChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is unsupported meta reply control — AUTH-API-TYPES-IS-UNSUPPORTED-META-REPLY-CONTROL-FUNCTION-001

Contract [api-types-is-unsupported-meta-reply-control-function.json](api-types-is-unsupported-meta-reply-control-function.json), producer
`scripts/verify-api-types-is-unsupported-meta-reply-control.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedMetaReplyControl(c) iff c is one of U+0000 to U+0008, U+000B to U+000C, U+000E to U+001F and U+007F to U+009F |
| bounded-above | c above U+009F implies not isUnsupportedMetaReplyControl(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is marketplace phone digit — AUTH-API-TYPES-IS-MARKETPLACE-PHONE-DIGIT-FUNCTION-001

Contract [api-types-is-marketplace-phone-digit-function.json](api-types-is-marketplace-phone-digit-function.json), producer
`scripts/verify-api-types-is-marketplace-phone-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isMarketplacePhoneDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isMarketplacePhoneDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is valid marketplace email local char — AUTH-API-TYPES-IS-VALID-MARKETPLACE-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [api-types-is-valid-marketplace-email-local-char-function.json](api-types-is-valid-marketplace-email-local-char-function.json), producer
`scripts/verify-api-types-is-valid-marketplace-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isAsciiDigitChar is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidMarketplaceEmailLocalChar(c) iff c is one of !, # to apostrophe, * to +, - to 9, =, ? and ^ to ~ |
| ascii-only | c beyond code point 127 implies not isValidMarketplaceEmailLocalChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is valid marketplace email domain char — AUTH-API-TYPES-IS-VALID-MARKETPLACE-EMAIL-DOMAIN-CHAR-FUNCTION-001

Contract [api-types-is-valid-marketplace-email-domain-char-function.json](api-types-is-valid-marketplace-email-domain-char-function.json), producer
`scripts/verify-api-types-is-valid-marketplace-email-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isAsciiDigitChar is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidMarketplaceEmailDomainChar(c) iff c is one of -, 0 to 9 and a to z |
| ascii-only | c beyond code point 127 implies not isValidMarketplaceEmailDomainChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is pay pal capture paypal id atom — AUTH-API-TYPES-IS-PAY-PAL-CAPTURE-PAYPAL-ID-ATOM-FUNCTION-001

Contract [api-types-is-pay-pal-capture-paypal-id-atom-function.json](api-types-is-pay-pal-capture-paypal-id-atom-function.json), producer
`scripts/verify-api-types-is-pay-pal-capture-paypal-id-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isAsciiDigitChar is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isPayPalCapturePaypalIdAtom(c) iff c is one of 0 to 9, A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isPayPalCapturePaypalIdAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is pay pal capture paypal id char — AUTH-API-TYPES-IS-PAY-PAL-CAPTURE-PAYPAL-ID-CHAR-FUNCTION-001

Contract [api-types-is-pay-pal-capture-paypal-id-char-function.json](api-types-is-pay-pal-capture-paypal-id-char-function.json), producer
`scripts/verify-api-types-is-pay-pal-capture-paypal-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isPayPalCapturePaypalIdAtom, isAsciiDigitChar are read from the same
module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isPayPalCapturePaypalIdChar(c) iff c is one of -, 0 to 9, A to Z, _ and a to z |
| ascii-only | c beyond code point 127 implies not isPayPalCapturePaypalIdChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is ascii digit char — AUTH-API-TYPES-IS-ASCII-DIGIT-CHAR-FUNCTION-001

Contract [api-types-is-ascii-digit-char-function.json](api-types-is-ascii-digit-char-function.json), producer
`scripts/verify-api-types-is-ascii-digit-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiDigitChar(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiDigitChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## WhatsApp: is valid email local char — PRIV-API-WHATS-APP-IS-VALID-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [api-whats-app-is-valid-email-local-char-function.json](api-whats-app-is-valid-email-local-char-function.json), producer
`scripts/verify-api-whats-app-is-valid-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidEmailLocalChar(c) iff c is one of !, # to apostrophe, * to +, - to 9, =, ? and ^ to ~ |
| ascii-only | c beyond code point 127 implies not isValidEmailLocalChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Config: is ascii digit — AUTH-CONFIG-IS-ASCII-DIGIT-FUNCTION-001

Contract [config-is-ascii-digit-function.json](config-is-ascii-digit-function.json), producer
`scripts/verify-config-is-ascii-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## CoursePhone: is ascii digit — COURSE-COURSE-PHONE-IS-ASCII-DIGIT-FUNCTION-001

Contract [course-phone-is-ascii-digit-function.json](course-phone-is-ascii-digit-function.json), producer
`scripts/verify-course-phone-is-ascii-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Metadata: is ascii phone digit — COURSE-COURSES-METADATA-IS-ASCII-PHONE-DIGIT-FUNCTION-001

Contract [courses-metadata-is-ascii-phone-digit-function.json](courses-metadata-is-ascii-phone-digit-function.json), producer
`scripts/verify-courses-metadata-is-ascii-phone-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiPhoneDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiPhoneDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## PublicMetadata: is ascii phone digit — PRIV-COURSES-PUBLIC-METADATA-IS-ASCII-PHONE-DIGIT-FUNCTION-001

Contract [courses-public-metadata-is-ascii-phone-digit-function.json](courses-public-metadata-is-ascii-phone-digit-function.json), producer
`scripts/verify-courses-public-metadata-is-ascii-phone-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiPhoneDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiPhoneDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## SocialEventsDTO: is ascii digit text — EVT-DTO-SOCIAL-EVENTS-DTO-IS-ASCII-DIGIT-TEXT-FUNCTION-001

Contract [dto-social-events-dto-is-ascii-digit-text-function.json](dto-social-events-dto-is-ascii-digit-text-function.json), producer
`scripts/verify-dto-social-events-dto-is-ascii-digit-text.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiDigitText(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiDigitText(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Artist: is artist profile slug char — AUTH-PROFILES-ARTIST-IS-ARTIST-PROFILE-SLUG-CHAR-FUNCTION-001

Contract [profiles-artist-is-artist-profile-slug-char-function.json](profiles-artist-is-artist-profile-slug-char-function.json), producer
`scripts/verify-profiles-artist-is-artist-profile-slug-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isArtistProfileSlugAtom is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isArtistProfileSlugChar(c) iff c is one of -, 0 to 9 and a to z |
| ascii-only | c beyond code point 127 implies not isArtistProfileSlugChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## PublicUrl: is valid email domain char — PRIV-PUBLIC-URL-IS-VALID-EMAIL-DOMAIN-CHAR-FUNCTION-001

Contract [public-url-is-valid-email-domain-char-function.json](public-url-is-valid-email-domain-char-function.json), producer
`scripts/verify-public-url-is-valid-email-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidEmailDomainChar(c) iff c is one of -, 0 to 9 and a to z |
| ascii-only | c beyond code point 127 implies not isValidEmailDomainChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Academy: is academy slug char — AUTH-ROUTES-ACADEMY-IS-ACADEMY-SLUG-CHAR-FUNCTION-001

Contract [routes-academy-is-academy-slug-char-function.json](routes-academy-is-academy-slug-char-function.json), producer
`scripts/verify-routes-academy-is-academy-slug-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isAcademySlugAtom is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAcademySlugChar(c) iff c is one of -, 0 to 9 and a to z |
| ascii-only | c beyond code point 127 implies not isAcademySlugChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## MusicReleaseCommerce: is ascii upper — PAY-SERVER-MUSIC-RELEASE-COMMERCE-IS-ASCII-UPPER-FUNCTION-001

Contract [server-music-release-commerce-is-ascii-upper-function.json](server-music-release-commerce-is-ascii-upper-function.json), producer
`scripts/verify-server-music-release-commerce-is-ascii-upper.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiUpper(c) iff c is one of A to Z |
| ascii-only | c beyond code point 127 implies not isAsciiUpper(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAuth: is ascii phone digit — ID-SERVER-AUTH-IS-ASCII-PHONE-DIGIT-FUNCTION-001

Contract [server-auth-is-ascii-phone-digit-function.json](server-auth-is-ascii-phone-digit-function.json), producer
`scripts/verify-server-auth-is-ascii-phone-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiPhoneDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiPhoneDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is valid checkout holder email local char — PRIV-SERVER-EXTRA-IS-VALID-CHECKOUT-HOLDER-EMAIL-LOCAL-CHAR-FUNCTION-001

Contract [server-extra-is-valid-checkout-holder-email-local-char-function.json](server-extra-is-valid-checkout-holder-email-local-char-function.json), producer
`scripts/verify-server-extra-is-valid-checkout-holder-email-local-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidCheckoutHolderEmailLocalChar(c) iff c is one of !, # to apostrophe, * to +, - to 9, =, ? and ^ to ~ |
| ascii-only | c beyond code point 127 implies not isValidCheckoutHolderEmailLocalChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is valid checkout holder domain char — PRIV-SERVER-EXTRA-IS-VALID-CHECKOUT-HOLDER-DOMAIN-CHAR-FUNCTION-001

Contract [server-extra-is-valid-checkout-holder-domain-char-function.json](server-extra-is-valid-checkout-holder-domain-char-function.json), producer
`scripts/verify-server-extra-is-valid-checkout-holder-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidCheckoutHolderDomainChar(c) iff c is one of -, 0 to 9 and a to z |
| ascii-only | c beyond code point 127 implies not isValidCheckoutHolderDomainChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsupported message control — PRIV-SERVER-EXTRA-IS-UNSUPPORTED-MESSAGE-CONTROL-FUNCTION-001

Contract [server-extra-is-unsupported-message-control-function.json](server-extra-is-unsupported-message-control-function.json), producer
`scripts/verify-server-extra-is-unsupported-message-control.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedMessageControl(c) iff c is one of U+0000 to U+0008, U+000B to U+000C, U+000E to U+001F and U+007F to U+009F |
| bounded-above | c above U+009F implies not isUnsupportedMessageControl(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is graph node id char — PRIV-SERVER-EXTRA-IS-GRAPH-NODE-ID-CHAR-FUNCTION-001

Contract [server-extra-is-graph-node-id-char-function.json](server-extra-is-graph-node-id-char-function.json), producer
`scripts/verify-server-extra-is-graph-node-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isGraphNodeIdAtom is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isGraphNodeIdChar(c) iff c is one of - to ., 0 to 9, A to Z, _ and a to z |
| ascii-only | c beyond code point 127 implies not isGraphNodeIdChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInstagramOAuth: is instagram username char — AUTH-SERVER-INSTAGRAM-O-AUTH-IS-INSTAGRAM-USERNAME-CHAR-FUNCTION-001

Contract [server-instagram-o-auth-is-instagram-username-char-function.json](server-instagram-o-auth-is-instagram-username-char-function.json), producer
`scripts/verify-server-instagram-o-auth-is-instagram-username-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isInstagramUsernameAtom is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isInstagramUsernameChar(c) iff c is one of ., 0 to 9, _ and a to z |
| ascii-only | c beyond code point 127 implies not isInstagramUsernameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInstagramOAuth: is ascii digit — AUTH-SERVER-INSTAGRAM-O-AUTH-IS-ASCII-DIGIT-FUNCTION-001

Contract [server-instagram-o-auth-is-ascii-digit-function.json](server-instagram-o-auth-is-ascii-digit-function.json), producer
`scripts/verify-server-instagram-o-auth-is-ascii-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerLiveSessions: is path separator — MEDIA-SERVER-LIVE-SESSIONS-IS-PATH-SEPARATOR-FUNCTION-001

Contract [server-live-sessions-is-path-separator-function.json](server-live-sessions-is-path-separator-function.json), producer
`scripts/verify-server-live-sessions-is-path-separator.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isPathSeparator(c) iff c is one of / and backslash |
| ascii-only | c beyond code point 127 implies not isPathSeparator(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: invalid header text char — MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-HEADER-TEXT-CHAR-FUNCTION-001

Contract [services-facebook-messaging-invalid-header-text-char-function.json](services-facebook-messaging-invalid-header-text-char-function.json), producer
`scripts/verify-services-facebook-messaging-invalid-header-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidHeaderTextChar(c) iff c is one of U+0000 to space and U+007F to U+10FFFF |
| upper-range-whole | c from U+007F upward implies invalidHeaderTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point excluded. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: invalid message body control char — MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-MESSAGE-BODY-CONTROL-CHAR-FUNCTION-001

Contract [services-facebook-messaging-invalid-message-body-control-char-function.json](services-facebook-messaging-invalid-message-body-control-char-function.json), producer
`scripts/verify-services-facebook-messaging-invalid-message-body-control-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidMessageBodyControlChar(c) iff c is one of U+0000 to U+0008, U+000B to U+000C, U+000E to U+001F and U+007F to U+009F |
| bounded-above | c above U+009F implies not invalidMessageBodyControlChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: is graph node id char — MSG-SERVICES-FACEBOOK-MESSAGING-IS-GRAPH-NODE-ID-CHAR-FUNCTION-001

Contract [services-facebook-messaging-is-graph-node-id-char-function.json](services-facebook-messaging-is-graph-node-id-char-function.json), producer
`scripts/verify-services-facebook-messaging-is-graph-node-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isGraphNodeIdAtom is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isGraphNodeIdChar(c) iff c is one of - to ., 0 to 9, A to Z, _ and a to z |
| ascii-only | c beyond code point 127 implies not isGraphNodeIdChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramMessaging: invalid message body control char — MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-MESSAGE-BODY-CONTROL-CHAR-FUNCTION-001

Contract [services-instagram-messaging-invalid-message-body-control-char-function.json](services-instagram-messaging-invalid-message-body-control-char-function.json), producer
`scripts/verify-services-instagram-messaging-invalid-message-body-control-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidMessageBodyControlChar(c) iff c is one of U+0000 to U+0008, U+000B to U+000C, U+000E to U+001F and U+007F to U+009F |
| bounded-above | c above U+009F implies not invalidMessageBodyControlChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramMessaging: is graph node id char — MSG-SERVICES-INSTAGRAM-MESSAGING-IS-GRAPH-NODE-ID-CHAR-FUNCTION-001

Contract [services-instagram-messaging-is-graph-node-id-char-function.json](services-instagram-messaging-is-graph-node-id-char-function.json), producer
`scripts/verify-services-instagram-messaging-is-graph-node-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isGraphNodeIdAtom is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isGraphNodeIdChar(c) iff c is one of - to ., 0 to 9, A to Z, _ and a to z |
| ascii-only | c beyond code point 127 implies not isGraphNodeIdChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramSync: is visible ascii token char — SOCIAL-SERVICES-INSTAGRAM-SYNC-IS-VISIBLE-ASCII-TOKEN-CHAR-FUNCTION-001

Contract [services-instagram-sync-is-visible-ascii-token-char-function.json](services-instagram-sync-is-visible-ascii-token-char-function.json), producer
`scripts/verify-services-instagram-sync-is-visible-ascii-token-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isVisibleAsciiTokenChar(c) iff c is one of ! to ~ |
| ascii-only | c beyond code point 127 implies not isVisibleAsciiTokenChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Stripe: is stripe id char — AUTH-SERVICES-STRIPE-IS-STRIPE-ID-CHAR-FUNCTION-001

Contract [services-stripe-is-stripe-id-char-function.json](services-stripe-is-stripe-id-char-function.json), producer
`scripts/verify-services-stripe-is-stripe-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isAsciiLowerChar, isAsciiUpperChar, isAsciiDigitChar are read from the
same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isStripeIdChar(c) iff c is one of 0 to 9, A to Z, _ and a to z |
| ascii-only | c beyond code point 127 implies not isStripeIdChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Stripe: is ascii lower char — AUTH-SERVICES-STRIPE-IS-ASCII-LOWER-CHAR-FUNCTION-001

Contract [services-stripe-is-ascii-lower-char-function.json](services-stripe-is-ascii-lower-char-function.json), producer
`scripts/verify-services-stripe-is-ascii-lower-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiLowerChar(c) iff c is one of a to z |
| ascii-only | c beyond code point 127 implies not isAsciiLowerChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Stripe: is ascii upper char — AUTH-SERVICES-STRIPE-IS-ASCII-UPPER-CHAR-FUNCTION-001

Contract [services-stripe-is-ascii-upper-char-function.json](services-stripe-is-ascii-upper-char-function.json), producer
`scripts/verify-services-stripe-is-ascii-upper-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiUpperChar(c) iff c is one of A to Z |
| ascii-only | c beyond code point 127 implies not isAsciiUpperChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Stripe: is ascii digit char — AUTH-SERVICES-STRIPE-IS-ASCII-DIGIT-CHAR-FUNCTION-001

Contract [services-stripe-is-ascii-digit-char-function.json](services-stripe-is-ascii-digit-char-function.json), producer
`scripts/verify-services-stripe-is-ascii-digit-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiDigitChar(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiDigitChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Client: invalid message body control char — MSG-WHATS-APP-CLIENT-INVALID-MESSAGE-BODY-CONTROL-CHAR-FUNCTION-001

Contract [whats-app-client-invalid-message-body-control-char-function.json](whats-app-client-invalid-message-body-control-char-function.json), producer
`scripts/verify-whats-app-client-invalid-message-body-control-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidMessageBodyControlChar(c) iff c is one of U+0000 to U+0008, U+000B to U+000C, U+000E to U+001F and U+007F to U+009F |
| bounded-above | c above U+009F implies not invalidMessageBodyControlChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Client: is ascii digit — MSG-WHATS-APP-CLIENT-IS-ASCII-DIGIT-FUNCTION-001

Contract [whats-app-client-is-ascii-digit-function.json](whats-app-client-is-ascii-digit-function.json), producer
`scripts/verify-whats-app-client-is-ascii-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Client: is visible ascii header char — MSG-WHATS-APP-CLIENT-IS-VISIBLE-ASCII-HEADER-CHAR-FUNCTION-001

Contract [whats-app-client-is-visible-ascii-header-char-function.json](whats-app-client-is-visible-ascii-header-char-function.json), producer
`scripts/verify-whats-app-client-is-visible-ascii-header-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isVisibleAsciiHeaderChar(c) iff c is one of ! to ~ |
| ascii-only | c beyond code point 127 implies not isVisibleAsciiHeaderChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## History: is ascii digit — MSG-WHATS-APP-HISTORY-IS-ASCII-DIGIT-FUNCTION-001

Contract [whats-app-history-is-ascii-digit-function.json](whats-app-history-is-ascii-digit-function.json), producer
`scripts/verify-whats-app-history-is-ascii-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiDigit(c) iff c is one of 0 to 9 |
| ascii-only | c beyond code point 127 implies not isAsciiDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## History: is whats app delivery status char — MSG-WHATS-APP-HISTORY-IS-WHATS-APP-DELIVERY-STATUS-CHAR-FUNCTION-001

Contract [whats-app-history-is-whats-app-delivery-status-char-function.json](whats-app-history-is-whats-app-delivery-status-char-function.json), producer
`scripts/verify-whats-app-history-is-whats-app-delivery-status-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges. isAsciiLower, isAsciiDigit are read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isWhatsAppDeliveryStatusChar(c) iff c is one of -, 0 to 9, _ and a to z |
| ascii-only | c beyond code point 127 implies not isWhatsAppDeliveryStatusChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## History: is ascii lower — MSG-WHATS-APP-HISTORY-IS-ASCII-LOWER-FUNCTION-001

Contract [whats-app-history-is-ascii-lower-function.json](whats-app-history-is-ascii-lower-function.json), producer
`scripts/verify-whats-app-history-is-ascii-lower.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiLower(c) iff c is one of a to z |
| ascii-only | c beyond code point 127 implies not isAsciiLower(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Calendar: is hidden calendar id char — INTEG-API-CALENDAR-IS-HIDDEN-CALENDAR-ID-CHAR-FUNCTION-001

Contract [api-calendar-is-hidden-calendar-id-char-function.json](api-calendar-is-hidden-calendar-id-char-function.json), producer
`scripts/verify-api-calendar-is-hidden-calendar-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenCalendarIdChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenCalendarIdChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Drive: is hidden formatting char — MEDIA-API-DRIVE-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001

Contract [api-drive-is-hidden-formatting-char-function.json](api-drive-is-hidden-formatting-char-function.json), producer
`scripts/verify-api-drive-is-hidden-formatting-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenFormattingChar(c) iff c is one of every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenFormattingChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## SocialEventsAPI: is stable upload base name atom — EVT-API-SOCIAL-EVENTS-API-IS-STABLE-UPLOAD-BASE-NAME-ATOM-FUNCTION-001

Contract [api-social-events-api-is-stable-upload-base-name-atom-function.json](api-social-events-api-is-stable-upload-base-name-atom-function.json), producer
`scripts/verify-api-social-events-api-is-stable-upload-base-name-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isStableUploadBaseNameAtom(c) iff c is one of 0 to 9, A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isStableUploadBaseNameAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is hidden meta reply text char — AUTH-API-TYPES-IS-HIDDEN-META-REPLY-TEXT-CHAR-FUNCTION-001

Contract [api-types-is-hidden-meta-reply-text-char-function.json](api-types-is-hidden-meta-reply-text-char-function.json), producer
`scripts/verify-api-types-is-hidden-meta-reply-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenMetaReplyTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenMetaReplyTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is hidden drive o auth request token char — AUTH-API-TYPES-IS-HIDDEN-DRIVE-O-AUTH-REQUEST-TOKEN-CHAR-FUNCTION-001

Contract [api-types-is-hidden-drive-o-auth-request-token-char-function.json](api-types-is-hidden-drive-o-auth-request-token-char-function.json), producer
`scripts/verify-api-types-is-hidden-drive-o-auth-request-token-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenDriveOAuthRequestTokenChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenDriveOAuthRequestTokenChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## WhatsApp: is valid domain char — PRIV-API-WHATS-APP-IS-VALID-DOMAIN-CHAR-FUNCTION-001

Contract [api-whats-app-is-valid-domain-char-function.json](api-whats-app-is-valid-domain-char-function.json), producer
`scripts/verify-api-whats-app-is-valid-domain-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidDomainChar(c) iff c is one of -, 0 to 9, A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isValidDomainChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## WhatsApp: is valid lead completion token char — PRIV-API-WHATS-APP-IS-VALID-LEAD-COMPLETION-TOKEN-CHAR-FUNCTION-001

Contract [api-whats-app-is-valid-lead-completion-token-char-function.json](api-whats-app-is-valid-lead-completion-token-char-function.json), producer
`scripts/verify-api-whats-app-is-valid-lead-completion-token-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidLeadCompletionTokenChar(c) iff c is one of 0 to 9, A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isValidLeadCompletionTokenChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## WhatsApp: is unsafe lead completion name char — PRIV-API-WHATS-APP-IS-UNSAFE-LEAD-COMPLETION-NAME-CHAR-FUNCTION-001

Contract [api-whats-app-is-unsafe-lead-completion-name-char-function.json](api-whats-app-is-unsafe-lead-completion-name-char-function.json), producer
`scripts/verify-api-whats-app-is-unsafe-lead-completion-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0. isHiddenFormattingChar, isNonAsciiSpace are read from the
same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeLeadCompletionNameChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeLeadCompletionNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## WhatsApp: is non ascii space — PRIV-API-WHATS-APP-IS-NON-ASCII-SPACE-FUNCTION-001

Contract [api-whats-app-is-non-ascii-space-function.json](api-whats-app-is-non-ascii-space-function.json), producer
`scripts/verify-api-whats-app-is-non-ascii-space.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isNonAsciiSpace(c) iff c is one of every character of general category Space except space |
| bounded-above | c above U+3000 implies not isNonAsciiSpace(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## WhatsApp: is hidden formatting char — PRIV-API-WHATS-APP-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001

Contract [api-whats-app-is-hidden-formatting-char-function.json](api-whats-app-is-hidden-formatting-char-function.json), producer
`scripts/verify-api-whats-app-is-hidden-formatting-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenFormattingChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenFormattingChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Config: is hidden connection url char — AUTH-CONFIG-IS-HIDDEN-CONNECTION-URL-CHAR-FUNCTION-001

Contract [config-is-hidden-connection-url-char-function.json](config-is-hidden-connection-url-char-function.json), producer
`scripts/verify-config-is-hidden-connection-url-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenConnectionUrlChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenConnectionUrlChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## SemanticSearch: is phone char — DIR-DIRECTORY-SEMANTIC-SEARCH-IS-PHONE-CHAR-FUNCTION-001

Contract [directory-semantic-search-is-phone-char-function.json](directory-semantic-search-is-phone-char-function.json), producer
`scripts/verify-directory-semantic-search-is-phone-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isPhoneChar(c) iff c is one of ( to ), +, - to 9 and U+00B7; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not isPhoneChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## DriveOAuthClient: is hidden drive o auth token char — MEDIA-DRIVE-O-AUTH-CLIENT-IS-HIDDEN-DRIVE-O-AUTH-TOKEN-CHAR-FUNCTION-001

Contract [drive-o-auth-client-is-hidden-drive-o-auth-token-char-function.json](drive-o-auth-client-is-hidden-drive-o-auth-token-char-function.json), producer
`scripts/verify-drive-o-auth-client-is-hidden-drive-o-auth-token-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenDriveOAuthTokenChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenDriveOAuthTokenChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Domain: is ascii alpha — MEDIA-MUSIC-RELEASE-DOMAIN-IS-ASCII-ALPHA-FUNCTION-001

Contract [music-release-domain-is-ascii-alpha-function.json](music-release-domain-is-ascii-alpha-function.json), producer
`scripts/verify-music-release-domain-is-ascii-alpha.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiAlpha(c) iff c is one of A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isAsciiAlpha(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Domain: is ascii alpha num — MEDIA-MUSIC-RELEASE-DOMAIN-IS-ASCII-ALPHA-NUM-FUNCTION-001

Contract [music-release-domain-is-ascii-alpha-num-function.json](music-release-domain-is-ascii-alpha-num-function.json), producer
`scripts/verify-music-release-domain-is-ascii-alpha-num.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiAlphaNum(c) iff c is one of 0 to 9, A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isAsciiAlphaNum(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## RagStore: is open ai embedding secret atom — AUTH-RAG-STORE-IS-OPEN-AI-EMBEDDING-SECRET-ATOM-FUNCTION-001

Contract [rag-store-is-open-ai-embedding-confidential-atom-function.json](rag-store-is-open-ai-embedding-confidential-atom-function.json), producer
`scripts/verify-rag-store-is-open-ai-embedding-confidential-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isOpenAIEmbeddingSecretAtom(c) iff c is one of +, - to /, =, _ and ~; every character for which Data.Char.isAlphaNum holds |
| bounded-above | c above U+323AF implies not isOpenAIEmbeddingSecretAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## RagStore: is unquoted open ai embedding secret value end — AUTH-RAG-STORE-IS-UNQUOTED-OPEN-AI-EMBEDDING-SECRET-VALUE-END-FUNCTION-001

Contract [rag-store-is-unquoted-open-ai-embedding-confidential-value-end-function.json](rag-store-is-unquoted-open-ai-embedding-confidential-value-end-function.json), producer
`scripts/verify-rag-store-is-unquoted-open-ai-embedding-confidential-value-end.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnquotedOpenAIEmbeddingSecretValueEnd(c) iff c is one of &, comma, semicolon, ] and }; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not isUnquotedOpenAIEmbeddingSecretValueEnd(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## CourseCheckout: unsafe text character — COURSE-SERVER-COURSE-CHECKOUT-UNSAFE-TEXT-CHARACTER-FUNCTION-001

Contract [server-course-checkout-unsafe-text-character-function.json](server-course-checkout-unsafe-text-character-function.json), producer
`scripts/verify-server-course-checkout-unsafe-text-character.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | unsafeTextCharacter(c) iff c is one of every character of general category Control; every character for which Data.Char.isSpace holds except space |
| bounded-above | c above U+3000 implies not unsafeTextCharacter(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## SocialSync: is hidden social sync identity char — SOCIAL-SERVER-SOCIAL-SYNC-IS-HIDDEN-SOCIAL-SYNC-IDENTITY-CHAR-FUNCTION-001

Contract [server-social-sync-is-hidden-social-sync-identity-char-function.json](server-social-sync-is-hidden-social-sync-identity-char-function.json), producer
`scripts/verify-server-social-sync-is-hidden-social-sync-identity-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenSocialSyncIdentityChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenSocialSyncIdentityChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAdmin: is admin hidden format char — ID-SERVER-ADMIN-IS-ADMIN-HIDDEN-FORMAT-CHAR-FUNCTION-001

Contract [server-admin-is-admin-hidden-format-char-function.json](server-admin-is-admin-hidden-format-char-function.json), producer
`scripts/verify-server-admin-is-admin-hidden-format-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAdminHiddenFormatChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isAdminHiddenFormatChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAdmin: is hidden admin text char — ID-SERVER-ADMIN-IS-HIDDEN-ADMIN-TEXT-CHAR-FUNCTION-001

Contract [server-admin-is-hidden-admin-text-char-function.json](server-admin-is-hidden-admin-text-char-function.json), producer
`scripts/verify-server-admin-is-hidden-admin-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenAdminTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenAdminTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAdmin: is admin username char — ID-SERVER-ADMIN-IS-ADMIN-USERNAME-CHAR-FUNCTION-001

Contract [server-admin-is-admin-username-char-function.json](server-admin-is-admin-username-char-function.json), producer
`scripts/verify-server-admin-is-admin-username-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAdminUsernameChar(c) iff c is one of - to . and _; every character for which Data.Char.isAlphaNum holds |
| bounded-above | c above U+323AF implies not isAdminUsernameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAuth: is hidden password formatting char — ID-SERVER-AUTH-IS-HIDDEN-PASSWORD-FORMATTING-CHAR-FUNCTION-001

Contract [server-auth-is-hidden-password-formatting-char-function.json](server-auth-is-hidden-password-formatting-char-function.json), producer
`scripts/verify-server-auth-is-hidden-password-formatting-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenPasswordFormattingChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenPasswordFormattingChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAuth: is unsafe signup name char — ID-SERVER-AUTH-IS-UNSAFE-SIGNUP-NAME-CHAR-FUNCTION-001

Contract [server-auth-is-unsafe-signup-name-char-function.json](server-auth-is-unsafe-signup-name-char-function.json), producer
`scripts/verify-server-auth-is-unsafe-signup-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeSignupNameChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeSignupNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAuth: is unsafe auth phone char — ID-SERVER-AUTH-IS-UNSAFE-AUTH-PHONE-CHAR-FUNCTION-001

Contract [server-auth-is-unsafe-auth-phone-char-function.json](server-auth-is-unsafe-auth-phone-char-function.json), producer
`scripts/verify-server-auth-is-unsafe-auth-phone-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeAuthPhoneChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeAuthPhoneChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe checkout contact char — PRIV-SERVER-EXTRA-IS-UNSAFE-CHECKOUT-CONTACT-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-checkout-contact-char-function.json](server-extra-is-unsafe-checkout-contact-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-checkout-contact-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeCheckoutContactChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeCheckoutContactChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe pipeline card title char — PRIV-SERVER-EXTRA-IS-UNSAFE-PIPELINE-CARD-TITLE-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-pipeline-card-title-char-function.json](server-extra-is-unsafe-pipeline-card-title-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-pipeline-card-title-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafePipelineCardTitleChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafePipelineCardTitleChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe asset label char — PRIV-SERVER-EXTRA-IS-UNSAFE-ASSET-LABEL-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-asset-label-char-function.json](server-extra-is-unsafe-asset-label-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-asset-label-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeAssetLabelChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeAssetLabelChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is valid asset photo path char — PRIV-SERVER-EXTRA-IS-VALID-ASSET-PHOTO-PATH-CHAR-FUNCTION-001

Contract [server-extra-is-valid-asset-photo-path-char-function.json](server-extra-is-valid-asset-photo-path-char-function.json), producer
`scripts/verify-server-extra-is-valid-asset-photo-path-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isValidAssetPhotoPathChar(c) iff c is one of - to ., 0 to 9, A to Z, _ and a to z |
| ascii-only | c beyond code point 127 implies not isValidAssetPhotoPathChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe session required text char — PRIV-SERVER-EXTRA-IS-UNSAFE-SESSION-REQUIRED-TEXT-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-session-required-text-char-function.json](server-extra-is-unsafe-session-required-text-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-session-required-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeSessionRequiredTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeSessionRequiredTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe payment text char — PRIV-SERVER-EXTRA-IS-UNSAFE-PAYMENT-TEXT-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-payment-text-char-function.json](server-extra-is-unsafe-payment-text-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-payment-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafePaymentTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafePaymentTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is hidden social reply body char — PRIV-SERVER-EXTRA-IS-HIDDEN-SOCIAL-REPLY-BODY-CHAR-FUNCTION-001

Contract [server-extra-is-hidden-social-reply-body-char-function.json](server-extra-is-hidden-social-reply-body-char-function.json), producer
`scripts/verify-server-extra-is-hidden-social-reply-body-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenSocialReplyBodyChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenSocialReplyBodyChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is hidden social reply identifier char — PRIV-SERVER-EXTRA-IS-HIDDEN-SOCIAL-REPLY-IDENTIFIER-CHAR-FUNCTION-001

Contract [server-extra-is-hidden-social-reply-identifier-char-function.json](server-extra-is-hidden-social-reply-identifier-char-function.json), producer
`scripts/verify-server-extra-is-hidden-social-reply-identifier-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenSocialReplyIdentifierChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenSocialReplyIdentifierChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerFanClub: is hidden fan club media url char — ART-SERVER-FAN-CLUB-IS-HIDDEN-FAN-CLUB-MEDIA-URL-CHAR-FUNCTION-001

Contract [server-fan-club-is-hidden-fan-club-media-url-char-function.json](server-fan-club-is-hidden-fan-club-media-url-char-function.json), producer
`scripts/verify-server-fan-club-is-hidden-fan-club-media-url-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenFanClubMediaUrlChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenFanClubMediaUrlChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerFeedback: is unsafe feedback single line char — MEDIA-SERVER-FEEDBACK-IS-UNSAFE-FEEDBACK-SINGLE-LINE-CHAR-FUNCTION-001

Contract [server-feedback-is-unsafe-feedback-single-line-char-function.json](server-feedback-is-unsafe-feedback-single-line-char-function.json), producer
`scripts/verify-server-feedback-is-unsafe-feedback-single-line-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0. isHiddenFormattingChar is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeFeedbackSingleLineChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeFeedbackSingleLineChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerFeedback: is hidden formatting char — MEDIA-SERVER-FEEDBACK-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001

Contract [server-feedback-is-hidden-formatting-char-function.json](server-feedback-is-hidden-formatting-char-function.json), producer
`scripts/verify-server-feedback-is-hidden-formatting-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenFormattingChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenFormattingChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerFeedback: is unsafe attachment content type char — MEDIA-SERVER-FEEDBACK-IS-UNSAFE-ATTACHMENT-CONTENT-TYPE-CHAR-FUNCTION-001

Contract [server-feedback-is-unsafe-attachment-content-type-char-function.json](server-feedback-is-unsafe-attachment-content-type-char-function.json), producer
`scripts/verify-server-feedback-is-unsafe-attachment-content-type-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeAttachmentContentTypeChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeAttachmentContentTypeChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerFeedback: is unsafe attachment file name char — MEDIA-SERVER-FEEDBACK-IS-UNSAFE-ATTACHMENT-FILE-NAME-CHAR-FUNCTION-001

Contract [server-feedback-is-unsafe-attachment-file-name-char-function.json](server-feedback-is-unsafe-attachment-file-name-char-function.json), producer
`scripts/verify-server-feedback-is-unsafe-attachment-file-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeAttachmentFileNameChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeAttachmentFileNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInstagramOAuth: is unsafe facebook access token char — AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-FACEBOOK-ACCESS-TOKEN-CHAR-FUNCTION-001

Contract [server-instagram-o-auth-is-unsafe-facebook-access-token-char-function.json](server-instagram-o-auth-is-unsafe-facebook-access-token-char-function.json), producer
`scripts/verify-server-instagram-o-auth-is-unsafe-facebook-access-token-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeFacebookAccessTokenChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+E007F implies not isUnsafeFacebookAccessTokenChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInstagramOAuth: is unsafe facebook graph text char — AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-FACEBOOK-GRAPH-TEXT-CHAR-FUNCTION-001

Contract [server-instagram-o-auth-is-unsafe-facebook-graph-text-char-function.json](server-instagram-o-auth-is-unsafe-facebook-graph-text-char-function.json), producer
`scripts/verify-server-instagram-o-auth-is-unsafe-facebook-graph-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeFacebookGraphTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeFacebookGraphTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInstagramOAuth: is unsafe instagram username char — AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-INSTAGRAM-USERNAME-CHAR-FUNCTION-001

Contract [server-instagram-o-auth-is-unsafe-instagram-username-char-function.json](server-instagram-o-auth-is-unsafe-instagram-username-char-function.json), producer
`scripts/verify-server-instagram-o-auth-is-unsafe-instagram-username-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeInstagramUsernameChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+E007F implies not isUnsafeInstagramUsernameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInstagramOAuth: is unsafe instagram media url char — AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-INSTAGRAM-MEDIA-URL-CHAR-FUNCTION-001

Contract [server-instagram-o-auth-is-unsafe-instagram-media-url-char-function.json](server-instagram-o-auth-is-unsafe-instagram-media-url-char-function.json), producer
`scripts/verify-server-instagram-o-auth-is-unsafe-instagram-media-url-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeInstagramMediaUrlChar(c) iff c is one of every character except: ! to ~ |
| upper-range-whole | c from U+007F upward implies isUnsafeInstagramMediaUrlChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point excluded. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInstagramOAuth: is unquoted secret value end — AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNQUOTED-SECRET-VALUE-END-FUNCTION-001

Contract [server-instagram-o-auth-is-unquoted-confidential-value-end-function.json](server-instagram-o-auth-is-unquoted-confidential-value-end-function.json), producer
`scripts/verify-server-instagram-o-auth-is-unquoted-confidential-value-end.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnquotedSecretValueEnd(c) iff c is one of &, comma, ] and }; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not isUnquotedSecretValueEnd(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInternships: is unsafe intern title char — OPS-SERVER-INTERNSHIPS-IS-UNSAFE-INTERN-TITLE-CHAR-FUNCTION-001

Contract [server-internships-is-unsafe-intern-title-char-function.json](server-internships-is-unsafe-intern-title-char-function.json), producer
`scripts/verify-server-internships-is-unsafe-intern-title-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeInternTitleChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeInternTitleChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerLiveSessions: is unsafe live session band name char — MEDIA-SERVER-LIVE-SESSIONS-IS-UNSAFE-LIVE-SESSION-BAND-NAME-CHAR-FUNCTION-001

Contract [server-live-sessions-is-unsafe-live-session-band-name-char-function.json](server-live-sessions-is-unsafe-live-session-band-name-char-function.json), producer
`scripts/verify-server-live-sessions-is-unsafe-live-session-band-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeLiveSessionBandNameChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeLiveSessionBandNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerLiveSessions: is unsafe live session terms version char — MEDIA-SERVER-LIVE-SESSIONS-IS-UNSAFE-LIVE-SESSION-TERMS-VERSION-CHAR-FUNCTION-001

Contract [server-live-sessions-is-unsafe-live-session-terms-version-char-function.json](server-live-sessions-is-unsafe-live-session-terms-version-char-function.json), producer
`scripts/verify-server-live-sessions-is-unsafe-live-session-terms-version-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeLiveSessionTermsVersionChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeLiveSessionTermsVersionChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerLiveSessions: is unsafe rider file name char — MEDIA-SERVER-LIVE-SESSIONS-IS-UNSAFE-RIDER-FILE-NAME-CHAR-FUNCTION-001

Contract [server-live-sessions-is-unsafe-rider-file-name-char-function.json](server-live-sessions-is-unsafe-rider-file-name-char-function.json), producer
`scripts/verify-server-live-sessions-is-unsafe-rider-file-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeRiderFileNameChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeRiderFileNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerProposals: is unsafe proposal inline text char — PROPOSAL-SERVER-PROPOSALS-IS-UNSAFE-PROPOSAL-INLINE-TEXT-CHAR-FUNCTION-001

Contract [server-proposals-is-unsafe-proposal-inline-text-char-function.json](server-proposals-is-unsafe-proposal-inline-text-char-function.json), producer
`scripts/verify-server-proposals-is-unsafe-proposal-inline-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0. isHiddenProposalFormattingChar is read from the same
module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeProposalInlineTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeProposalInlineTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerProposals: is hidden proposal formatting char — PROPOSAL-SERVER-PROPOSALS-IS-HIDDEN-PROPOSAL-FORMATTING-CHAR-FUNCTION-001

Contract [server-proposals-is-hidden-proposal-formatting-char-function.json](server-proposals-is-hidden-proposal-formatting-char-function.json), producer
`scripts/verify-server-proposals-is-hidden-proposal-formatting-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenProposalFormattingChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenProposalFormattingChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerRadio: is unsafe radio text char — AUTH-SERVER-RADIO-IS-UNSAFE-RADIO-TEXT-CHAR-FUNCTION-001

Contract [server-radio-is-unsafe-radio-text-char-function.json](server-radio-is-unsafe-radio-text-char-function.json), producer
`scripts/verify-server-radio-is-unsafe-radio-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0. isHiddenRadioFormatChar is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeRadioTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeRadioTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerRadio: is hidden radio format char — AUTH-SERVER-RADIO-IS-HIDDEN-RADIO-FORMAT-CHAR-FUNCTION-001

Contract [server-radio-is-hidden-radio-format-char-function.json](server-radio-is-hidden-radio-format-char-function.json), producer
`scripts/verify-server-radio-is-hidden-radio-format-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenRadioFormatChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenRadioFormatChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## EventDiscovery: is unsupported provider text char — EVT-SERVICES-EVENT-DISCOVERY-IS-UNSUPPORTED-PROVIDER-TEXT-CHAR-FUNCTION-001

Contract [services-event-discovery-is-unsupported-provider-text-char-function.json](services-event-discovery-is-unsupported-provider-text-char-function.json), producer
`scripts/verify-services-event-discovery-is-unsupported-provider-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedProviderTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsupportedProviderTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: is facebook graph bearer token atom — MSG-SERVICES-FACEBOOK-MESSAGING-IS-FACEBOOK-GRAPH-BEARER-TOKEN-ATOM-FUNCTION-001

Contract [services-facebook-messaging-is-facebook-graph-bearer-token-atom-function.json](services-facebook-messaging-is-facebook-graph-bearer-token-atom-function.json), producer
`scripts/verify-services-facebook-messaging-is-facebook-graph-bearer-token-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isFacebookGraphBearerTokenAtom(c) iff c is one of +, - to /, =, _ and ~; every character for which Data.Char.isAlphaNum holds |
| bounded-above | c above U+323AF implies not isFacebookGraphBearerTokenAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: is unquoted secret value end — MSG-SERVICES-FACEBOOK-MESSAGING-IS-UNQUOTED-SECRET-VALUE-END-FUNCTION-001

Contract [services-facebook-messaging-is-unquoted-confidential-value-end-function.json](services-facebook-messaging-is-unquoted-confidential-value-end-function.json), producer
`scripts/verify-services-facebook-messaging-is-unquoted-confidential-value-end.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnquotedSecretValueEnd(c) iff c is one of &, comma, ] and }; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not isUnquotedSecretValueEnd(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: invalid header value char — MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-HEADER-VALUE-CHAR-FUNCTION-001

Contract [services-facebook-messaging-invalid-header-value-char-function.json](services-facebook-messaging-invalid-header-value-char-function.json), producer
`scripts/verify-services-facebook-messaging-invalid-header-value-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidHeaderValueChar(c) iff c is one of every character of general category Control; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not invalidHeaderValueChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: invalid hidden header value char — MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-HIDDEN-HEADER-VALUE-CHAR-FUNCTION-001

Contract [services-facebook-messaging-invalid-hidden-header-value-char-function.json](services-facebook-messaging-invalid-hidden-header-value-char-function.json), producer
`scripts/verify-services-facebook-messaging-invalid-hidden-header-value-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidHiddenHeaderValueChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not invalidHiddenHeaderValueChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: invalid facebook recipient id char — MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-FACEBOOK-RECIPIENT-ID-CHAR-FUNCTION-001

Contract [services-facebook-messaging-invalid-facebook-recipient-id-char-function.json](services-facebook-messaging-invalid-facebook-recipient-id-char-function.json), producer
`scripts/verify-services-facebook-messaging-invalid-facebook-recipient-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidFacebookRecipientIdChar(c) iff c is one of every character of general category Control; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not invalidFacebookRecipientIdChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: invalid message body format char — MSG-SERVICES-FACEBOOK-MESSAGING-INVALID-MESSAGE-BODY-FORMAT-CHAR-FUNCTION-001

Contract [services-facebook-messaging-invalid-message-body-format-char-function.json](services-facebook-messaging-invalid-message-body-format-char-function.json), producer
`scripts/verify-services-facebook-messaging-invalid-message-body-format-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidMessageBodyFormatChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not invalidMessageBodyFormatChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramMessaging: invalid header value char — MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-HEADER-VALUE-CHAR-FUNCTION-001

Contract [services-instagram-messaging-invalid-header-value-char-function.json](services-instagram-messaging-invalid-header-value-char-function.json), producer
`scripts/verify-services-instagram-messaging-invalid-header-value-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidHeaderValueChar(c) iff c is one of every character of general category Control; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not invalidHeaderValueChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramMessaging: invalid header text char — MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-HEADER-TEXT-CHAR-FUNCTION-001

Contract [services-instagram-messaging-invalid-header-text-char-function.json](services-instagram-messaging-invalid-header-text-char-function.json), producer
`scripts/verify-services-instagram-messaging-invalid-header-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidHeaderTextChar(c) iff c is one of every character except: ! to ~ |
| upper-range-whole | c from U+007F upward implies invalidHeaderTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point excluded. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramMessaging: invalid message body format char — MSG-SERVICES-INSTAGRAM-MESSAGING-INVALID-MESSAGE-BODY-FORMAT-CHAR-FUNCTION-001

Contract [services-instagram-messaging-invalid-message-body-format-char-function.json](services-instagram-messaging-invalid-message-body-format-char-function.json), producer
`scripts/verify-services-instagram-messaging-invalid-message-body-format-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidMessageBodyFormatChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not invalidMessageBodyFormatChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramMessaging: is instagram graph bearer token atom — MSG-SERVICES-INSTAGRAM-MESSAGING-IS-INSTAGRAM-GRAPH-BEARER-TOKEN-ATOM-FUNCTION-001

Contract [services-instagram-messaging-is-instagram-graph-bearer-token-atom-function.json](services-instagram-messaging-is-instagram-graph-bearer-token-atom-function.json), producer
`scripts/verify-services-instagram-messaging-is-instagram-graph-bearer-token-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isInstagramGraphBearerTokenAtom(c) iff c is one of +, - to /, =, _ and ~; every character for which Data.Char.isAlphaNum holds |
| bounded-above | c above U+323AF implies not isInstagramGraphBearerTokenAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramMessaging: is unquoted secret value end — MSG-SERVICES-INSTAGRAM-MESSAGING-IS-UNQUOTED-SECRET-VALUE-END-FUNCTION-001

Contract [services-instagram-messaging-is-unquoted-confidential-value-end-function.json](services-instagram-messaging-is-unquoted-confidential-value-end-function.json), producer
`scripts/verify-services-instagram-messaging-is-unquoted-confidential-value-end.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnquotedSecretValueEnd(c) iff c is one of &, comma, ] and }; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not isUnquotedSecretValueEnd(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramSync: is hidden instagram formatting char — SOCIAL-SERVICES-INSTAGRAM-SYNC-IS-HIDDEN-INSTAGRAM-FORMATTING-CHAR-FUNCTION-001

Contract [services-instagram-sync-is-hidden-instagram-formatting-char-function.json](services-instagram-sync-is-hidden-instagram-formatting-char-function.json), producer
`scripts/verify-services-instagram-sync-is-hidden-instagram-formatting-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenInstagramFormattingChar(c) iff c is one of every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenInstagramFormattingChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## LlmChat: is api error secret atom — SOCIAL-SERVICES-LLM-CHAT-IS-API-ERROR-SECRET-ATOM-FUNCTION-001

Contract [services-llm-chat-is-api-error-confidential-atom-function.json](services-llm-chat-is-api-error-confidential-atom-function.json), producer
`scripts/verify-services-llm-chat-is-api-error-confidential-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isApiErrorSecretAtom(c) iff c is one of +, - to /, =, _ and ~; every character for which Data.Char.isAlphaNum holds |
| bounded-above | c above U+323AF implies not isApiErrorSecretAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## LlmChat: is unquoted api error secret value end — SOCIAL-SERVICES-LLM-CHAT-IS-UNQUOTED-API-ERROR-SECRET-VALUE-END-FUNCTION-001

Contract [services-llm-chat-is-unquoted-api-error-confidential-value-end-function.json](services-llm-chat-is-unquoted-api-error-confidential-value-end-function.json), producer
`scripts/verify-services-llm-chat-is-unquoted-api-error-confidential-value-end.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnquotedApiErrorSecretValueEnd(c) iff c is one of &, comma, semicolon, ] and }; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not isUnquotedApiErrorSecretValueEnd(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Client: invalid message body format char — MSG-WHATS-APP-CLIENT-INVALID-MESSAGE-BODY-FORMAT-CHAR-FUNCTION-001

Contract [whats-app-client-invalid-message-body-format-char-function.json](whats-app-client-invalid-message-body-format-char-function.json), producer
`scripts/verify-whats-app-client-invalid-message-body-format-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidMessageBodyFormatChar(c) iff c is one of U+2028 to U+2029; every character of general category Format |
| bounded-above | c above U+E007F implies not invalidMessageBodyFormatChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Client: is unsafe header char — MSG-WHATS-APP-CLIENT-IS-UNSAFE-HEADER-CHAR-FUNCTION-001

Contract [whats-app-client-is-unsafe-header-char-function.json](whats-app-client-is-unsafe-header-char-function.json), producer
`scripts/verify-whats-app-client-is-unsafe-header-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0. isWhitespaceOrControlChar, isHiddenFormattingChar are read
from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeHeaderChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+E007F implies not isUnsafeHeaderChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Client: is whitespace or control char — MSG-WHATS-APP-CLIENT-IS-WHITESPACE-OR-CONTROL-CHAR-FUNCTION-001

Contract [whats-app-client-is-whitespace-or-control-char-function.json](whats-app-client-is-whitespace-or-control-char-function.json), producer
`scripts/verify-whats-app-client-is-whitespace-or-control-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isWhitespaceOrControlChar(c) iff c is one of every character of general category Control; every character for which Data.Char.isSpace holds |
| bounded-above | c above U+3000 implies not isWhitespaceOrControlChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Client: is hidden formatting char — MSG-WHATS-APP-CLIENT-IS-HIDDEN-FORMATTING-CHAR-FUNCTION-001

Contract [whats-app-client-is-hidden-formatting-char-function.json](whats-app-client-is-hidden-formatting-char-function.json), producer
`scripts/verify-whats-app-client-is-hidden-formatting-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isHiddenFormattingChar(c) iff c is one of every character of general category Format |
| bounded-above | c above U+E007F implies not isHiddenFormattingChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## API: is unsupported tidal agent prompt char — AUTH-API-IS-UNSUPPORTED-TIDAL-AGENT-PROMPT-CHAR-FUNCTION-001

Contract [api-is-unsupported-tidal-agent-prompt-char-function.json](api-is-unsupported-tidal-agent-prompt-char-function.json), producer
`scripts/verify-api-is-unsupported-tidal-agent-prompt-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedTidalAgentPromptChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not isUnsupportedTidalAgentPromptChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Inventory: is unsafe upload name char — INV-API-INVENTORY-IS-UNSAFE-UPLOAD-NAME-CHAR-FUNCTION-001

Contract [api-inventory-is-unsafe-upload-name-char-function.json](api-inventory-is-unsafe-upload-name-char-function.json), producer
`scripts/verify-api-inventory-is-unsafe-upload-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeUploadNameChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeUploadNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## SocialEventsAPI: is unsafe upload name char — EVT-API-SOCIAL-EVENTS-API-IS-UNSAFE-UPLOAD-NAME-CHAR-FUNCTION-001

Contract [api-social-events-api-is-unsafe-upload-name-char-function.json](api-social-events-api-is-unsafe-upload-name-char-function.json), producer
`scripts/verify-api-social-events-api-is-unsafe-upload-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeUploadNameChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeUploadNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is unsafe marketplace buyer name char — AUTH-API-TYPES-IS-UNSAFE-MARKETPLACE-BUYER-NAME-CHAR-FUNCTION-001

Contract [api-types-is-unsafe-marketplace-buyer-name-char-function.json](api-types-is-unsafe-marketplace-buyer-name-char-function.json), producer
`scripts/verify-api-types-is-unsafe-marketplace-buyer-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeMarketplaceBuyerNameChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeMarketplaceBuyerNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is unsafe band member role char — AUTH-API-TYPES-IS-UNSAFE-BAND-MEMBER-ROLE-CHAR-FUNCTION-001

Contract [api-types-is-unsafe-band-member-role-char-function.json](api-types-is-unsafe-band-member-role-char-function.json), producer
`scripts/verify-api-types-is-unsafe-band-member-role-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeBandMemberRoleChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsafeBandMemberRoleChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is unsafe time entry notes char — AUTH-API-TYPES-IS-UNSAFE-TIME-ENTRY-NOTES-CHAR-FUNCTION-001

Contract [api-types-is-unsafe-time-entry-notes-char-function.json](api-types-is-unsafe-time-entry-notes-char-function.json), producer
`scripts/verify-api-types-is-unsafe-time-entry-notes-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeTimeEntryNotesChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not isUnsafeTimeEntryNotesChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is ascii hex digit — AUTH-API-TYPES-IS-ASCII-HEX-DIGIT-FUNCTION-001

Contract [api-types-is-ascii-hex-digit-function.json](api-types-is-ascii-hex-digit-function.json), producer
`scripts/verify-api-types-is-ascii-hex-digit.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isAsciiHexDigit(c) iff c is one of 0 to 9, A to F and a to f |
| ascii-only | c beyond code point 127 implies not isAsciiHexDigit(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is unsafe artist tip text char — AUTH-API-TYPES-IS-UNSAFE-ARTIST-TIP-TEXT-CHAR-FUNCTION-001

Contract [api-types-is-unsafe-artist-tip-text-char-function.json](api-types-is-unsafe-artist-tip-text-char-function.json), producer
`scripts/verify-api-types-is-unsafe-artist-tip-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeArtistTipTextChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeArtistTipTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Auth: invalid resolved username label char — AUTH-AUTH-INVALID-RESOLVED-USERNAME-LABEL-CHAR-FUNCTION-001

Contract [auth-invalid-resolved-username-label-char-function.json](auth-invalid-resolved-username-label-char-function.json), producer
`scripts/verify-auth-invalid-resolved-username-label-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidResolvedUsernameLabelChar(c) iff c is one of #, /, :, ? and backslash; every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds; every character for which Data.Char.isSeparator holds |
| bounded-above | c above U+E007F implies not invalidResolvedUsernameLabelChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Auth: invalid auth token char — AUTH-AUTH-INVALID-AUTH-TOKEN-CHAR-FUNCTION-001

Contract [auth-invalid-auth-token-char-function.json](auth-invalid-auth-token-char-function.json), producer
`scripts/verify-auth-invalid-auth-token-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidAuthTokenChar(c) iff c is one of every character except: !, # to +, - to :, < to [ and ] to ~ |
| upper-range-whole | c from U+007F upward implies invalidAuthTokenChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point excluded. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Artist: is unsafe artist profile url char — AUTH-PROFILES-ARTIST-IS-UNSAFE-ARTIST-PROFILE-URL-CHAR-FUNCTION-001

Contract [profiles-artist-is-unsafe-artist-profile-url-char-function.json](profiles-artist-is-unsafe-artist-profile-url-char-function.json), producer
`scripts/verify-profiles-artist-is-unsafe-artist-profile-url-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeArtistProfileUrlChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds; every character for which Data.Char.isSeparator holds |
| bounded-above | c above U+E007F implies not isUnsafeArtistProfileUrlChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Academy: is unsafe academy platform char — AUTH-ROUTES-ACADEMY-IS-UNSAFE-ACADEMY-PLATFORM-CHAR-FUNCTION-001

Contract [routes-academy-is-unsafe-academy-platform-char-function.json](routes-academy-is-unsafe-academy-platform-char-function.json), producer
`scripts/verify-routes-academy-is-unsafe-academy-platform-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeAcademyPlatformChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeAcademyPlatformChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Academy: is unsafe academy referral code blank char — AUTH-ROUTES-ACADEMY-IS-UNSAFE-ACADEMY-REFERRAL-CODE-BLANK-CHAR-FUNCTION-001

Contract [routes-academy-is-unsafe-academy-referral-code-blank-char-function.json](routes-academy-is-unsafe-academy-referral-code-blank-char-function.json), producer
`scripts/verify-routes-academy-is-unsafe-academy-referral-code-blank-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeAcademyReferralCodeBlankChar(c) iff c is one of every character of general category Format; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeAcademyReferralCodeBlankChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## SocialSync: is unsupported social sync caption char — SOCIAL-SERVER-SOCIAL-SYNC-IS-UNSUPPORTED-SOCIAL-SYNC-CAPTION-CHAR-FUNCTION-001

Contract [server-social-sync-is-unsupported-social-sync-caption-char-function.json](server-social-sync-is-unsupported-social-sync-caption-char-function.json), producer
`scripts/verify-server-social-sync-is-unsupported-social-sync-caption-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedSocialSyncCaptionChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not isUnsupportedSocialSyncCaptionChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAdmin: is unsupported admin audit char — ID-SERVER-ADMIN-IS-UNSUPPORTED-ADMIN-AUDIT-CHAR-FUNCTION-001

Contract [server-admin-is-unsupported-admin-audit-char-function.json](server-admin-is-unsupported-admin-audit-char-function.json), producer
`scripts/verify-server-admin-is-unsupported-admin-audit-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedAdminAuditChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control |
| bounded-above | c above U+E007F implies not isUnsupportedAdminAuditChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAdmin: is unsupported admin whats app message char — ID-SERVER-ADMIN-IS-UNSUPPORTED-ADMIN-WHATS-APP-MESSAGE-CHAR-FUNCTION-001

Contract [server-admin-is-unsupported-admin-whats-app-message-char-function.json](server-admin-is-unsupported-admin-whats-app-message-char-function.json), producer
`scripts/verify-server-admin-is-unsupported-admin-whats-app-message-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedAdminWhatsAppMessageChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not isUnsupportedAdminWhatsAppMessageChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAdmin: is unsupported brain entry body char — ID-SERVER-ADMIN-IS-UNSUPPORTED-BRAIN-ENTRY-BODY-CHAR-FUNCTION-001

Contract [server-admin-is-unsupported-brain-entry-body-char-function.json](server-admin-is-unsupported-brain-entry-body-char-function.json), producer
`scripts/verify-server-admin-is-unsupported-brain-entry-body-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedBrainEntryBodyChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not isUnsupportedBrainEntryBodyChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAuth: invalid password change auth token char — ID-SERVER-AUTH-INVALID-PASSWORD-CHANGE-AUTH-TOKEN-CHAR-FUNCTION-001

Contract [server-auth-invalid-password-change-auth-token-char-function.json](server-auth-invalid-password-change-auth-token-char-function.json), producer
`scripts/verify-server-auth-invalid-password-change-auth-token-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidPasswordChangeAuthTokenChar(c) iff c is one of every character except: !, # to +, - to :, < to [ and ] to ~ |
| upper-range-whole | c from U+007F upward implies invalidPasswordChangeAuthTokenChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point excluded. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAuth: invalid login identifier char — ID-SERVER-AUTH-INVALID-LOGIN-IDENTIFIER-CHAR-FUNCTION-001

Contract [server-auth-invalid-login-identifier-char-function.json](server-auth-invalid-login-identifier-char-function.json), producer
`scripts/verify-server-auth-invalid-login-identifier-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidLoginIdentifierChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds; every character for which Data.Char.isSeparator holds |
| bounded-above | c above U+E007F implies not invalidLoginIdentifierChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerAuth: invalid google subject char — ID-SERVER-AUTH-INVALID-GOOGLE-SUBJECT-CHAR-FUNCTION-001

Contract [server-auth-invalid-google-subject-char-function.json](server-auth-invalid-google-subject-char-function.json), producer
`scripts/verify-server-auth-invalid-google-subject-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidGoogleSubjectChar(c) iff c is one of every character except: ! to ~ |
| upper-range-whole | c from U+007F upward implies invalidGoogleSubjectChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point excluded. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe checkout selector char — PRIV-SERVER-EXTRA-IS-UNSAFE-CHECKOUT-SELECTOR-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-checkout-selector-char-function.json](server-extra-is-unsafe-checkout-selector-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-checkout-selector-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeCheckoutSelectorChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeCheckoutSelectorChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe checkout target party char — PRIV-SERVER-EXTRA-IS-UNSAFE-CHECKOUT-TARGET-PARTY-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-checkout-target-party-char-function.json](server-extra-is-unsafe-checkout-target-party-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-checkout-target-party-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeCheckoutTargetPartyChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeCheckoutTargetPartyChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe inventory text char — PRIV-SERVER-EXTRA-IS-UNSAFE-INVENTORY-TEXT-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-inventory-text-char-function.json](server-extra-is-unsafe-inventory-text-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-inventory-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeInventoryTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not isUnsafeInventoryTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe room name char — PRIV-SERVER-EXTRA-IS-UNSAFE-ROOM-NAME-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-room-name-char-function.json](server-extra-is-unsafe-room-name-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-room-name-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeRoomNameChar(c) iff c is one of every character of general category Format; every character of general category Control except U+0009; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeRoomNameChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe asset search query char — PRIV-SERVER-EXTRA-IS-UNSAFE-ASSET-SEARCH-QUERY-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-asset-search-query-char-function.json](server-extra-is-unsafe-asset-search-query-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-asset-search-query-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeAssetSearchQueryChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafeAssetSearchQueryChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is unsafe asset qr token char — PRIV-SERVER-EXTRA-IS-UNSAFE-ASSET-QR-TOKEN-CHAR-FUNCTION-001

Contract [server-extra-is-unsafe-asset-qr-token-char-function.json](server-extra-is-unsafe-asset-qr-token-char-function.json), producer
`scripts/verify-server-extra-is-unsafe-asset-qr-token-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeAssetQrTokenChar(c) iff c is one of every character except: ! to ~ |
| upper-range-whole | c from U+007F upward implies isUnsafeAssetQrTokenChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point excluded. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerExtra: is graph node id atom — PRIV-SERVER-EXTRA-IS-GRAPH-NODE-ID-ATOM-FUNCTION-001

Contract [server-extra-is-graph-node-id-atom-function.json](server-extra-is-graph-node-id-atom-function.json), producer
`scripts/verify-server-extra-is-graph-node-id-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isGraphNodeIdAtom(c) iff c is one of 0 to 9, A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isGraphNodeIdAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerFanClub: invalid fan club inbox status char — ART-SERVER-FAN-CLUB-INVALID-FAN-CLUB-INBOX-STATUS-CHAR-FUNCTION-001

Contract [server-fan-club-invalid-fan-club-inbox-status-char-function.json](server-fan-club-invalid-fan-club-inbox-status-char-function.json), producer
`scripts/verify-server-fan-club-invalid-fan-club-inbox-status-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidFanClubInboxStatusChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not invalidFanClubInboxStatusChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInstagramOAuth: is unsafe instagram media timestamp char — AUTH-SERVER-INSTAGRAM-O-AUTH-IS-UNSAFE-INSTAGRAM-MEDIA-TIMESTAMP-CHAR-FUNCTION-001

Contract [server-instagram-o-auth-is-unsafe-instagram-media-timestamp-char-function.json](server-instagram-o-auth-is-unsafe-instagram-media-timestamp-char-function.json), producer
`scripts/verify-server-instagram-o-auth-is-unsafe-instagram-media-timestamp-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeInstagramMediaTimestampChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds; every character for which Data.Char.isSeparator holds |
| bounded-above | c above U+E007F implies not isUnsafeInstagramMediaTimestampChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## ServerInternships: is unsafe intern long text char — OPS-SERVER-INTERNSHIPS-IS-UNSAFE-INTERN-LONG-TEXT-CHAR-FUNCTION-001

Contract [server-internships-is-unsafe-intern-long-text-char-function.json](server-internships-is-unsafe-intern-long-text-char-function.json), producer
`scripts/verify-server-internships-is-unsafe-intern-long-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeInternLongTextChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not isUnsafeInternLongTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## EventDiscovery: is unsupported provider multiline char — EVT-SERVICES-EVENT-DISCOVERY-IS-UNSUPPORTED-PROVIDER-MULTILINE-CHAR-FUNCTION-001

Contract [services-event-discovery-is-unsupported-provider-multiline-char-function.json](services-event-discovery-is-unsupported-provider-multiline-char-function.json), producer
`scripts/verify-services-event-discovery-is-unsupported-provider-multiline-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedProviderMultilineChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not isUnsupportedProviderMultilineChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## FacebookMessaging: is graph node id atom — MSG-SERVICES-FACEBOOK-MESSAGING-IS-GRAPH-NODE-ID-ATOM-FUNCTION-001

Contract [services-facebook-messaging-is-graph-node-id-atom-function.json](services-facebook-messaging-is-graph-node-id-atom-function.json), producer
`scripts/verify-services-facebook-messaging-is-graph-node-id-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isGraphNodeIdAtom(c) iff c is one of 0 to 9, A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isGraphNodeIdAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramMessaging: is graph node id atom — MSG-SERVICES-INSTAGRAM-MESSAGING-IS-GRAPH-NODE-ID-ATOM-FUNCTION-001

Contract [services-instagram-messaging-is-graph-node-id-atom-function.json](services-instagram-messaging-is-graph-node-id-atom-function.json), producer
`scripts/verify-services-instagram-messaging-is-graph-node-id-atom.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read as their
fixed ranges.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isGraphNodeIdAtom(c) iff c is one of 0 to 9, A to Z and a to z |
| ascii-only | c beyond code point 127 implies not isGraphNodeIdAtom(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; accented letter accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## InstagramSync: is unsupported instagram media caption char — SOCIAL-SERVICES-INSTAGRAM-SYNC-IS-UNSUPPORTED-INSTAGRAM-MEDIA-CAPTION-CHAR-FUNCTION-001

Contract [services-instagram-sync-is-unsupported-instagram-media-caption-char-function.json](services-instagram-sync-is-unsupported-instagram-media-caption-char-function.json), producer
`scripts/verify-services-instagram-sync-is-unsupported-instagram-media-caption-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsupportedInstagramMediaCaptionChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not isUnsupportedInstagramMediaCaptionChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## LlmChat: invalid model reply char — SOCIAL-SERVICES-LLM-CHAT-INVALID-MODEL-REPLY-CHAR-FUNCTION-001

Contract [services-llm-chat-invalid-model-reply-char-function.json](services-llm-chat-invalid-model-reply-char-function.json), producer
`scripts/verify-services-llm-chat-invalid-model-reply-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidModelReplyChar(c) iff c is one of U+2028 to U+2029; every character of general category Format; every character of general category Control except U+0009, U+000A and U+000D |
| bounded-above | c above U+E007F implies not invalidModelReplyChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Server: is unsafe phone char — PRIV-TRIALS-SERVER-IS-UNSAFE-PHONE-CHAR-FUNCTION-001

Contract [trials-server-is-unsafe-phone-char-function.json](trials-server-is-unsafe-phone-char-function.json), producer
`scripts/verify-trials-server-is-unsafe-phone-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafePhoneChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not isUnsafePhoneChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Server: invalid public text char — PRIV-TRIALS-SERVER-INVALID-PUBLIC-TEXT-CHAR-FUNCTION-001

Contract [trials-server-invalid-public-text-char-function.json](trials-server-invalid-public-text-char-function.json), producer
`scripts/verify-trials-server-invalid-public-text-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | invalidPublicTextChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds except space; every character for which Data.Char.isSeparator holds except space |
| bounded-above | c above U+E007F implies not invalidPublicTextChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## History: is unsafe stored whats app external id char — MSG-WHATS-APP-HISTORY-IS-UNSAFE-STORED-WHATS-APP-EXTERNAL-ID-CHAR-FUNCTION-001

Contract [whats-app-history-is-unsafe-stored-whats-app-external-id-char-function.json](whats-app-history-is-unsafe-stored-whats-app-external-id-char-function.json), producer
`scripts/verify-whats-app-history-is-unsafe-stored-whats-app-external-id-char.py`. The character ranges over every code point from 0 to 1114111; characters are
compared by code point, and the tests of Data.Char the body uses are read from the
tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| character-set | isUnsafeStoredWhatsAppExternalIdChar(c) iff c is one of every character of general category Format; every character of general category Control; every character for which Data.Char.isSpace holds; every character for which Data.Char.isSeparator holds |
| bounded-above | c above U+E007F implies not isUnsafeStoredWhatsAppExternalIdChar(c) |

Witnesses: listed character holds; unlisted character does not. Controls: listed
character excluded; last code point accepted. The rules on the whole value and what
callers do with the verdict are outside this contract.

## Types: is valid marketplace email domain label — AUTH-API-TYPES-IS-VALID-MARKETPLACE-EMAIL-DOMAIN-LABEL-FUNCTION-001

Contract [api-types-is-valid-marketplace-email-domain-label-function.json](api-types-is-valid-marketplace-email-domain-label-function.json), producer
`scripts/verify-api-types-is-valid-marketplace-email-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. isAsciiDigitChar,
isValidMarketplaceEmailDomainChar are read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidMarketplaceEmailDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidMarketplaceEmailDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## Types: is valid pay pal capture paypal id — AUTH-API-TYPES-IS-VALID-PAY-PAL-CAPTURE-PAYPAL-ID-FUNCTION-001

Contract [api-types-is-valid-pay-pal-capture-paypal-id-function.json](api-types-is-valid-pay-pal-capture-paypal-id-function.json), producer
`scripts/verify-api-types-is-valid-pay-pal-capture-paypal-id.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.
isPayPalCapturePaypalIdChar, isAsciiDigitChar, isPayPalCapturePaypalIdAtom are read
from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidPayPalCapturePaypalId(t) iff it has between 1 and 128 characters; every character is one of: -, 0 to 9, A to Z, _ and a to z; and at least one character is one of: 0 to 9, A to Z and a to z |
| length-range | isValidPayPalCapturePaypalId(t) implies it has between 1 and 128 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## WhatsApp: is enrollment command token — PRIV-API-WHATS-APP-IS-ENROLLMENT-COMMAND-TOKEN-FUNCTION-001

Contract [api-whats-app-is-enrollment-command-token-function.json](api-whats-app-is-enrollment-command-token-function.json), producer
`scripts/verify-api-whats-app-is-enrollment-command-token.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isEnrollmentCommandToken(t) iff it is one of "INSCRIBIR", "INSCRIBIRME" |
| length-range | isEnrollmentCommandToken(t) implies it has between 9 and 11 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## WhatsApp: is valid domain label — PRIV-API-WHATS-APP-IS-VALID-DOMAIN-LABEL-FUNCTION-001

Contract [api-whats-app-is-valid-domain-label-function.json](api-whats-app-is-valid-domain-label-function.json), producer
`scripts/verify-api-whats-app-is-valid-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The tests of
Data.Char are read from the tables of base-4.20.2.0. isValidDomainChar,
maxLeadCompletionEmailDomainLabelChars are read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9, A to Z and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## WhatsApp: is valid lead completion token — PRIV-API-WHATS-APP-IS-VALID-LEAD-COMPLETION-TOKEN-FUNCTION-001

Contract [api-whats-app-is-valid-lead-completion-token-function.json](api-whats-app-is-valid-lead-completion-token-function.json), producer
`scripts/verify-api-whats-app-is-valid-lead-completion-token.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The tests of
Data.Char are read from the tables of base-4.20.2.0. isValidLeadCompletionTokenChar,
leadCompletionTokenLength are read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidLeadCompletionToken(t) iff it has exactly 20 characters; and every character is one of: 0 to 9, A to Z and a to z |
| length-range | isValidLeadCompletionToken(t) implies it has exactly 20 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## CheckoutStore: valid provider reference — PAY-COMMERCE-CHECKOUT-STORE-VALID-PROVIDER-REFERENCE-FUNCTION-001

Contract [commerce-checkout-store-valid-provider-reference-function.json](commerce-checkout-store-valid-provider-reference-function.json), producer
`scripts/verify-commerce-checkout-store-valid-provider-reference.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| required-character | validProviderReference(t) implies at least one character is one of: ! to ., 0 to [ and ] to ~ |

Witnesses: accepted text; rejected text. Controls: other text accepted; second text
accepted. What callers do with the verdict and any normalization before the call are
outside this contract.

## DomoRefundStore: valid reference — PAY-COMMERCE-DOMO-REFUND-STORE-VALID-REFERENCE-FUNCTION-001

Contract [commerce-domo-refund-store-valid-reference-function.json](commerce-domo-refund-store-valid-reference-function.json), producer
`scripts/verify-commerce-domo-refund-store-valid-reference.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validReference(t) iff it has between 1 and 256 characters; and every character is one of: - to ., 0 to 9, A to Z, _ and a to z |
| length-range | validReference(t) implies it has between 1 and 256 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## PaymentIntentStore: valid idempotency key — PAY-COMMERCE-PAYMENT-INTENT-STORE-VALID-IDEMPOTENCY-KEY-FUNCTION-001

Contract [commerce-payment-intent-store-valid-idempotency-key-function.json](commerce-payment-intent-store-valid-idempotency-key-function.json), producer
`scripts/verify-commerce-payment-intent-store-valid-idempotency-key.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The tests of
Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validIdempotencyKey(t) iff it has between 16 and 128 characters; and every character is one of: ! to ~ |
| length-range | validIdempotencyKey(t) implies it has between 16 and 128 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## PaymentIntentStore: valid correlation id — PAY-COMMERCE-PAYMENT-INTENT-STORE-VALID-CORRELATION-ID-FUNCTION-001

Contract [commerce-payment-intent-store-valid-correlation-id-function.json](commerce-payment-intent-store-valid-correlation-id-function.json), producer
`scripts/verify-commerce-payment-intent-store-valid-correlation-id.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The tests of
Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validCorrelationId(t) iff it has between 1 and 256 characters; and every character is one of: space to ~ |
| length-range | validCorrelationId(t) implies it has between 1 and 256 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ProviderAdapter: valid provider identifier — MKT-COMMERCE-PROVIDER-ADAPTER-VALID-PROVIDER-IDENTIFIER-FUNCTION-001

Contract [commerce-provider-adapter-valid-provider-identifier-function.json](commerce-provider-adapter-valid-provider-identifier-function.json), producer
`scripts/verify-commerce-provider-adapter-valid-provider-identifier.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validProviderIdentifier(t) iff it has between 1 and 128 characters; and every character is one of: - to ., 0 to 9, A to Z, _ and a to z |
| length-range | validProviderIdentifier(t) implies it has between 1 and 128 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ProviderEventStore: valid encryption key — EVT-COMMERCE-PROVIDER-EVENT-STORE-VALID-ENCRYPTION-KEY-FUNCTION-001

Contract [commerce-provider-event-store-valid-encryption-key-function.json](commerce-provider-event-store-valid-encryption-key-function.json), producer
`scripts/verify-commerce-provider-event-store-valid-encryption-key.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| length-range | validEncryptionKey(t) implies it has at least 32 characters |
| required-character | validEncryptionKey(t) implies at least one character is one of: ! to ~ |

Witnesses: accepted text; rejected text. Controls: other text accepted; other text
accepted 2. What callers do with the verdict and any normalization before the call
are outside this contract.

## ProviderEventStore: valid event type — EVT-COMMERCE-PROVIDER-EVENT-STORE-VALID-EVENT-TYPE-FUNCTION-001

Contract [commerce-provider-event-store-valid-event-type-function.json](commerce-provider-event-store-valid-event-type-function.json), producer
`scripts/verify-commerce-provider-event-store-valid-event-type.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| required-character | validEventType(t) implies at least one character is one of: - to ., 0 to 9, A to Z and _ |

Witnesses: accepted text; rejected text. Controls: other text accepted; second text
accepted. What callers do with the verdict and any normalization before the call are
outside this contract.

## ProviderExecutionStore: valid idempotency key — PAY-COMMERCE-PROVIDER-EXECUTION-STORE-VALID-IDEMPOTENCY-KEY-FUNCTION-001

Contract [commerce-provider-execution-store-valid-idempotency-key-function.json](commerce-provider-execution-store-valid-idempotency-key-function.json), producer
`scripts/verify-commerce-provider-execution-store-valid-idempotency-key.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validIdempotencyKey(t) iff it has between 16 and 128 characters; and every character is one of: ! to ~ |
| length-range | validIdempotencyKey(t) implies it has between 16 and 128 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ProviderExecutionStore: valid provider reference — PAY-COMMERCE-PROVIDER-EXECUTION-STORE-VALID-PROVIDER-REFERENCE-FUNCTION-001

Contract [commerce-provider-execution-store-valid-provider-reference-function.json](commerce-provider-execution-store-valid-provider-reference-function.json), producer
`scripts/verify-commerce-provider-execution-store-valid-provider-reference.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validProviderReference(t) iff it has between 1 and 128 characters; and every character is one of: - to ., 0 to 9, A to Z, _ and a to z |
| length-range | validProviderReference(t) implies it has between 1 and 128 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ProviderExecutionStore: valid encryption key — PAY-COMMERCE-PROVIDER-EXECUTION-STORE-VALID-ENCRYPTION-KEY-FUNCTION-001

Contract [commerce-provider-execution-store-valid-encryption-key-function.json](commerce-provider-execution-store-valid-encryption-key-function.json), producer
`scripts/verify-commerce-provider-execution-store-valid-encryption-key.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| length-range | validEncryptionKey(t) implies it has at least 32 characters |
| required-character | validEncryptionKey(t) implies at least one character is one of: ! to ~ |

Witnesses: accepted text; rejected text. Controls: other text accepted; other text
accepted 2. What callers do with the verdict and any normalization before the call
are outside this contract.

## RefundStore: valid idempotency key — REF-COMMERCE-REFUND-STORE-VALID-IDEMPOTENCY-KEY-FUNCTION-001

Contract [commerce-refund-store-valid-idempotency-key-function.json](commerce-refund-store-valid-idempotency-key-function.json), producer
`scripts/verify-commerce-refund-store-valid-idempotency-key.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| length-range | validIdempotencyKey(t) implies it has at least 16 characters |
| required-character | validIdempotencyKey(t) implies at least one character is one of: ! to ~ |

Witnesses: accepted text; rejected text. Controls: other text accepted; other text
accepted 2. What callers do with the verdict and any normalization before the call
are outside this contract.

## RefundStore: valid provider reference — REF-COMMERCE-REFUND-STORE-VALID-PROVIDER-REFERENCE-FUNCTION-001

Contract [commerce-refund-store-valid-provider-reference-function.json](commerce-refund-store-valid-provider-reference-function.json), producer
`scripts/verify-commerce-refund-store-valid-provider-reference.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| required-character | validProviderReference(t) implies at least one character is one of: - to ., 0 to 9, A to Z, _ and a to z |

Witnesses: accepted text; rejected text. Controls: other text accepted; second text
accepted. What callers do with the verdict and any normalization before the call are
outside this contract.

## Config: valid email part — AUTH-CONFIG-VALID-EMAIL-PART-FUNCTION-001

Contract [config-valid-email-part-function.json](config-valid-email-part-function.json), producer
`scripts/verify-config-valid-email-part.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validEmailPart(t) iff it has at least 1 character; and every character is one of: !, # to apostrophe, * to +, - to 9, =, ? and ^ to ~ |
| length-range | validEmailPart(t) implies it has at least 1 character |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## Config: valid domain label — AUTH-CONFIG-VALID-DOMAIN-LABEL-FUNCTION-001

Contract [config-valid-domain-label-function.json](config-valid-domain-label-function.json), producer
`scripts/verify-config-valid-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validDomainLabel(t) iff it has at least 1 character; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | validDomainLabel(t) implies it has at least 1 character |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## Server: is valid contract email domain label — CONTRACT-CONTRACTS-SERVER-IS-VALID-CONTRACT-EMAIL-DOMAIN-LABEL-FUNCTION-001

Contract [contracts-server-is-valid-contract-email-domain-label-function.json](contracts-server-is-valid-contract-email-domain-label-function.json), producer
`scripts/verify-contracts-server-is-valid-contract-email-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.
isValidContractEmailDomainChar is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidContractEmailDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidContractEmailDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## Server: is valid contract email final domain label — CONTRACT-CONTRACTS-SERVER-IS-VALID-CONTRACT-EMAIL-FINAL-DOMAIN-LABEL-FUNCTION-001

Contract [contracts-server-is-valid-contract-email-final-domain-label-function.json](contracts-server-is-valid-contract-email-final-domain-label-function.json), producer
`scripts/verify-contracts-server-is-valid-contract-email-final-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidContractEmailFinalDomainLabel(t) iff it has at least 2 characters; and at least one character is one of: a to z |
| length-range | isValidContractEmailFinalDomainLabel(t) implies it has at least 2 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## PublicMetadata: is valid normalized course slug — PRIV-COURSES-PUBLIC-METADATA-IS-VALID-NORMALIZED-COURSE-SLUG-FUNCTION-001

Contract [courses-public-metadata-is-valid-normalized-course-slug-function.json](courses-public-metadata-is-valid-normalized-course-slug-function.json), producer
`scripts/verify-courses-public-metadata-is-valid-normalized-course-slug.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidNormalizedCourseSlug(t) iff it has between 1 and 96 characters; every character is one of: -, 0 to 9 and a to z; and at least one character is one of: 0 to 9 and a to z |
| length-range | isValidNormalizedCourseSlug(t) implies it has between 1 and 96 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ContentValidation: valid territory — MEDIA-MUSIC-RELEASE-CONTENT-VALIDATION-VALID-TERRITORY-FUNCTION-001

Contract [music-release-content-validation-valid-territory-function.json](music-release-content-validation-valid-territory-function.json), producer
`scripts/verify-music-release-content-validation-valid-territory.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validTerritory(t) iff it is "Worldwide", or: it has exactly 2 characters; and every character is one of: A to Z |
| length-range | validTerritory(t) implies it has between 2 and 9 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## S3: valid upload id — MEDIA-MUSIC-RELEASE-STORAGE-S3-VALID-UPLOAD-ID-FUNCTION-001

Contract [music-release-storage-s3-valid-upload-id-function.json](music-release-storage-s3-valid-upload-id-function.json), producer
`scripts/verify-music-release-storage-s3-valid-upload-id.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validUploadId(t) iff it has between 1 and 1024 characters; and every character is one of: ! to double quote, $ to % and apostrophe to ~ |
| length-range | validUploadId(t) implies it has between 1 and 1024 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## PublicUrl: is valid email domain label — PRIV-PUBLIC-URL-IS-VALID-EMAIL-DOMAIN-LABEL-FUNCTION-001

Contract [public-url-is-valid-email-domain-label-function.json](public-url-is-valid-email-domain-label-function.json), producer
`scripts/verify-public-url-is-valid-email-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.
isValidEmailDomainChar, maxPublicEmailDomainLabelChars are read from the same
module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidEmailDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidEmailDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## Academy: is valid academy email domain label — AUTH-ROUTES-ACADEMY-IS-VALID-ACADEMY-EMAIL-DOMAIN-LABEL-FUNCTION-001

Contract [routes-academy-is-valid-academy-email-domain-label-function.json](routes-academy-is-valid-academy-email-domain-label-function.json), producer
`scripts/verify-routes-academy-is-valid-academy-email-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.
isValidAcademyEmailDomainChar, maxAcademyEmailDomainLabelChars are read from the
same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidAcademyEmailDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidAcademyEmailDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## EventTicketCheckout: ticket checkout awaits payment — PAY-SERVER-EVENT-TICKET-CHECKOUT-TICKET-CHECKOUT-AWAITS-PAYMENT-FUNCTION-001

Contract [server-event-ticket-checkout-ticket-checkout-awaits-payment-function.json](server-event-ticket-checkout-ticket-checkout-awaits-payment-function.json), producer
`scripts/verify-server-event-ticket-checkout-ticket-checkout-awaits-payment.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | ticketCheckoutAwaitsPayment(t) iff it is one of "awaiting_payment", "failed", "holding" |
| length-range | ticketCheckoutAwaitsPayment(t) implies it has between 6 and 16 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## MusicReleaseUpload: valid sha256 — MEDIA-SERVER-MUSIC-RELEASE-UPLOAD-VALID-SHA256-FUNCTION-001

Contract [server-music-release-upload-valid-sha256-function.json](server-music-release-upload-valid-sha256-function.json), producer
`scripts/verify-server-music-release-upload-valid-sha256.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validSha256(t) iff it has exactly 64 characters; and every character is one of: 0 to 9 and a to f |
| length-range | validSha256(t) implies it has exactly 64 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## MusicReleaseUpload: valid etag — MEDIA-SERVER-MUSIC-RELEASE-UPLOAD-VALID-ETAG-FUNCTION-001

Contract [server-music-release-upload-valid-etag-function.json](server-music-release-upload-valid-etag-function.json), producer
`scripts/verify-server-music-release-upload-valid-etag.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validEtag(t) iff it has between 1 and 256 characters; and every character is one of: double quote, -, 0 to 9, A to F and a to f |
| length-range | validEtag(t) implies it has between 1 and 256 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ServiceStorefront: is datafast checkout creation success — PAY-SERVER-SERVICE-STOREFRONT-IS-DATAFAST-CHECKOUT-CREATION-SUCCESS-FUNCTION-001

Contract [server-service-storefront-is-datafast-checkout-creation-success-function.json](server-service-storefront-is-datafast-checkout-creation-success-function.json), producer
`scripts/verify-server-service-storefront-is-datafast-checkout-creation-success.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| fixed-part | isDatafastCheckoutCreationSuccess(t) implies it contains "000.200.100" |

Witnesses: accepted text; rejected text. Controls: other text accepted; second text
accepted. What callers do with the verdict and any normalization before the call are
outside this contract.

## ServerAdmin: is valid admin email domain label — ID-SERVER-ADMIN-IS-VALID-ADMIN-EMAIL-DOMAIN-LABEL-FUNCTION-001

Contract [server-admin-is-valid-admin-email-domain-label-function.json](server-admin-is-valid-admin-email-domain-label-function.json), producer
`scripts/verify-server-admin-is-valid-admin-email-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.
isValidAdminEmailDomainChar, maxAdminEmailDomainLabelChars are read from the same
module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidAdminEmailDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidAdminEmailDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ServerAuth: is valid auth domain label — ID-SERVER-AUTH-IS-VALID-AUTH-DOMAIN-LABEL-FUNCTION-001

Contract [server-auth-is-valid-auth-domain-label-function.json](server-auth-is-valid-auth-domain-label-function.json), producer
`scripts/verify-server-auth-is-valid-auth-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.
isValidAuthDomainChar, maxAuthEmailDomainLabelChars are read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidAuthDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidAuthDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ServerExtra: is valid checkout holder domain label — PRIV-SERVER-EXTRA-IS-VALID-CHECKOUT-HOLDER-DOMAIN-LABEL-FUNCTION-001

Contract [server-extra-is-valid-checkout-holder-domain-label-function.json](server-extra-is-valid-checkout-holder-domain-label-function.json), producer
`scripts/verify-server-extra-is-valid-checkout-holder-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.
isValidCheckoutHolderDomainChar, maxCheckoutHolderEmailDomainLabelChars are read
from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidCheckoutHolderDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidCheckoutHolderDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ServerExtra: is valid asset photo path segment — PRIV-SERVER-EXTRA-IS-VALID-ASSET-PHOTO-PATH-SEGMENT-FUNCTION-001

Contract [server-extra-is-valid-asset-photo-path-segment-function.json](server-extra-is-valid-asset-photo-path-segment-function.json), producer
`scripts/verify-server-extra-is-valid-asset-photo-path-segment.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The tests of
Data.Char are read from the tables of base-4.20.2.0. isValidAssetPhotoPathChar is
read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidAssetPhotoPathSegment(t) iff it has at least 1 character; every character is one of: - to ., 0 to 9, A to Z, _ and a to z; and it does not start with "." |
| length-range | isValidAssetPhotoPathSegment(t) implies it has at least 1 character |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ServerFeedback: is valid domain label — MEDIA-SERVER-FEEDBACK-IS-VALID-DOMAIN-LABEL-FUNCTION-001

Contract [server-feedback-is-valid-domain-label-function.json](server-feedback-is-valid-domain-label-function.json), producer
`scripts/verify-server-feedback-is-valid-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. isValidDomainChar,
maxFeedbackEmailDomainLabelChars are read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ServerInstagramOAuth: has ambiguous instagram username dots — AUTH-SERVER-INSTAGRAM-O-AUTH-HAS-AMBIGUOUS-INSTAGRAM-USERNAME-DOTS-FUNCTION-001

Contract [server-instagram-o-auth-has-ambiguous-instagram-username-dots-function.json](server-instagram-o-auth-has-ambiguous-instagram-username-dots-function.json), producer
`scripts/verify-server-instagram-o-auth-has-ambiguous-instagram-username-dots.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| fixed-part | hasAmbiguousInstagramUsernameDots(t) implies it contains "." |

Witnesses: accepted text; rejected text. Controls: other text accepted; second text
accepted. What callers do with the verdict and any normalization before the call are
outside this contract.

## ServerProposals: is valid proposal domain label — PROPOSAL-SERVER-PROPOSALS-IS-VALID-PROPOSAL-DOMAIN-LABEL-FUNCTION-001

Contract [server-proposals-is-valid-proposal-domain-label-function.json](server-proposals-is-valid-proposal-domain-label-function.json), producer
`scripts/verify-server-proposals-is-valid-proposal-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.
isValidProposalDomainChar, maxProposalEmailDomainLabelLength are read from the same
module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidProposalDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidProposalDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ServerProposals: is safe template key — PROPOSAL-SERVER-PROPOSALS-IS-SAFE-TEMPLATE-KEY-FUNCTION-001

Contract [server-proposals-is-safe-template-key-function.json](server-proposals-is-safe-template-key-function.json), producer
`scripts/verify-server-proposals-is-safe-template-key.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The tests of
Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isSafeTemplateKey(t) iff every character is one of: -, 0 to 9, A to Z, _ and a to z; and at least one character is one of: 0 to 9, A to Z and a to z |
| characters | isSafeTemplateKey(t) implies every character is one of: -, 0 to 9, A to Z, _ and a to z |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## EventDiscoveryLinkedData: is sitemap document — EVT-SERVICES-EVENT-DISCOVERY-LINKED-DATA-IS-SITEMAP-DOCUMENT-FUNCTION-001

Contract [services-event-discovery-linked-data-is-sitemap-document-function.json](services-event-discovery-linked-data-is-sitemap-document-function.json), producer
`scripts/verify-services-event-discovery-linked-data-is-sitemap-document.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| length-range | isSitemapDocument(t) implies it has at least 7 characters |

Witnesses: accepted text; rejected text. Controls: other text accepted; second text
accepted. What callers do with the verdict and any normalization before the call are
outside this contract.

## StorageVault: valid provider token — MEDIA-STORAGE-VAULT-VALID-PROVIDER-TOKEN-FUNCTION-001

Contract [storage-vault-valid-provider-token-function.json](storage-vault-valid-provider-token-function.json), producer
`scripts/verify-storage-vault-valid-provider-token.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validProviderToken(t) iff it has between 1 and 4096 characters; and every character is one of: ! to ~ |
| length-range | validProviderToken(t) implies it has between 1 and 4096 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## Server: is valid email domain label — PRIV-TRIALS-SERVER-IS-VALID-EMAIL-DOMAIN-LABEL-FUNCTION-001

Contract [trials-server-is-valid-email-domain-label-function.json](trials-server-is-valid-email-domain-label-function.json), producer
`scripts/verify-trials-server-is-valid-email-domain-label.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.
isValidEmailDomainChar, maxPublicEmailDomainLabelChars are read from the same
module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isValidEmailDomainLabel(t) iff it has between 1 and 63 characters; every character is one of: -, 0 to 9 and a to z; it does not start with "-"; and it does not end with "-" |
| length-range | isValidEmailDomainLabel(t) implies it has between 1 and 63 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## InstagramOAuth: non empty text — AUTH-API-INSTAGRAM-O-AUTH-NON-EMPTY-TEXT-FUNCTION-001

Contract [api-instagram-o-auth-non-empty-text-function.json](api-instagram-o-auth-non-empty-text-function.json), producer
`scripts/verify-api-instagram-o-auth-non-empty-text.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmptyText(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## API: normalize optional request text — AUTH-API-NORMALIZE-OPTIONAL-REQUEST-TEXT-FUNCTION-001

Contract [api-normalize-optional-request-text-function.json](api-normalize-optional-request-text-function.json), producer
`scripts/verify-api-normalize-optional-request-text.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | normalizeOptionalRequestText(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## Types: normalize marketplace optional field — AUTH-API-TYPES-NORMALIZE-MARKETPLACE-OPTIONAL-FIELD-FUNCTION-001

Contract [api-types-normalize-marketplace-optional-field-function.json](api-types-normalize-marketplace-optional-field-function.json), producer
`scripts/verify-api-types-normalize-marketplace-optional-field.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | normalizeMarketplaceOptionalField(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## Enrichment: non blank — ART-ARTISTS-ENRICHMENT-NON-BLANK-FUNCTION-001

Contract [artists-enrichment-non-blank-function.json](artists-enrichment-non-blank-function.json), producer
`scripts/verify-artists-enrichment-non-blank.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonBlank(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## Enrichment: signal bucket — ART-ARTISTS-ENRICHMENT-SIGNAL-BUCKET-FUNCTION-001

Contract [artists-enrichment-signal-bucket-function.json](artists-enrichment-signal-bucket-function.json), producer
`scripts/verify-artists-enrichment-signal-bucket.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text is "artist_profile", signalBucket(t) is "profile" |
| case-2 | when no earlier case applies and the text is "party_role", signalBucket(t) is "role" |
| case-3 | when no earlier case applies and the text is "artist_release", signalBucket(t) is "catalog" |
| case-4 | when no earlier case applies and the text is "service_order.artist_id", signalBucket(t) is "service_order" |
| case-5 | when no earlier case applies and the text is "service_storefront_order.artist_name", signalBucket(t) is "service_storefront" |
| case-6 | when no earlier case applies and the text is "catalog_credit.party_id", signalBucket(t) is "catalog_credit" |
| case-7 | when no earlier case applies and the text is "artist_promo_slot.artist_party_id", signalBucket(t) is "promotion" |
| case-8 | when no earlier case applies and the text is "engagement_event.target_artist_id", signalBucket(t) is "engagement" |
| case-9 | when no earlier case applies and this holds of the text (it starts with "fan_"), signalBucket(t) is "fan_relationship" |
| case-10 | when no earlier case applies and the text is "band", signalBucket(t) is "band" |
| case-11 | when no earlier case applies and the text is "band_member.party_id", signalBucket(t) is "band_member" |
| case-12 | when no earlier case applies and this holds of the text (it starts with "live_session"), signalBucket(t) is "live_session" |
| case-13 | when no earlier case applies and the text is "pipeline_card.artist", signalBucket(t) is "pipeline" |
| case-14 | when no earlier case applies and the text is "social_artist_profile", signalBucket(t) is "social_profile" |
| case-15 | when no earlier case applies and the text is one of "event_artist", "event_live_broadcast.artist_id", signalBucket(t) is "event" |
| case-16 | when no earlier case applies and the text is "artist_genre.artist_id", signalBucket(t) is "social_genre" |
| case-17 | when no earlier case applies and the text is "artist_follow.artist_id", signalBucket(t) is "fan_relationship" |
| case-18 | when no earlier case applies and the text is "external_artist_ref", signalBucket(t) is "external_event_provider" |
| case-19 | when no earlier case applies and this holds of the text (it starts with "social_sync"), signalBucket(t) is "social_sync" |
| case-20 | when no earlier case applies and this holds of the text (it does not start with "fan_"; it does not start with "live_session"; and it does not start with "social_sync"), signalBucket(t) is the text itself |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## CampaignAutomation: non empty text — PRIV-CAMPAIGN-AUTOMATION-NON-EMPTY-TEXT-FUNCTION-001

Contract [campaign-automation-non-empty-text-function.json](campaign-automation-non-empty-text-function.json), producer
`scripts/verify-campaign-automation-non-empty-text.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmptyText(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## CheckoutStore: normalize currency — PAY-COMMERCE-CHECKOUT-STORE-NORMALIZE-CURRENCY-FUNCTION-001

Contract [commerce-checkout-store-normalize-currency-function.json](commerce-checkout-store-normalize-currency-function.json), producer
`scripts/verify-commerce-checkout-store-normalize-currency.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toUpper makes of it |
| settled-result | T.toUpper changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## PaymentIntentStore: normalized currency — PAY-COMMERCE-PAYMENT-INTENT-STORE-NORMALIZED-CURRENCY-FUNCTION-001

Contract [commerce-payment-intent-store-normalized-currency-function.json](commerce-payment-intent-store-normalized-currency-function.json), producer
`scripts/verify-commerce-payment-intent-store-normalized-currency.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toUpper makes of it |
| settled-result | T.toUpper changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## PaypalWebhook: is provider reference — STORE-COMMERCE-PAYPAL-WEBHOOK-IS-PROVIDER-REFERENCE-FUNCTION-001

Contract [commerce-paypal-webhook-is-provider-reference-function.json](commerce-paypal-webhook-is-provider-reference-function.json), producer
`scripts/verify-commerce-paypal-webhook-is-provider-reference.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | isProviderReference(t) iff it has between 1 and 256 characters; every character is one of: - to ., 0 to 9, A to Z, _ and a to z; and at least one character is one of: 0 to 9, A to Z and a to z |
| length-range | isProviderReference(t) implies it has between 1 and 256 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## PaypalWebhook: valid paypal event type — STORE-COMMERCE-PAYPAL-WEBHOOK-VALID-PAYPAL-EVENT-TYPE-FUNCTION-001

Contract [commerce-paypal-webhook-valid-paypal-event-type-function.json](commerce-paypal-webhook-valid-paypal-event-type-function.json), producer
`scripts/verify-commerce-paypal-webhook-valid-paypal-event-type.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| accepted-texts | validPaypalEventType(t) iff it has between 1 and 100 characters; and every character is one of: - to ., 0 to 9, A to Z and _ |
| length-range | validPaypalEventType(t) implies it has between 1 and 100 characters |

Witnesses: accepted text; rejected text. Controls: accepted text rejected; other
text accepted. What callers do with the verdict and any normalization before the
call are outside this contract.

## ProviderAdapter: normalized currency — MKT-COMMERCE-PROVIDER-ADAPTER-NORMALIZED-CURRENCY-FUNCTION-001

Contract [commerce-provider-adapter-normalized-currency-function.json](commerce-provider-adapter-normalized-currency-function.json), producer
`scripts/verify-commerce-provider-adapter-normalized-currency.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toUpper makes of it |
| settled-result | T.toUpper changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## PlaceToPay: valid https url — PAY-COMMERCE-PROVIDER-ADAPTER-PLACE-TO-PAY-VALID-HTTPS-URL-FUNCTION-001

Contract [commerce-provider-adapter-place-to-pay-valid-https-url-function.json](commerce-provider-adapter-place-to-pay-valid-https-url-function.json), producer
`scripts/verify-commerce-provider-adapter-place-to-pay-valid-https-url.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| length-range | validHttpsUrl(t) implies it has at least 8 characters |

Witnesses: accepted text; rejected text. Controls: other text accepted; second text
accepted. What callers do with the verdict and any normalization before the call are
outside this contract.

## ProviderCapabilities: normalize currency — MKT-COMMERCE-PROVIDER-CAPABILITIES-NORMALIZE-CURRENCY-FUNCTION-001

Contract [commerce-provider-capabilities-normalize-currency-function.json](commerce-provider-capabilities-normalize-currency-function.json), producer
`scripts/verify-commerce-provider-capabilities-normalize-currency.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toUpper makes of it |
| settled-result | T.toUpper changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## ProviderCapabilities: normalized — MKT-COMMERCE-PROVIDER-CAPABILITIES-NORMALIZED-FUNCTION-001

Contract [commerce-provider-capabilities-normalized-function.json](commerce-provider-capabilities-normalized-function.json), producer
`scripts/verify-commerce-provider-capabilities-normalized.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toLower makes of it |
| settled-result | T.toLower changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## ProviderCapabilities: product flow from text — MKT-COMMERCE-PROVIDER-CAPABILITIES-PRODUCT-FLOW-FROM-TEXT-FUNCTION-001

Contract [commerce-provider-capabilities-product-flow-from-text-function.json](commerce-provider-capabilities-product-flow-from-text-function.json), producer
`scripts/verify-commerce-provider-capabilities-product-flow-from-text.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The case conversions
are read from the tables of text-2.1.3. The tests of Data.Char are read from the
tables of base-4.20.2.0. normalized is read from the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text without surrounding white space, converted by T.toLower is "merchandise", productFlowFromText(t) is Just FlowMerchandise |
| case-2 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "booking", productFlowFromText(t) is Just FlowBooking |
| case-3 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "professional_service", productFlowFromText(t) is Just FlowProfessionalService |
| case-4 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "course", productFlowFromText(t) is Just FlowCourse |
| case-5 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "event_ticket", productFlowFromText(t) is Just FlowEventTicket |
| case-6 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "digital_product", productFlowFromText(t) is Just FlowDigitalProduct |
| case-7 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "subscription", productFlowFromText(t) is Just FlowSubscription |
| case-8 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "marketplace", productFlowFromText(t) is Just FlowMarketplace |
| other-texts | when no case applies, productFlowFromText(t) is Nothing |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## RefundStore: normalize currency — REF-COMMERCE-REFUND-STORE-NORMALIZE-CURRENCY-FUNCTION-001

Contract [commerce-refund-store-normalize-currency-function.json](commerce-refund-store-normalize-currency-function.json), producer
`scripts/verify-commerce-refund-store-normalize-currency.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toUpper makes of it |
| settled-result | T.toUpper changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## Config: is valid connection ssl mode — AUTH-CONFIG-IS-VALID-CONNECTION-SSL-MODE-FUNCTION-001

Contract [config-is-valid-connection-ssl-mode-function.json](config-is-valid-connection-ssl-mode-function.json), producer
`scripts/verify-config-is-valid-connection-ssl-mode.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The tests of
Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| length-range | isValidConnectionSslMode(t) implies it has at least 5 characters |
| required-character | isValidConnectionSslMode(t) implies at least one character is a character for which Data.Char.isSpace does not hold |

Witnesses: accepted text; rejected text. Controls: other text accepted; other text
accepted 2. What callers do with the verdict and any normalization before the call
are outside this contract.

## Config: non empty — AUTH-CONFIG-NON-EMPTY-FUNCTION-001

Contract [config-non-empty-function.json](config-non-empty-function.json), producer
`scripts/verify-config-non-empty.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmpty(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## Metadata: normalize slug — COURSE-COURSES-METADATA-NORMALIZE-SLUG-FUNCTION-001

Contract [courses-metadata-normalize-slug-function.json](courses-metadata-normalize-slug-function.json), producer
`scripts/verify-courses-metadata-normalize-slug.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toLower makes of it |
| settled-result | T.toLower changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## Production: normalize locale — PRIV-COURSES-PRODUCTION-NORMALIZE-LOCALE-FUNCTION-001

Contract [courses-production-normalize-locale-function.json](courses-production-normalize-locale-function.json), producer
`scripts/verify-courses-production-normalize-locale.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; any characters may be dropped after it |
| result-text | for that part: every character is one of: any character except - and _; and its first character is one of: any character except - and _; every character for which Data.Char.isSpace holds |
| converted-result | the result is that part with every character replaced by what T.toLower makes of it |
| settled-result | T.toLower changes no character of the result |

Witnesses: a result; another result. Controls: strip end for strip; drop 1 for
strip. What callers do with the result are outside this contract.

## PublicMetadata: clean optional — PRIV-COURSES-PUBLIC-METADATA-CLEAN-OPTIONAL-FUNCTION-001

Contract [courses-public-metadata-clean-optional-function.json](courses-public-metadata-clean-optional-function.json), producer
`scripts/verify-courses-public-metadata-clean-optional.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | cleanOptional(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## Cron: build summary — AUTH-CRON-BUILD-SUMMARY-FUNCTION-001

Contract [cron-build-summary-function.json](cron-build-summary-function.json), producer
`scripts/verify-cron-build-summary.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | buildSummary(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; any characters may be dropped after it |
| result-text | for the result: it has between 1 and 180 characters; and its first character is a character for which Data.Char.isSpace does not hold |

Witnesses: a result; another result; no result; no text. Controls: strip end for
strip; take 1 for strip. What callers do with the result are outside this contract.

## Cron: non empty text — AUTH-CRON-NON-EMPTY-TEXT-FUNCTION-001

Contract [cron-non-empty-text-function.json](cron-non-empty-text-function.json), producer
`scripts/verify-cron-non-empty-text.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmptyText(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## Cron: normalize handle — AUTH-CRON-NORMALIZE-HANDLE-FUNCTION-001

Contract [cron-normalize-handle-function.json](cron-normalize-handle-function.json), producer
`scripts/verify-cron-normalize-handle.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; any characters may be dropped before it; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: its first character is one of: any character except @; and its last character is a character for which Data.Char.isSpace does not hold |

Witnesses: a result; another result. Controls: strip start for strip; take 1 for
strip. What callers do with the result are outside this contract.

## Datil: payment medium — EVT-INVOICE-DATIL-PAYMENT-MEDIUM-FUNCTION-001

Contract [invoice-datil-payment-medium-function.json](invoice-datil-payment-medium-function.json), producer
`scripts/verify-invoice-datil-payment-medium.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text is "bank_transfer", paymentMedium(t) is "transferencia" |
| case-2 | when no earlier case applies and the text is "datafast", paymentMedium(t) is "tarjeta_credito" |
| other-texts | when no case applies, paymentMedium(t) is "otros" |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## Types: parse work priority — OPS-OPERATIONS-TYPES-PARSE-WORK-PRIORITY-FUNCTION-001

Contract [operations-types-parse-work-priority-function.json](operations-types-parse-work-priority-function.json), producer
`scripts/verify-operations-types-parse-work-priority.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The case conversions
are read from the tables of text-2.1.3.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text without surrounding white space, converted by T.toLower is "urgent", parseWorkPriority(t) is Just Urgent |
| case-2 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "high", parseWorkPriority(t) is Just High |
| case-3 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "normal", parseWorkPriority(t) is Just Normal |
| case-4 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "low", parseWorkPriority(t) is Just Low |
| other-texts | when no case applies, parseWorkPriority(t) is Nothing |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## Types: parse work status — OPS-OPERATIONS-TYPES-PARSE-WORK-STATUS-FUNCTION-001

Contract [operations-types-parse-work-status-function.json](operations-types-parse-work-status-function.json), producer
`scripts/verify-operations-types-parse-work-status.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The case conversions
are read from the tables of text-2.1.3.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text without surrounding white space, converted by T.toLower is "new", parseWorkStatus(t) is Just WorkNew |
| case-2 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "seen", parseWorkStatus(t) is Just WorkSeen |
| case-3 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "assigned", parseWorkStatus(t) is Just WorkAssigned |
| case-4 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "in_progress", parseWorkStatus(t) is Just WorkInProgress |
| case-5 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "waiting", parseWorkStatus(t) is Just WorkWaiting |
| case-6 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "resolved", parseWorkStatus(t) is Just WorkResolved |
| case-7 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "archived", parseWorkStatus(t) is Just WorkArchived |
| other-texts | when no case applies, parseWorkStatus(t) is Nothing |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## RagStore: non empty — AUTH-RAG-STORE-NON-EMPTY-FUNCTION-001

Contract [rag-store-non-empty-function.json](rag-store-non-empty-function.json), producer
`scripts/verify-rag-store-non-empty.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmpty(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## Seed: normalize email — ID-SEED-NORMALIZE-EMAIL-FUNCTION-001

Contract [seed-normalize-email-function.json](seed-normalize-email-function.json), producer
`scripts/verify-seed-normalize-email.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toLower makes of it |
| settled-result | T.toLower changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## Seed: youtube thumbnail url — ID-SEED-YOUTUBE-THUMBNAIL-URL-FUNCTION-001

Contract [seed-youtube-thumbnail-url-function.json](seed-youtube-thumbnail-url-function.json), producer
`scripts/verify-seed-youtube-thumbnail-url.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| every-text | for every text, youtubeThumbnailUrl(t) is "https://i.ytimg.com/vi/" followed by the text followed by "/hqdefault.jpg" |

Witnesses: text 1; text 2. Controls: changed literal 1; changed literal 2. What
callers do with the outcome are outside this contract.

## ServerAdmin: normalise category — ID-SERVER-ADMIN-NORMALISE-CATEGORY-FUNCTION-001

Contract [server-admin-normalise-category-function.json](server-admin-normalise-category-function.json), producer
`scripts/verify-server-admin-normalise-category.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toLower makes of it |
| settled-result | T.toLower changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## ServerAdmin: normalise text — ID-SERVER-ADMIN-NORMALISE-TEXT-FUNCTION-001

Contract [server-admin-normalise-text-function.json](server-admin-normalise-text-function.json), producer
`scripts/verify-server-admin-normalise-text.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | normaliseText(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## ServerAuth: clean optional — ID-SERVER-AUTH-CLEAN-OPTIONAL-FUNCTION-001

Contract [server-auth-clean-optional-function.json](server-auth-clean-optional-function.json), producer
`scripts/verify-server-auth-clean-optional.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | cleanOptional(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## ServerAuth: provider account email in use error — ID-SERVER-AUTH-PROVIDER-ACCOUNT-EMAIL-IN-USE-ERROR-FUNCTION-001

Contract [server-auth-provider-account-email-in-use-error-function.json](server-auth-provider-account-email-in-use-error-function.json), producer
`scripts/verify-server-auth-provider-account-email-in-use-error.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| every-text | for every text, providerAccountEmailInUseError(t) is "Ya existe una cuenta TDF con este correo. Inicia sesión con tu contraseña para conectar " followed by the text followed by "." |

Witnesses: text 1; text 2. Controls: changed literal 1; changed literal 2. What
callers do with the outcome are outside this contract.

## ServerAuth: strip outer ascii spaces — ID-SERVER-AUTH-STRIP-OUTER-ASCII-SPACES-FUNCTION-001

Contract [server-auth-strip-outer-ascii-spaces-function.json](server-auth-strip-outer-ascii-spaces-function.json), producer
`scripts/verify-server-auth-strip-outer-ascii-spaces.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: space; only these are dropped after it: space |
| result-text | for the result: its first character is one of: any character except space; and its last character is one of: any character except space |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: drop while for drop around; drop
while end for drop around. What callers do with the result are outside this
contract.

## Catalog: non empty — REC-SERVER-CATALOG-NON-EMPTY-FUNCTION-001

Contract [server-catalog-non-empty-function.json](server-catalog-non-empty-function.json), producer
`scripts/verify-server-catalog-non-empty.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmpty(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## Catalog: uuid text expr — REC-SERVER-CATALOG-UUID-TEXT-EXPR-FUNCTION-001

Contract [server-catalog-uuid-text-expr-function.json](server-catalog-uuid-text-expr-function.json), producer
`scripts/verify-server-catalog-uuid-text-expr.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when this holds of the text (it starts with "NULL"), uuidTextExpr(t) is "NULL::text" |
| case-2 | when no earlier case applies and this holds of the text (it does not start with "NULL"), uuidTextExpr(t) is the text followed by "::text" |

Witnesses: text 1; text 2. Controls: changed literal 1; changed literal 2. What
callers do with the outcome are outside this contract.

## CommerceOperations: provider query outcome — PAY-SERVER-COMMERCE-OPERATIONS-PROVIDER-QUERY-OUTCOME-FUNCTION-001

Contract [server-commerce-operations-provider-query-outcome-function.json](server-commerce-operations-provider-query-outcome-function.json), producer
`scripts/verify-server-commerce-operations-provider-query-outcome.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text is "retry_exhausted", providerQueryOutcome(t) is "retry_exhausted" |
| case-2 | when no earlier case applies and the text is "process_switch_disabled", providerQueryOutcome(t) is "process_switch_disabled" |
| case-3 | when no earlier case applies and the text is "binding_changed", providerQueryOutcome(t) is "binding_changed" |
| case-4 | when no earlier case applies and the text is "query_unavailable", providerQueryOutcome(t) is "query_unavailable" |
| case-5 | when no earlier case applies and the text is "query_unsupported", providerQueryOutcome(t) is "query_unsupported" |
| case-6 | when no earlier case applies and the text is "query_binding_mismatch", providerQueryOutcome(t) is "query_binding_mismatch" |
| case-7 | when no earlier case applies and the text is "query_application_rejected", providerQueryOutcome(t) is "query_application_rejected" |
| case-8 | when no earlier case applies and the text is "query_applied", providerQueryOutcome(t) is "query_applied" |
| case-9 | when no earlier case applies and the text is "provider_nonterminal", providerQueryOutcome(t) is "provider_nonterminal" |
| case-10 | when no earlier case applies and the text is "provider_requires_review", providerQueryOutcome(t) is "provider_requires_review" |
| case-11 | when no earlier case applies and the text is "configuration_revoked", providerQueryOutcome(t) is "configuration_revoked" |
| case-12 | when no earlier case applies and the text is "operation_already_terminal", providerQueryOutcome(t) is "operation_already_terminal" |
| case-13 | when no earlier case applies and the text is "immutable_binding_unavailable", providerQueryOutcome(t) is "immutable_binding_unavailable" |
| other-texts | when no case applies, providerQueryOutcome(t) is "unrecognized" |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## DDEX: non empty — REC-SERVER-DDEX-NON-EMPTY-FUNCTION-001

Contract [server-ddex-non-empty-function.json](server-ddex-non-empty-function.json), producer
`scripts/verify-server-ddex-non-empty.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmpty(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## Directory: active offer sql — ID-SERVER-DIRECTORY-ACTIVE-OFFER-SQL-FUNCTION-001

Contract [server-directory-active-offer-sql-function.json](server-directory-active-offer-sql-function.json), producer
`scripts/verify-server-directory-active-offer-sql.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| every-text | for every text, activeOfferSql(t) is the text followed by ".status IN ('submitted','viewed','shortlisted','countered_by_author','countered_by_applicant') AND (" followed by the text followed by ".offer_expires_at IS NULL OR " followed by the text followed by ".offer_expires_at>now())" |

Witnesses: text 1; text 2. Controls: changed literal 1; changed literal 2. What
callers do with the outcome are outside this contract.

## Directory: clean optional text — ID-SERVER-DIRECTORY-CLEAN-OPTIONAL-TEXT-FUNCTION-001

Contract [server-directory-clean-optional-text-function.json](server-directory-clean-optional-text-function.json), producer
`scripts/verify-server-directory-clean-optional-text.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | cleanOptionalText(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## Directory: favorite target eligibility sql — ID-SERVER-DIRECTORY-FAVORITE-TARGET-ELIGIBILITY-SQL-FUNCTION-001

Contract [server-directory-favorite-target-eligibility-sql-function.json](server-directory-favorite-target-eligibility-sql-function.json), producer
`scripts/verify-server-directory-favorite-target-eligibility-sql.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text is "event", favoriteTargetEligibilitySql(t) is "EXISTS (SELECT 1 FROM directory_public_event event WHERE event.id=CAST(requested.target_id AS bigint) AND event.start_time>=CURRENT_TIMESTAMP)" |
| case-2 | when no earlier case applies and the text is "venue", favoriteTargetEligibilitySql(t) is "EXISTS (SELECT 1 FROM directory_public_venue venue WHERE venue.id=CAST(requested.target_id AS bigint))" |
| case-3 | when no earlier case applies and the text is "profile", favoriteTargetEligibilitySql(t) is "EXISTS (SELECT 1 FROM directory_public_profile profile WHERE profile.id=CAST(requested.target_id AS uuid))" |
| case-4 | when no earlier case applies and the text is "classified", favoriteTargetEligibilitySql(t) is "EXISTS (SELECT 1 FROM classified item JOIN directory_public_profile author ON author.id=item.author_profile_id WHERE item.id=CAST(requested.target_id AS uuid) AND item.status='published' AND item.moderation_status='allowed' AND item.expires_at>CURRENT_TIMESTAMP)" |
| other-texts | when no case applies, favoriteTargetEligibilitySql(t) is "FALSE" |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## Directory: normalize optional — ID-SERVER-DIRECTORY-NORMALIZE-OPTIONAL-FUNCTION-001

Contract [server-directory-normalize-optional-function.json](server-directory-normalize-optional-function.json), producer
`scripts/verify-server-directory-normalize-optional.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | normalizeOptional(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## Directory: safe stored profile url sql — ID-SERVER-DIRECTORY-SAFE-STORED-PROFILE-URL-SQL-FUNCTION-001

Contract [server-directory-safe-stored-profile-url-sql-function.json](server-directory-safe-stored-profile-url-sql-function.json), producer
`scripts/verify-server-directory-safe-stored-profile-url-sql.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| every-text | for every text, safeStoredProfileUrlSql(t) is "(strpos(" followed by the text followed by ",chr(92))=0 AND ((" followed by the text followed by " ~* '^https{0,1}://[^[:space:][:cntrl:]]+$' AND split_part(" followed by the text followed by ",'/',3) NOT LIKE '%@%') OR " followed by the text followed by " ~ '^/[^/[:space:][:cntrl:]][^[:space:][:cntrl:]]*$'))" |

Witnesses: text 1; text 2. Controls: changed literal 1; changed literal 2. What
callers do with the outcome are outside this contract.

## ServerExtra: non empty text — PRIV-SERVER-EXTRA-NON-EMPTY-TEXT-FUNCTION-001

Contract [server-extra-non-empty-text-function.json](server-extra-non-empty-text-function.json), producer
`scripts/verify-server-extra-non-empty-text.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmptyText(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## ServerExtra: normalize asset search query — PRIV-SERVER-EXTRA-NORMALIZE-ASSET-SEARCH-QUERY-FUNCTION-001

Contract [server-extra-normalize-asset-search-query-function.json](server-extra-normalize-asset-search-query-function.json), producer
`scripts/verify-server-extra-normalize-asset-search-query.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | normalizeAssetSearchQuery(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | that part is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is made from a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toCaseFold makes of it |
| settled-result | T.toCaseFold changes no character of the result |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## ServerExtra: normalize optional text field — PRIV-SERVER-EXTRA-NORMALIZE-OPTIONAL-TEXT-FIELD-FUNCTION-001

Contract [server-extra-normalize-optional-text-field-function.json](server-extra-normalize-optional-text-field-function.json), producer
`scripts/verify-server-extra-normalize-optional-text-field.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | normalizeOptionalTextField(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## ServerExtra: strip non empty text — PRIV-SERVER-EXTRA-STRIP-NON-EMPTY-TEXT-FUNCTION-001

Contract [server-extra-strip-non-empty-text-function.json](server-extra-strip-non-empty-text-function.json), producer
`scripts/verify-server-extra-strip-non-empty-text.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | stripNonEmptyText(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## ServerFeedback: normalize optional feedback text — MEDIA-SERVER-FEEDBACK-NORMALIZE-OPTIONAL-FEEDBACK-TEXT-FUNCTION-001

Contract [server-feedback-normalize-optional-feedback-text-function.json](server-feedback-normalize-optional-feedback-text-function.json), producer
`scripts/verify-server-feedback-normalize-optional-feedback-text.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | normalizeOptionalFeedbackText(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## ServerLiveSessions: live session musician party notes — MEDIA-SERVER-LIVE-SESSIONS-LIVE-SESSION-MUSICIAN-PARTY-NOTES-FUNCTION-001

Contract [server-live-sessions-live-session-musician-party-notes-function.json](server-live-sessions-live-session-musician-party-notes-function.json), producer
`scripts/verify-server-live-sessions-live-session-musician-party-notes.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | liveSessionMusicianPartyNotes(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## Merch: non blank — PAY-SERVER-MERCH-NON-BLANK-FUNCTION-001

Contract [server-merch-non-blank-function.json](server-merch-non-blank-function.json), producer
`scripts/verify-server-merch-non-blank.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonBlank(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## ServerProposals: canonical template key — PROPOSAL-SERVER-PROPOSALS-CANONICAL-TEMPLATE-KEY-FUNCTION-001

Contract [server-proposals-canonical-template-key-function.json](server-proposals-canonical-template-key-function.json), producer
`scripts/verify-server-proposals-canonical-template-key.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toLower makes of it |
| settled-result | T.toLower changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## ServerProposals: normalize proposal status — PROPOSAL-SERVER-PROPOSALS-NORMALIZE-PROPOSAL-STATUS-FUNCTION-001

Contract [server-proposals-normalize-proposal-status-function.json](server-proposals-normalize-proposal-status-function.json), producer
`scripts/verify-server-proposals-normalize-proposal-status.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The case conversions
are read from the tables of text-2.1.3.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text without surrounding white space, converted by T.toLower is "draft", normalizeProposalStatus(t) is Just "draft" |
| case-2 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "sent", normalizeProposalStatus(t) is Just "sent" |
| other-texts | when no case applies, normalizeProposalStatus(t) is Nothing |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## ServerProposals: normalize text — PROPOSAL-SERVER-PROPOSALS-NORMALIZE-TEXT-FUNCTION-001

Contract [server-proposals-normalize-text-function.json](server-proposals-normalize-text-function.json), producer
`scripts/verify-server-proposals-normalize-text.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | normalizeText(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## ServerRadio: facet counts — AUTH-SERVER-RADIO-FACET-COUNTS-FUNCTION-001

Contract [server-radio-facet-counts-function.json](server-radio-facet-counts-function.json), producer
`scripts/verify-server-radio-facet-counts.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| every-text | for every text, facetCounts(t) is "coalesce((SELECT jsonb_agg(jsonb_build_object('id',id,'count',total) ORDER BY total DESC,id) FROM (" followed by the text followed by ") facet),'[]'::jsonb)" |

Witnesses: text 1; text 2. Controls: changed literal 1; changed literal 2. What
callers do with the outcome are outside this contract.

## Reviews: marketplace listing public clause — WEB-SERVER-REVIEWS-MARKETPLACE-LISTING-PUBLIC-CLAUSE-FUNCTION-001

Contract [server-reviews-marketplace-listing-public-clause-function.json](server-reviews-marketplace-listing-public-clause-function.json), producer
`scripts/verify-server-reviews-marketplace-listing-public-clause.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| every-text | for every text, marketplaceListingPublicClause(t) is the text followed by ".active OR EXISTS (SELECT 1 FROM marketplace_order_item public_item JOIN marketplace_sale_fulfillment_event delivered ON delivered.order_id=public_item.order_id AND delivered.to_status='delivered' WHERE public_item.listing_id=" followed by the text followed by ".id AND delivered.created_at=" followed by the text followed by ".updated_at)" |

Witnesses: text 1; text 2. Controls: changed literal 1; changed literal 2. What
callers do with the outcome are outside this contract.

## SocialSync: build summary — SOCIAL-SERVER-SOCIAL-SYNC-BUILD-SUMMARY-FUNCTION-001

Contract [server-social-sync-build-summary-function.json](server-social-sync-build-summary-function.json), producer
`scripts/verify-server-social-sync-build-summary.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | buildSummary(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; any characters may be dropped after it |
| result-text | for the result: it has between 1 and 180 characters; and its first character is a character for which Data.Char.isSpace does not hold |

Witnesses: a result; another result; no result; no text. Controls: strip end for
strip; take 1 for strip. What callers do with the result are outside this contract.

## SocialSync: non empty text — SOCIAL-SERVER-SOCIAL-SYNC-NON-EMPTY-TEXT-FUNCTION-001

Contract [server-social-sync-non-empty-text-function.json](server-social-sync-non-empty-text-function.json), producer
`scripts/verify-server-social-sync-non-empty-text.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmptyText(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## SocialSync: normalize platform — SOCIAL-SERVER-SOCIAL-SYNC-NORMALIZE-PLATFORM-FUNCTION-001

Contract [server-social-sync-normalize-platform-function.json](server-social-sync-normalize-platform-function.json), producer
`scripts/verify-server-social-sync-normalize-platform.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| part-of-the-text | that part is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is made from a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for that part: its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| converted-result | the result is that part with every character replaced by what T.toLower makes of it |
| settled-result | T.toLower changes no character of the result |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result. Controls: strip start for strip; strip end for
strip. What callers do with the result are outside this contract.

## EventDiscoveryPublication: is draft source status — EVT-SERVICES-EVENT-DISCOVERY-PUBLICATION-IS-DRAFT-SOURCE-STATUS-FUNCTION-001

Contract [services-event-discovery-publication-is-draft-source-status-function.json](services-event-discovery-publication-is-draft-source-status-function.json), producer
`scripts/verify-services-event-discovery-publication-is-draft-source-status.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The tests of
Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| length-range | isDraftSourceStatus(t) implies it has at least 6 characters |
| required-character | isDraftSourceStatus(t) implies at least one character is a character for which Data.Char.isSpace does not hold |

Witnesses: accepted text; rejected text. Controls: other text accepted; other text
accepted 2. What callers do with the verdict and any normalization before the call
are outside this contract.

## EventLogisticsRoutes: google travel mode — EVT-SERVICES-EVENT-LOGISTICS-ROUTES-GOOGLE-TRAVEL-MODE-FUNCTION-001

Contract [services-event-logistics-routes-google-travel-mode-function.json](services-event-logistics-routes-google-travel-mode-function.json), producer
`scripts/verify-services-event-logistics-routes-google-travel-mode.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The case conversions
are read from the tables of text-2.1.3.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text without surrounding white space, converted by T.toCaseFold is "walk", googleTravelMode(t) is "WALK" |
| case-2 | when no earlier case applies and the text without surrounding white space, converted by T.toCaseFold is "bicycle", googleTravelMode(t) is "BICYCLE" |
| case-3 | when no earlier case applies and the text without surrounding white space, converted by T.toCaseFold is "two_wheeler", googleTravelMode(t) is "TWO_WHEELER" |
| case-4 | when no earlier case applies and the text without surrounding white space, converted by T.toCaseFold is "transit", googleTravelMode(t) is "TRANSIT" |
| other-texts | when no case applies, googleTravelMode(t) is "DRIVE" |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## FacebookMessaging: non empty text — MSG-SERVICES-FACEBOOK-MESSAGING-NON-EMPTY-TEXT-FUNCTION-001

Contract [services-facebook-messaging-non-empty-text-function.json](services-facebook-messaging-non-empty-text-function.json), producer
`scripts/verify-services-facebook-messaging-non-empty-text.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmptyText(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## InstagramMessaging: non empty text — MSG-SERVICES-INSTAGRAM-MESSAGING-NON-EMPTY-TEXT-FUNCTION-001

Contract [services-instagram-messaging-non-empty-text-function.json](services-instagram-messaging-non-empty-text-function.json), producer
`scripts/verify-services-instagram-messaging-non-empty-text.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmptyText(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## LlmChat: non empty text — SOCIAL-SERVICES-LLM-CHAT-NON-EMPTY-TEXT-FUNCTION-001

Contract [services-llm-chat-non-empty-text-function.json](services-llm-chat-non-empty-text-function.json), producer
`scripts/verify-services-llm-chat-non-empty-text.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | nonEmptyText(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## Server: normalize class session status filter — PRIV-TRIALS-SERVER-NORMALIZE-CLASS-SESSION-STATUS-FILTER-FUNCTION-001

Contract [trials-server-normalize-class-session-status-filter-function.json](trials-server-normalize-class-session-status-filter-function.json), producer
`scripts/verify-trials-server-normalize-class-session-status-filter.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The case conversions
are read from the tables of text-2.1.3.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| case-1 | when the text without surrounding white space, converted by T.toLower is "programada", normalizeClassSessionStatusFilter(t) is Just "programada" |
| case-2 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "por-confirmar", normalizeClassSessionStatusFilter(t) is Just "por-confirmar" |
| case-3 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "realizada", normalizeClassSessionStatusFilter(t) is Just "realizada" |
| case-4 | when no earlier case applies and the text without surrounding white space, converted by T.toLower is "cancelada", normalizeClassSessionStatusFilter(t) is Just "cancelada" |
| other-texts | when no case applies, normalizeClassSessionStatusFilter(t) is Nothing |

Witnesses: text 1; text 2; text 3. Controls: changed literal 1; changed literal 2.
What callers do with the outcome are outside this contract.

## UserActivity: clean display name — GROWTH-USER-ACTIVITY-CLEAN-DISPLAY-NAME-FUNCTION-001

Contract [user-activity-clean-display-name-function.json](user-activity-clean-display-name-function.json), producer
`scripts/verify-user-activity-clean-display-name.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point. The result is read as
a part of the input: where it starts and how long it is. The tests of Data.Char are
read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | cleanDisplayName(t) is present iff this holds of the text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the text, unchanged and in their places |
| dropped-characters | the result is a part of the text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the text fits the two descriptions above |

Witnesses: a result; another result; no result. Controls: strip start for strip;
strip end for strip. What callers do with the result are outside this contract.

## History: clean maybe text — MSG-WHATS-APP-HISTORY-CLEAN-MAYBE-TEXT-FUNCTION-001

Contract [whats-app-history-clean-maybe-text-function.json](whats-app-history-clean-maybe-text-function.json), producer
`scripts/verify-whats-app-history-clean-maybe-text.py`. The text ranges over every finite sequence of Unicode code points, of any length,
and may be absent. The functions of Data.Text the body uses are read as the text
package defines them on such a sequence, and characters are compared by code point.
The result is read as a part of the input: where it starts and how long it is. The
tests of Data.Char are read from the tables of base-4.20.2.0.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| present-when | cleanMaybeText(t) is present iff a text is given and this holds of the given text: at least one character is a character for which Data.Char.isSpace does not hold |
| part-of-the-text | the result is consecutive characters of the given text, unchanged and in their places |
| dropped-characters | the result is a part of the given text; only these are dropped before it: every character for which Data.Char.isSpace holds; only these are dropped after it: every character for which Data.Char.isSpace holds |
| result-text | for the result: it has at least 1 character; its first character is a character for which Data.Char.isSpace does not hold; and its last character is a character for which Data.Char.isSpace does not hold |
| only-such-part | no other part of the given text fits the two descriptions above |

Witnesses: a result; another result; no result; no text. Controls: strip start for
strip; strip end for strip. What callers do with the result are outside this
contract.

## History: is whats app template placeholder — MSG-WHATS-APP-HISTORY-IS-WHATS-APP-TEMPLATE-PLACEHOLDER-FUNCTION-001

Contract [whats-app-history-is-whats-app-template-placeholder-function.json](whats-app-history-is-whats-app-template-placeholder-function.json), producer
`scripts/verify-whats-app-history-is-whats-app-template-placeholder.py`. The text ranges over every finite sequence of Unicode code points, of any length.
The functions of Data.Text the body uses are read as the text package defines them
on such a sequence, and characters are compared by code point.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| fixed-part | isWhatsAppTemplatePlaceholder(t) implies it does not end with "[template " |

Witnesses: accepted text; rejected text. Controls: other text accepted; second text
accepted. What callers do with the verdict and any normalization before the call are
outside this contract.

## Auth: module name — AUTH-AUTH-MODULE-NAME-FUNCTION-001

Contract [auth-module-name-function.json](auth-module-name-function.json), producer
`scripts/verify-auth-module-name.py`. The value ranges over the constructors of ModuleAccess, read from its declaration in
the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | moduleName(ModuleCRM) is "CRM" |
| value-2 | moduleName(ModuleScheduling) is "Scheduling" |
| value-3 | moduleName(ModulePackages) is "Packages" |
| value-4 | moduleName(ModuleInvoicing) is "Invoicing" |
| value-5 | moduleName(ModuleAdmin) is "Admin" |
| value-6 | moduleName(ModuleInternships) is "Internships" |
| value-7 | moduleName(ModuleOps) is "Ops" |
| value-8 | moduleName(ModuleCatalog) is "Catalog" |
| distinct-texts | different values have different texts |

Witnesses: module crm; module scheduling; module packages. Controls: changed value
1; changed value 2. What callers do with the result are outside this contract.

## Auth: module registry code — AUTH-AUTH-MODULE-REGISTRY-CODE-FUNCTION-001

Contract [auth-module-registry-code-function.json](auth-module-registry-code-function.json), producer
`scripts/verify-auth-module-registry-code.py`. The value ranges over the constructors of ModuleAccess, read from its declaration in
the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | moduleRegistryCode(ModuleCRM) is "crm" |
| value-2 | moduleRegistryCode(ModuleScheduling) is "scheduling" |
| value-3 | moduleRegistryCode(ModulePackages) is "packages" |
| value-4 | moduleRegistryCode(ModuleInvoicing) is "invoicing" |
| value-5 | moduleRegistryCode(ModuleAdmin) is "admin" |
| value-6 | moduleRegistryCode(ModuleInternships) is "internships" |
| value-7 | moduleRegistryCode(ModuleOps) is "ops" |
| value-8 | moduleRegistryCode(ModuleCatalog) is "catalog" |
| distinct-texts | different values have different texts |

Witnesses: module crm; module scheduling; module packages. Controls: changed value
1; changed value 2. What callers do with the result are outside this contract.

## Throttle: auth throttle scope text — AUTH-AUTH-THROTTLE-AUTH-THROTTLE-SCOPE-TEXT-FUNCTION-001

Contract [auth-throttle-auth-throttle-scope-text-function.json](auth-throttle-auth-throttle-scope-text-function.json), producer
`scripts/verify-auth-throttle-auth-throttle-scope-text.py`. The value ranges over the constructors of AuthThrottleScope, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | authThrottleScopeText(ThrottleLoginFailure) is "login-failure" |
| value-2 | authThrottleScopeText(ThrottleSignup) is "signup" |
| value-3 | authThrottleScopeText(ThrottlePasswordReset) is "password-reset" |
| distinct-texts | different values have different texts |

Witnesses: throttle login failure; throttle signup; throttle password reset.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## CheckoutStore: checkout environment text — PAY-COMMERCE-CHECKOUT-STORE-CHECKOUT-ENVIRONMENT-TEXT-FUNCTION-001

Contract [commerce-checkout-store-checkout-environment-text-function.json](commerce-checkout-store-checkout-environment-text-function.json), producer
`scripts/verify-commerce-checkout-store-checkout-environment-text.py`. The value ranges over the constructors of CheckoutEnvironment, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | checkoutEnvironmentText(CheckoutSandbox) is "sandbox" |
| value-2 | checkoutEnvironmentText(CheckoutProduction) is "production" |
| distinct-texts | different values have different texts |

Witnesses: checkout sandbox; checkout production. Controls: changed value 1; changed
value 2. What callers do with the result are outside this contract.

## CheckoutStore: payment attempt stage text — PAY-COMMERCE-CHECKOUT-STORE-PAYMENT-ATTEMPT-STAGE-TEXT-FUNCTION-001

Contract [commerce-checkout-store-payment-attempt-stage-text-function.json](commerce-checkout-store-payment-attempt-stage-text-function.json), producer
`scripts/verify-commerce-checkout-store-payment-attempt-stage-text.py`. The value ranges over the constructors of PaymentAttemptStage, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | paymentAttemptStageText(AttemptCreated) is "created" |
| value-2 | paymentAttemptStageText(AttemptRequiresCustomerAction) is "requires_customer_action" |
| value-3 | paymentAttemptStageText(AttemptProcessing) is "processing" |
| value-4 | paymentAttemptStageText(AttemptSucceeded) is "succeeded" |
| value-5 | paymentAttemptStageText(AttemptFailed) is "failed" |
| value-6 | paymentAttemptStageText(AttemptRequiresReview) is "requires_review" |
| distinct-texts | different values have different texts |

Witnesses: attempt created; attempt requires customer action; attempt processing.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## CheckoutStore: payment operation text — PAY-COMMERCE-CHECKOUT-STORE-PAYMENT-OPERATION-TEXT-FUNCTION-001

Contract [commerce-checkout-store-payment-operation-text-function.json](commerce-checkout-store-payment-operation-text-function.json), producer
`scripts/verify-commerce-checkout-store-payment-operation-text.py`. The value ranges over the constructors of PaymentOperation, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | paymentOperationText(OperationCreate) is "create" |
| value-2 | paymentOperationText(OperationAuthorize) is "authorize" |
| value-3 | paymentOperationText(OperationCapture) is "capture" |
| value-4 | paymentOperationText(OperationManualVerify) is "manual_verify" |
| distinct-texts | different values have different texts |

Witnesses: operation create; operation authorize; operation capture. Controls:
changed value 1; changed value 2. What callers do with the result are outside this
contract.

## CheckoutStore: payment provider text — PAY-COMMERCE-CHECKOUT-STORE-PAYMENT-PROVIDER-TEXT-FUNCTION-001

Contract [commerce-checkout-store-payment-provider-text-function.json](commerce-checkout-store-payment-provider-text-function.json), producer
`scripts/verify-commerce-checkout-store-payment-provider-text.py`. The value ranges over the constructors of PaymentProvider, read from its declaration
in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | paymentProviderText(ProviderDatafast) is "datafast" |
| value-2 | paymentProviderText(ProviderPayPal) is "paypal" |
| value-3 | paymentProviderText(ProviderPlaceToPay) is "placetopay" |
| value-4 | paymentProviderText(ProviderPayPhone) is "payphone" |
| value-5 | paymentProviderText(ProviderStripe) is "stripe" |
| value-6 | paymentProviderText(ProviderBankTransfer) is "bank_transfer" |
| value-7 | paymentProviderText(ProviderCash) is "cash" |
| value-8 | paymentProviderText(ProviderPos) is "pos" |
| value-9 | paymentProviderText(ProviderCardano) is "cardano" |
| distinct-texts | different values have different texts |

Witnesses: provider datafast; provider pay pal; provider place to pay. Controls:
changed value 1; changed value 2. What callers do with the result are outside this
contract.

## CourseCheckout: course enrollment state text — PAY-COMMERCE-COURSE-CHECKOUT-COURSE-ENROLLMENT-STATE-TEXT-FUNCTION-001

Contract [commerce-course-checkout-course-enrollment-state-text-function.json](commerce-course-checkout-course-enrollment-state-text-function.json), producer
`scripts/verify-commerce-course-checkout-course-enrollment-state-text.py`. The value ranges over the constructors of CourseEnrollmentState, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | courseEnrollmentStateText(EnrollmentSeatHeld) is "seat_held" |
| value-2 | courseEnrollmentStateText(EnrollmentEnrolled) is "enrolled" |
| value-3 | courseEnrollmentStateText(EnrollmentWaitlisted) is "waitlisted" |
| value-4 | courseEnrollmentStateText(EnrollmentTransferRequested) is "transfer_requested" |
| value-5 | courseEnrollmentStateText(EnrollmentTransferred) is "transferred" |
| value-6 | courseEnrollmentStateText(EnrollmentCancelled) is "cancelled" |
| value-7 | courseEnrollmentStateText(EnrollmentCompleted) is "completed" |
| value-8 | courseEnrollmentStateText(EnrollmentExpired) is "expired" |
| distinct-texts | different values have different texts |

Witnesses: enrollment seat held; enrollment enrolled; enrollment waitlisted.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## DomoQuotes: domo quote state text — PAY-COMMERCE-DOMO-QUOTES-DOMO-QUOTE-STATE-TEXT-FUNCTION-001

Contract [commerce-domo-quotes-domo-quote-state-text-function.json](commerce-domo-quotes-domo-quote-state-text-function.json), producer
`scripts/verify-commerce-domo-quotes-domo-quote-state-text.py`. The value ranges over the constructors of DomoQuoteState, read from its declaration
in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | domoQuoteStateText(DomoDraft) is "draft" |
| value-2 | domoQuoteStateText(DomoSent) is "sent" |
| value-3 | domoQuoteStateText(DomoViewed) is "viewed" |
| value-4 | domoQuoteStateText(DomoAccepted) is "accepted" |
| value-5 | domoQuoteStateText(DomoDepositDue) is "deposit_due" |
| value-6 | domoQuoteStateText(DomoDepositPaid) is "deposit_paid" |
| value-7 | domoQuoteStateText(DomoInProgress) is "in_progress" |
| value-8 | domoQuoteStateText(DomoBalanceDue) is "balance_due" |
| value-9 | domoQuoteStateText(DomoCompleted) is "completed" |
| value-10 | domoQuoteStateText(DomoCancelled) is "cancelled" |
| value-11 | domoQuoteStateText(DomoExpired) is "expired" |
| distinct-texts | different values have different texts |

Witnesses: domo draft; domo sent; domo viewed. Controls: changed value 1; changed
value 2. What callers do with the result are outside this contract.

## EventTickets: ticket fulfillment state text — EVT-COMMERCE-EVENT-TICKETS-TICKET-FULFILLMENT-STATE-TEXT-FUNCTION-001

Contract [commerce-event-tickets-ticket-fulfillment-state-text-function.json](commerce-event-tickets-ticket-fulfillment-state-text-function.json), producer
`scripts/verify-commerce-event-tickets-ticket-fulfillment-state-text.py`. The value ranges over the constructors of TicketFulfillmentState, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | ticketFulfillmentStateText(TicketSeatHeld) is "seat_held" |
| value-2 | ticketFulfillmentStateText(TicketIssued) is "issued" |
| value-3 | ticketFulfillmentStateText(TicketTransferRequested) is "transfer_requested" |
| value-4 | ticketFulfillmentStateText(TicketTransferred) is "transferred" |
| value-5 | ticketFulfillmentStateText(TicketCheckedIn) is "checked_in" |
| value-6 | ticketFulfillmentStateText(TicketCancelled) is "cancelled" |
| value-7 | ticketFulfillmentStateText(TicketRefunded) is "refunded" |
| value-8 | ticketFulfillmentStateText(TicketExpired) is "expired" |
| distinct-texts | different values have different texts |

Witnesses: ticket seat held; ticket issued; ticket transfer requested. Controls:
changed value 1; changed value 2. What callers do with the result are outside this
contract.

## MarketplaceOperations: marketplace customer request kind text — MKT-COMMERCE-MARKETPLACE-OPERATIONS-MARKETPLACE-CUSTOMER-REQUEST-KIND-TEXT-FUNCTION-001

Contract [commerce-marketplace-operations-marketplace-customer-request-kind-text-function.json](commerce-marketplace-operations-marketplace-customer-request-kind-text-function.json), producer
`scripts/verify-commerce-marketplace-operations-marketplace-customer-request-kind-text.py`. The value ranges over the constructors of MarketplaceCustomerRequestKind, read from
its declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | marketplaceCustomerRequestKindText(SaleCancellationRequest) is "sale_cancellation" |
| value-2 | marketplaceCustomerRequestKindText(SaleReturnRequest) is "sale_return" |
| value-3 | marketplaceCustomerRequestKindText(RentalCancellationRequest) is "rental_cancellation" |
| value-4 | marketplaceCustomerRequestKindText(RentalExtensionRequest) is "rental_extension" |
| value-5 | marketplaceCustomerRequestKindText(RentalDisputeRequest) is "rental_dispute" |
| distinct-texts | different values have different texts |

Witnesses: sale cancellation request; sale return request; rental cancellation
request. Controls: changed value 1; changed value 2. What callers do with the result
are outside this contract.

## MarketplaceOperations: marketplace customer request status text — MKT-COMMERCE-MARKETPLACE-OPERATIONS-MARKETPLACE-CUSTOMER-REQUEST-STATUS-TEXT-FUNCTION-001

Contract [commerce-marketplace-operations-marketplace-customer-request-status-text-function.json](commerce-marketplace-operations-marketplace-customer-request-status-text-function.json), producer
`scripts/verify-commerce-marketplace-operations-marketplace-customer-request-status-text.py`. The value ranges over the constructors of MarketplaceCustomerRequestStatus, read
from its declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | marketplaceCustomerRequestStatusText(CustomerRequestSubmitted) is "submitted" |
| value-2 | marketplaceCustomerRequestStatusText(CustomerRequestNeedsQuote) is "needs_quote" |
| value-3 | marketplaceCustomerRequestStatusText(CustomerRequestApproved) is "approved" |
| value-4 | marketplaceCustomerRequestStatusText(CustomerRequestRejected) is "rejected" |
| distinct-texts | different values have different texts |

Witnesses: customer request submitted; customer request needs quote; customer
request approved. Controls: changed value 1; changed value 2. What callers do with
the result are outside this contract.

## MarketplaceOperations: marketplace deposit settlement method text — MKT-COMMERCE-MARKETPLACE-OPERATIONS-MARKETPLACE-DEPOSIT-SETTLEMENT-METHOD-TEXT-FUNCTION-001

Contract [commerce-marketplace-operations-marketplace-deposit-settlement-method-text-function.json](commerce-marketplace-operations-marketplace-deposit-settlement-method-text-function.json), producer
`scripts/verify-commerce-marketplace-operations-marketplace-deposit-settlement-method-text.py`. The value ranges over the constructors of MarketplaceDepositSettlementMethod, read
from its declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | marketplaceDepositSettlementMethodText(DepositBankTransfer) is "bank_transfer" |
| value-2 | marketplaceDepositSettlementMethodText(DepositCash) is "cash" |
| value-3 | marketplaceDepositSettlementMethodText(DepositPos) is "pos" |
| value-4 | marketplaceDepositSettlementMethodText(DepositForfeiture) is "forfeiture" |
| distinct-texts | different values have different texts |

Witnesses: deposit bank transfer; deposit cash; deposit pos. Controls: changed value
1; changed value 2. What callers do with the result are outside this contract.

## MarketplaceRentals: marketplace deposit state text — MKT-COMMERCE-MARKETPLACE-RENTALS-MARKETPLACE-DEPOSIT-STATE-TEXT-FUNCTION-001

Contract [commerce-marketplace-rentals-marketplace-deposit-state-text-function.json](commerce-marketplace-rentals-marketplace-deposit-state-text-function.json), producer
`scripts/verify-commerce-marketplace-rentals-marketplace-deposit-state-text.py`. The value ranges over the constructors of MarketplaceDepositState, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | marketplaceDepositStateText(DepositAwaitingPayment) is "awaiting_payment" |
| value-2 | marketplaceDepositStateText(DepositCollected) is "collected" |
| value-3 | marketplaceDepositStateText(DepositInspectionPending) is "inspection_pending" |
| value-4 | marketplaceDepositStateText(DepositDeductionProposed) is "deduction_proposed" |
| value-5 | marketplaceDepositStateText(DepositRefundDue) is "refund_due" |
| value-6 | marketplaceDepositStateText(DepositPartialRefundDue) is "partial_refund_due" |
| value-7 | marketplaceDepositStateText(DepositRefunded) is "refunded" |
| value-8 | marketplaceDepositStateText(DepositPartiallyRefunded) is "partially_refunded" |
| value-9 | marketplaceDepositStateText(DepositForfeited) is "forfeited" |
| value-10 | marketplaceDepositStateText(DepositDisputed) is "disputed" |
| distinct-texts | different values have different texts |

Witnesses: deposit awaiting payment; deposit collected; deposit inspection pending.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## MarketplaceRentals: marketplace rental state text — MKT-COMMERCE-MARKETPLACE-RENTALS-MARKETPLACE-RENTAL-STATE-TEXT-FUNCTION-001

Contract [commerce-marketplace-rentals-marketplace-rental-state-text-function.json](commerce-marketplace-rentals-marketplace-rental-state-text-function.json), producer
`scripts/verify-commerce-marketplace-rentals-marketplace-rental-state-text.py`. The value ranges over the constructors of MarketplaceRentalState, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | marketplaceRentalStateText(RentalOnHold) is "on_hold" |
| value-2 | marketplaceRentalStateText(RentalConfirmed) is "confirmed" |
| value-3 | marketplaceRentalStateText(RentalReadyForHandoff) is "ready_for_handoff" |
| value-4 | marketplaceRentalStateText(RentalCheckedOut) is "checked_out" |
| value-5 | marketplaceRentalStateText(RentalReturnDue) is "return_due" |
| value-6 | marketplaceRentalStateText(RentalReturnedPendingInspection) is "returned_pending_inspection" |
| value-7 | marketplaceRentalStateText(RentalDamageReview) is "damage_review" |
| value-8 | marketplaceRentalStateText(RentalDepositRefundDue) is "deposit_refund_due" |
| value-9 | marketplaceRentalStateText(RentalClosed) is "closed" |
| value-10 | marketplaceRentalStateText(RentalCancellationRequested) is "cancellation_requested" |
| value-11 | marketplaceRentalStateText(RentalCancelled) is "cancelled" |
| value-12 | marketplaceRentalStateText(RentalNoShow) is "no_show" |
| value-13 | marketplaceRentalStateText(RentalLost) is "lost" |
| value-14 | marketplaceRentalStateText(RentalDisputed) is "disputed" |
| value-15 | marketplaceRentalStateText(RentalExpired) is "expired" |
| distinct-texts | different values have different texts |

Witnesses: rental on hold; rental confirmed; rental ready for handoff. Controls:
changed value 1; changed value 2. What callers do with the result are outside this
contract.

## MarketplaceSales: marketplace fulfillment method text — MKT-COMMERCE-MARKETPLACE-SALES-MARKETPLACE-FULFILLMENT-METHOD-TEXT-FUNCTION-001

Contract [commerce-marketplace-sales-marketplace-fulfillment-method-text-function.json](commerce-marketplace-sales-marketplace-fulfillment-method-text-function.json), producer
`scripts/verify-commerce-marketplace-sales-marketplace-fulfillment-method-text.py`. The value ranges over the constructors of MarketplaceFulfillmentMethod, read from
its declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | marketplaceFulfillmentMethodText(MarketplacePickup) is "pickup" |
| value-2 | marketplaceFulfillmentMethodText(MarketplaceLocalDelivery) is "local_delivery" |
| value-3 | marketplaceFulfillmentMethodText(MarketplaceShipping) is "shipping" |
| distinct-texts | different values have different texts |

Witnesses: marketplace pickup; marketplace local delivery; marketplace shipping.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## MarketplaceSales: marketplace fulfillment state text — MKT-COMMERCE-MARKETPLACE-SALES-MARKETPLACE-FULFILLMENT-STATE-TEXT-FUNCTION-001

Contract [commerce-marketplace-sales-marketplace-fulfillment-state-text-function.json](commerce-marketplace-sales-marketplace-fulfillment-state-text-function.json), producer
`scripts/verify-commerce-marketplace-sales-marketplace-fulfillment-state-text.py`. The value ranges over the constructors of MarketplaceFulfillmentState, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | marketplaceFulfillmentStateText(MarketplaceOnHold) is "on_hold" |
| value-2 | marketplaceFulfillmentStateText(MarketplaceReadyToFulfill) is "ready_to_fulfill" |
| value-3 | marketplaceFulfillmentStateText(MarketplacePicking) is "picking" |
| value-4 | marketplaceFulfillmentStateText(MarketplaceReadyForPickup) is "ready_for_pickup" |
| value-5 | marketplaceFulfillmentStateText(MarketplaceShipped) is "shipped" |
| value-6 | marketplaceFulfillmentStateText(MarketplaceDelivered) is "delivered" |
| value-7 | marketplaceFulfillmentStateText(MarketplaceCancellationRequested) is "cancellation_requested" |
| value-8 | marketplaceFulfillmentStateText(MarketplaceCancelled) is "cancelled" |
| value-9 | marketplaceFulfillmentStateText(MarketplaceReturnRequested) is "return_requested" |
| value-10 | marketplaceFulfillmentStateText(MarketplaceReturnAuthorized) is "return_authorized" |
| value-11 | marketplaceFulfillmentStateText(MarketplaceReturnInTransit) is "return_in_transit" |
| value-12 | marketplaceFulfillmentStateText(MarketplaceReturned) is "returned" |
| value-13 | marketplaceFulfillmentStateText(MarketplaceClosed) is "closed" |
| value-14 | marketplaceFulfillmentStateText(MarketplaceExpired) is "expired" |
| distinct-texts | different values have different texts |

Witnesses: marketplace on hold; marketplace ready to fulfill; marketplace picking.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## MerchProcessorFee: processor fee source text — MKT-COMMERCE-MERCH-PROCESSOR-FEE-PROCESSOR-FEE-SOURCE-TEXT-FUNCTION-001

Contract [commerce-merch-processor-fee-processor-fee-source-text-function.json](commerce-merch-processor-fee-processor-fee-source-text-function.json), producer
`scripts/verify-commerce-merch-processor-fee-processor-fee-source-text.py`. The value ranges over the constructors of ProcessorFeeSource, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | processorFeeSourceText(FeeProviderReported) is "provider_reported" |
| value-2 | processorFeeSourceText(FeeStaffRecorded) is "staff_recorded" |
| value-3 | processorFeeSourceText(FeeNone) is "no_fee" |
| distinct-texts | different values have different texts |

Witnesses: fee provider reported; fee staff recorded; fee none. Controls: changed
value 1; changed value 2. What callers do with the result are outside this contract.

## MerchProcessorFee: staff fee refusal message — MKT-COMMERCE-MERCH-PROCESSOR-FEE-STAFF-FEE-REFUSAL-MESSAGE-FUNCTION-001

Contract [commerce-merch-processor-fee-staff-fee-refusal-message-function.json](commerce-merch-processor-fee-staff-fee-refusal-message-function.json), producer
`scripts/verify-commerce-merch-processor-fee-staff-fee-refusal-message.py`. The value ranges over the constructors of StaffFeeRefusal, read from its declaration
in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | staffFeeRefusalMessage(StaffFeeOrderMissing) is "Store order not found" |
| value-2 | staffFeeRefusalMessage(StaffFeeNotPaid) is "A processor cost is recorded only for a paid order" |
| value-3 | staffFeeRefusalMessage(StaffFeeProviderReported) is "The processor cost of this order was reported by its payment method and is not edited by hand" |
| value-4 | staffFeeRefusalMessage(StaffFeeInSettlement) is "This order is already in a settlement; its processor cost can no longer change" |
| value-5 | staffFeeRefusalMessage(StaffFeeAboveNet) is "The processor cost exceeds what the seller is owed for this order" |
| distinct-texts | different values have different texts |

Witnesses: staff fee order missing; staff fee not paid; staff fee provider reported.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## MerchRefundExecution: execution state text — MKT-COMMERCE-MERCH-REFUND-EXECUTION-EXECUTION-STATE-TEXT-FUNCTION-001

Contract [commerce-merch-refund-execution-execution-state-text-function.json](commerce-merch-refund-execution-execution-state-text-function.json), producer
`scripts/verify-commerce-merch-refund-execution-execution-state-text.py`. The value ranges over the constructors of ExecutionState, read from its declaration
in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | executionStateText(Executing) is "executing" |
| value-2 | executionStateText(AwaitingReadback) is "awaiting_readback" |
| value-3 | executionStateText(OutcomeUnknown) is "outcome_unknown" |
| value-4 | executionStateText(Succeeded) is "succeeded" |
| distinct-texts | different values have different texts |

Witnesses: executing; awaiting readback; outcome unknown. Controls: changed value 1;
changed value 2. What callers do with the result are outside this contract.

## MerchRefundExecution: refund rail text — MKT-COMMERCE-MERCH-REFUND-EXECUTION-REFUND-RAIL-TEXT-FUNCTION-001

Contract [commerce-merch-refund-execution-refund-rail-text-function.json](commerce-merch-refund-execution-refund-rail-text-function.json), producer
`scripts/verify-commerce-merch-refund-execution-refund-rail-text.py`. The value ranges over the constructors of RefundRail, read from its declaration in
the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | refundRailText(RailPayPal) is "paypal" |
| value-2 | refundRailText(RailManual) is "manual" |
| distinct-texts | different values have different texts |

Witnesses: rail pay pal; rail manual. Controls: changed value 1; changed value 2.
What callers do with the result are outside this contract.

## PaymentIntentStore: capture method text — PAY-COMMERCE-PAYMENT-INTENT-STORE-CAPTURE-METHOD-TEXT-FUNCTION-001

Contract [commerce-payment-intent-store-capture-method-text-function.json](commerce-payment-intent-store-capture-method-text-function.json), producer
`scripts/verify-commerce-payment-intent-store-capture-method-text.py`. The value ranges over the constructors of CaptureMethod, read from its declaration
in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | captureMethodText(CaptureAutomatic) is "automatic" |
| value-2 | captureMethodText(CaptureManual) is "manual" |
| distinct-texts | different values have different texts |

Witnesses: capture automatic; capture manual. Controls: changed value 1; changed
value 2. What callers do with the result are outside this contract.

## ProviderCapabilities: payment capability text — MKT-COMMERCE-PROVIDER-CAPABILITIES-PAYMENT-CAPABILITY-TEXT-FUNCTION-001

Contract [commerce-provider-capabilities-payment-capability-text-function.json](commerce-provider-capabilities-payment-capability-text-function.json), producer
`scripts/verify-commerce-provider-capabilities-payment-capability-text.py`. The value ranges over the constructors of PaymentCapability, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | paymentCapabilityText(CapabilityOneTime) is "one_time" |
| value-2 | paymentCapabilityText(CapabilityRecurring) is "recurring" |
| value-3 | paymentCapabilityText(CapabilityTokenization) is "tokenization" |
| value-4 | paymentCapabilityText(CapabilityThreeDS) is "three_ds" |
| value-5 | paymentCapabilityText(CapabilityInstallments) is "installments" |
| value-6 | paymentCapabilityText(CapabilityAuthorize) is "authorize" |
| value-7 | paymentCapabilityText(CapabilityCapture) is "capture" |
| value-8 | paymentCapabilityText(CapabilityVoid) is "void" |
| value-9 | paymentCapabilityText(CapabilityFullRefund) is "full_refund" |
| value-10 | paymentCapabilityText(CapabilityPartialRefund) is "partial_refund" |
| value-11 | paymentCapabilityText(CapabilityDisputes) is "disputes" |
| value-12 | paymentCapabilityText(CapabilityChargebacks) is "chargebacks" |
| value-13 | paymentCapabilityText(CapabilityPaymentLink) is "payment_link" |
| value-14 | paymentCapabilityText(CapabilitySignedWebhook) is "signed_webhook" |
| value-15 | paymentCapabilityText(CapabilityServerVerification) is "server_verification" |
| value-16 | paymentCapabilityText(CapabilityConnectedAccounts) is "connected_accounts" |
| value-17 | paymentCapabilityText(CapabilitySplitSettlement) is "split_settlement" |
| value-18 | paymentCapabilityText(CapabilitySellerPayouts) is "seller_payouts" |
| distinct-texts | different values have different texts |

Witnesses: capability one time; capability recurring; capability tokenization.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## ProviderCapabilities: payment method text — MKT-COMMERCE-PROVIDER-CAPABILITIES-PAYMENT-METHOD-TEXT-FUNCTION-001

Contract [commerce-provider-capabilities-payment-method-text-function.json](commerce-provider-capabilities-payment-method-text-function.json), producer
`scripts/verify-commerce-provider-capabilities-payment-method-text.py`. The value ranges over the constructors of PaymentMethod, read from its declaration
in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | paymentMethodText(MethodCard) is "card" |
| value-2 | paymentMethodText(MethodPayPalWallet) is "paypal_wallet" |
| value-3 | paymentMethodText(MethodBankRedirect) is "bank_redirect" |
| value-4 | paymentMethodText(MethodDeunaQr) is "deuna_qr" |
| value-5 | paymentMethodText(MethodPayPhoneWallet) is "payphone_wallet" |
| value-6 | paymentMethodText(MethodPaymentLink) is "payment_link" |
| value-7 | paymentMethodText(MethodManualBankTransfer) is "manual_bank_transfer" |
| distinct-texts | different values have different texts |

Witnesses: method card; method pay pal wallet; method bank redirect. Controls:
changed value 1; changed value 2. What callers do with the result are outside this
contract.

## ProviderCapabilities: product flow text — MKT-COMMERCE-PROVIDER-CAPABILITIES-PRODUCT-FLOW-TEXT-FUNCTION-001

Contract [commerce-provider-capabilities-product-flow-text-function.json](commerce-provider-capabilities-product-flow-text-function.json), producer
`scripts/verify-commerce-provider-capabilities-product-flow-text.py`. The value ranges over the constructors of ProductFlow, read from its declaration in
the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | productFlowText(FlowMerchandise) is "merchandise" |
| value-2 | productFlowText(FlowBooking) is "booking" |
| value-3 | productFlowText(FlowProfessionalService) is "professional_service" |
| value-4 | productFlowText(FlowCourse) is "course" |
| value-5 | productFlowText(FlowEventTicket) is "event_ticket" |
| value-6 | productFlowText(FlowDigitalProduct) is "digital_product" |
| value-7 | productFlowText(FlowSubscription) is "subscription" |
| value-8 | productFlowText(FlowMarketplace) is "marketplace" |
| distinct-texts | different values have different texts |

Witnesses: flow merchandise; flow booking; flow professional service. Controls:
changed value 1; changed value 2. What callers do with the result are outside this
contract.

## ProviderExecutionStore: merch rail provider — PAY-COMMERCE-PROVIDER-EXECUTION-STORE-MERCH-RAIL-PROVIDER-FUNCTION-001

Contract [commerce-provider-execution-store-merch-rail-provider-function.json](commerce-provider-execution-store-merch-rail-provider-function.json), producer
`scripts/verify-commerce-provider-execution-store-merch-rail-provider.py`. The value ranges over the constructors of MerchRail, read from its declaration in
the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | merchRailProvider(MerchRailHosted) is "" |
| value-2 | merchRailProvider(MerchRailBankTransfer) is "bank_transfer" |
| value-3 | merchRailProvider(MerchRailPayPal \| MerchRailPayPalCapture) is "paypal" |
| value-4 | merchRailProvider(MerchRailDatafast) is "datafast" |

Witnesses: merch rail hosted; merch rail bank transfer; merch rail pay pal.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## ProviderExecutionStore: merch rail switch — PAY-COMMERCE-PROVIDER-EXECUTION-STORE-MERCH-RAIL-SWITCH-FUNCTION-001

Contract [commerce-provider-execution-store-merch-rail-switch-function.json](commerce-provider-execution-store-merch-rail-switch-function.json), producer
`scripts/verify-commerce-provider-execution-store-merch-rail-switch.py`. The value ranges over the constructors of MerchRail, read from its declaration in
the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | merchRailSwitch(MerchRailHosted) is "merch.checkout.hosted" |
| value-2 | merchRailSwitch(MerchRailBankTransfer) is "merch.checkout.manual" |
| value-3 | merchRailSwitch(MerchRailPayPal \| MerchRailPayPalCapture) is "merch.checkout.paypal" |
| value-4 | merchRailSwitch(MerchRailDatafast) is "merch.checkout.datafast" |

Witnesses: merch rail hosted; merch rail bank transfer; merch rail pay pal.
Controls: changed value 1; changed value 2. What callers do with the result are
outside this contract.

## ServiceBookings: service booking state text — BOOK-COMMERCE-SERVICE-BOOKINGS-SERVICE-BOOKING-STATE-TEXT-FUNCTION-001

Contract [commerce-service-bookings-service-booking-state-text-function.json](commerce-service-bookings-service-booking-state-text-function.json), producer
`scripts/verify-commerce-service-bookings-service-booking-state-text.py`. The value ranges over the constructors of ServiceBookingState, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | serviceBookingStateText(BookingOnHold) is "on_hold" |
| value-2 | serviceBookingStateText(BookingConfirmed) is "confirmed" |
| value-3 | serviceBookingStateText(BookingScheduled) is "scheduled" |
| value-4 | serviceBookingStateText(BookingInProgress) is "in_progress" |
| value-5 | serviceBookingStateText(BookingBalanceDue) is "balance_due" |
| value-6 | serviceBookingStateText(BookingCompleted) is "completed" |
| value-7 | serviceBookingStateText(BookingRescheduleRequested) is "reschedule_requested" |
| value-8 | serviceBookingStateText(BookingCancellationRequested) is "cancellation_requested" |
| value-9 | serviceBookingStateText(BookingCancelled) is "cancelled" |
| value-10 | serviceBookingStateText(BookingNoShow) is "no_show" |
| value-11 | serviceBookingStateText(BookingOvertimeReview) is "overtime_review" |
| value-12 | serviceBookingStateText(BookingDisputed) is "disputed" |
| value-13 | serviceBookingStateText(BookingExpired) is "expired" |
| distinct-texts | different values have different texts |

Witnesses: booking on hold; booking confirmed; booking scheduled. Controls: changed
value 1; changed value 2. What callers do with the result are outside this contract.

## ArtistRecommendations: recommendation reason code — COMMUNITY-FANS-ARTIST-RECOMMENDATIONS-RECOMMENDATION-REASON-CODE-FUNCTION-001

Contract [fans-artist-recommendations-recommendation-reason-code-function.json](fans-artist-recommendations-recommendation-reason-code-function.json), producer
`scripts/verify-fans-artist-recommendations-recommendation-reason-code.py`. The value ranges over the constructors of RecommendationReason, read from its
declaration in the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | recommendationReasonCode(SimilarFans) is "similar_fans" |
| value-2 | recommendationReasonCode(Popular) is "popular" |
| distinct-texts | different values have different texts |

Witnesses: similar fans; popular. Controls: changed value 1; changed value 2. What
callers do with the result are outside this contract.

## ServerExtra: meta channel label — PRIV-SERVER-EXTRA-META-CHANNEL-LABEL-FUNCTION-001

Contract [server-extra-meta-channel-label-function.json](server-extra-meta-channel-label-function.json), producer
`scripts/verify-server-extra-meta-channel-label.py`. The value ranges over the constructors of MetaChannel, read from its declaration in
the same module.

| Obligation | Formula (negation must be UNSAT) |
|---|---|
| value-1 | metaChannelLabel(MetaInstagram) is "instagram" |
| value-2 | metaChannelLabel(MetaFacebook) is "facebook" |
| distinct-texts | different values have different texts |

Witnesses: meta instagram; meta facebook. Controls: changed value 1; changed value
2. What callers do with the result are outside this contract.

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
by CVC5 on every input, with Ethos-checked certificates for sixteen obligations of the first three suites; the 1172 obligations of the newer suites have no independent certificate yet), Python, GHC and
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

`report.md` lists the 395 requirements as PROVEN with `Both PROVEN`; `report.json`
carries each one's `functionContract` (boundary, discharging obligations,
assumptions, limitations). The tests remove or alter a declaration, widen a
boundary, drop one obligation, fail a replay and refute an obligation, and require
that none of those leaves a requirement PROVEN.
