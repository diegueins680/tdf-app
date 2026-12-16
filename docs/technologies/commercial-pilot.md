# TDF Technologies — commercial validation pilot

Status: brand and international market approved by owner on 2026-11-30; page text and indicative prices approved on 2026-12-16. Owner leads sales meetings. Merge/deploy authorized only after successful testing and review. No client information belongs in this public repository.

## Offer and scope

Start with fixed-scope automation, business management systems, and custom platform projects. Proposed ranges are indicative (USD 750–2,000; USD 3,500–8,000; USD 10,000+). Confirm tax treatment, engineering capacity, scope, support and pricing before making binding offers. A separate paid discovery engagement can be quoted individually. No automated checkout or contract is enabled.

## Intake and CRM operations

The public /tecnologia page prepares a consultation email in the visitor's mail client, with explicit disclosure that nothing has been submitted or booked. The visitor must send the email. Confirm that the public inbox is monitored and that a named sales owner responds before promoting the page.

Staff should check for existing contacts by email/phone in /crm/contactos before creating or updating a contact. The protected /crm/tecnologia view reuses /crm/leads with exact stage/source-prefix filtering and fixed TDF Technologies source on creation. Existing contacts must be reviewed and updated manually without losing unrelated notes; this view is not a separate permission boundary. Preserve the stage/source prefix when editing. The generic CRM remains unchanged in behavior. Use the source TDF Technologies. Store only necessary information in authorized CRM records, not public GitHub or analytics. Do not treat a consultation as marketing consent. Do not overwrite unrelated contact notes. Track the following pilot stages using the current lead notes field:

- Nuevo: inquiry received, owner and next action assigned.
- Contactado: two-way contact established or outreach recorded.
- En progreso: discovery, scoped proposal, or negotiation; record substage, next action and target date.
- Ganado: signed scope and commercially agreed terms; separately record verified deposit, not inferred from signature.
- Perdido: closed without sale, reason recorded.

Use one contact per person. Multiple opportunities for one customer require a future dedicated opportunity entity; avoid ambiguous or duplicate contact rows. Keep private business details in the authorized CRM. No bulk outreach without checking contact permissions.

## Reuse audit: initial code inspection, not readiness certification

| Module | Observed source | Pilot use / release gate |
|---|---|---|
| Public web routes | tdf-hq-ui/src/routes/publicRoutes.tsx | Existing lazy routes and public shell; new isolated route, verify direct loads and alias |
| Commerce discovery | tdf-hq-ui/src/pages/CommerceHubPage.tsx | Existing request status; no checkout claim |
| CRM | tdf-hq-ui/src/pages/LeadsPage.tsx | Manual intake; current status/source are notes, not dedicated opportunity fields |
| Contact creation | tdf-hq-ui/src/hooks/useContactCreation.ts | Reuse staff-only path; do not expose it anonymously |
| Education | tdf-hq/src/TDF/Trials/API.hs | Course-specific public requests; do not use for unrelated consultations |
| Payments, reservations, contracts, media, identity | existing TDF modules | Candidates only; require module-specific verification, permissions, recovery and independent deployment tests |

For external customers, require data isolation, authorization and tenant-bound tests, documented hosting and recovery, payment reconciliation, dependency/security review, IP/license review (this repository is public), operational ownership and human review. Do not imply existing code is a certified multi-tenant product.

## First 30 days

Target 50 qualified organizations (20 event venues/hospitality, 15 academies, 10 agencies, 5 other established businesses). Start with existing relationships; use public business contact channels only where appropriate. Record source and specific pain evidence; do not invent prospects or contact data.

Targets, not forecasts: 10 discovery calls, 3 proposals, 1 paid pilot. Track contacts, qualified opportunities, meetings, proposals, contracts and verified cash separately. Measure baseline operational effort and compare after delivery. No fabricated savings or case study metrics.

Suggested discovery agenda: current tools, repetitive tasks, frequency, business impact, budget, decision maker, permissions/data sensitivity, integration dependencies, acceptance criteria and next action.

## Follow-up engineering backlog

1. Dedicated authenticated opportunity records (owner, stage, next action, value, company/contact, consent basis, history).
2. Public consultation API only after anti-abuse, idempotency, identity-safe deduplication, private storage and explicit consent/retention policy are reviewed.
3. Analytics for CTA and accepted submissions separately, with no PII; no fake conversion events.
4. Consultation calendar with verified staff availability and no implicit reservation.
5. Commercial module inventory with test evidence and deployment gates; productize only after paid validation.

## Review before release

Run frontend typecheck, lint and focused tests; verify both languages, navigation, mobile layout, mail client handoff, real mailbox ownership and manual CRM intake. No production changes or real messages were made by the patch author. Publishing requires review of provisional brand, indicative prices, and sales ownership.

## International selling

Start with Ecuador direct clients, Spain and Miami creative-agency partners, and Colombia regional agency partners. Owner handles discovery, scope and approval. Research organization-level contacts from official websites; an observed workflow is a sales hypothesis, not evidence of pain, budget or consent. Keep prospect details in private working files or authorized CRM, not in this repository. No automated cold outreach, no invented references or ROI, and no promises of delivery before capacity and scope review. For international contracts clarify currency, taxes, IP, data processing, acceptance, support hours, security and third-party costs.
