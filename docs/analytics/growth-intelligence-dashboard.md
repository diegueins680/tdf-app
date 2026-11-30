# Growth Intelligence dashboard (operator-supplied aggregate)

Depends on the mature cohort schema v2 from PR #869. An authorized read-only
operator generates the summary with the documented weekly metrics command.
An admin opens Configuración → Actividad and imports the resulting JSON.
The browser bounds and validates the document, checks count/rate consistency
and cohort windows, and displays only aggregate fields. No upload, local
storage, raw identity records, inferred retention, or fabricated values.
The panel clears on account change/removal and supports explicit clearing.
The supplied aggregate is not authenticated by the browser; its provenance
remains the authorized operator's responsibility. Automatic live backend
collection, PostHog reconciliation, production-role grants and mobile dashboard
remain future work; this is deliberately a private read-only pilot surface.
