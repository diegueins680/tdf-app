# Musical neighborhoods

In the web social workspace, open **Red 3D**. On mobile, open **Social → Explorar mi red musical en 3D**. Both clients use TDF’s authenticated Social V2 service and its existing enablement controls. A newcomer can explore immediately or edit their discovery profile. Enter several styles and roles separated by commas, such as “dub, jazz” or “batería, producción”. Discoverability and publishing connections are separate choices.

An artist can appear because the listener selected dub, follows nobody, and the artist plays dub. A drummer who offers batería and seeks producción can find a producer who offers producción. The producer sees the drummer independently if the drummer matches what the producer wants. Re-centering changes the source of the displayed follow arrows. All fit explanations and distances continue to use the signed-in viewer’s preferences. A dashed line is a suggestion. Selecting it never creates a follow.

## Scientific basis and predictions

| Mechanism and evidence | Product interpretation and limit | Testable prediction |
| --- | --- | --- |
| Eriksson and colleagues identified newly generated neurons in the adult human dentate gyrus. [Primary study](https://pubmed.ncbi.nlm.nih.gov/9809557/) | Signing up adds a node that can acquire connections. Account creation has no biological maturation period. | People with zero follows who declare a style will return to recommended artists more often than comparable users shown the exploratory ordering. |
| Intracranial recordings and fMRI revealed auditory populations with different selectivity, including a response selective for song. [Norman-Haignere et al.](https://pubmed.ncbi.nlm.nih.gov/35196507/) | Artist discovery and collaboration can use different decision rules. The study describes auditory perception and gives no evidence for a specific social ranking formula. | Separate modes will improve repeat listening and accepted collaboration invitations respectively, compared with a single generic ranking. |
| Bi and Poo found that the order and timing of spikes affected both the direction and magnitude of synaptic change in cultured neurons. [Primary study](https://pubmed.ncbi.nlm.nih.gov/9852584/) | With explicit listening consent, saves and repeated plays provide evidence of taste. A play count cannot establish a listener’s intent. No neuronal timing constant is used. | Compare adding listening evidence with declared genres alone, using subsequent return listening to a newly discovered artist. |
| Dudek and Bear observed input-specific long-term depression after particular patterns of stimulation. [Primary study](https://pubmed.ncbi.nlm.nih.gov/1350090/) | A quiet year can mean a project ended, a tour intervened, or two people kept working offline. This evidence supplies no social decay rate. Explicit follows persist. | Once verified collaborations and exposure timestamps are available, compare persistent, recency-weighted and repeat-collaboration features on future accepted invitations and confirmed projects separately. |

## Serving and privacy

The migration adds preferences and optional per-mode coefficients. The social service checks the current bearer session, database enablement, identity archive, bidirectional social and directory blocks, discoverability, and viewer mute/dismiss state. Sharing another account’s outgoing follows requires both endpoints to publish connections. Only visible edges enter traversal and mutual counts. A private viewer can see their own outgoing follows to eligible accounts. Revocation affects the next authoritative read. The clients remove inactive graph queries from memory.

At the root the service returns up to ten outgoing follows and ten suggestions. Re-centering loads up to ten eligible outgoing follows. Suggestions use a daily tie order to give different profiles exposure. Public artist profiles qualify for artist discovery. An offered role qualifies a collaborator. Style tags and canonical fan/artist genre memberships contribute to fit. The viewer can opt into using saved recordings and repeated plays from their own history. The service resolves them through published releases, visible artists, and their genres. Switching personalization off removes fit, listening and mutual evidence. The fallback has no requirement for existing follows.

Fit has first priority. A requested collaborator role match adds three points. Declared or canonical genre overlap and listening evidence together contribute up to two. Mutuals break ties in the baseline. Conditional on the same fit, an installed model can use the number of genre matches and visible mutuals before the baseline tiebreak. The projection uses a stable direction per account and a shorter radius for stronger fit. Returning to a node restores its orientation at the same camera angle.

## Training and evaluation

The default uses explainable rules. The migration installs no coefficients. The standard-library trainer fits separate regularized logistic units per mode on consented exposure-time features. It compares mean reciprocal rank per displayed slate against the baseline, overall and in newcomer and niche cohorts. Logged slates from just one ranking policy can carry exposure bias. An online comparison is needed before attributing changes in outcomes to the model.

Run `python3 scripts/social/train-neighborhood.py exposures.csv --cutoff 2026-10-01T00:00:00Z --asof 2026-12-01T00:00:00Z`. Each CSV row describes one eligible suggested candidate actually displayed in one slate. Supply these fields from a permissioned, point-in-time export.

| Field | Definition |
| --- | --- |
| mode, slate, shown_at | artist or collaborator, an opaque unique request/group ID, and timezone-aware impression time |
| fit, genres, mutual, tie_order | Server fit, matching declared and canonical genre count, visible mutual count, and original deterministic tie position at impression time |
| newcomer, niche | Binary cohort membership fixed at impression time. Define the genre-frequency threshold using the training period. |
| outcome, label_ready_at | Binary outcome and end of its observation window. Use the same complete window for positives and negatives. |

For artist discovery use a subsequent eligible listen on a different day within 30 days of the first listen to the introduced artist. For collaborators use an accepted invitation within 30 days. Evaluate confirmed recording credits as a separate longer-window outcome when attribution exists. A follow or profile view alone is insufficient for either label. Exclude examples lacking exposure, feature, consent or outcome provenance. The current aggregate playback history cannot reconstruct past recommendation slates.

Train labels must mature before the cutoff. Test impressions must occur at or after it and mature before the as-of time. No eligible cohort yields a null metric. Missing positives or negatives in training leave that mode on the baseline. The trainer emits candidate weights for evaluation. The service reads validated coefficients from the corresponding row of music_neighborhood_model. Keep that table empty until real held-out and cohort results justify activation.

## Verification on 2 December 2026

| Check | Observed result |
| --- | --- |
| Backend and contracts | The Stack build completed. Web and mobile TypeScript checks passed. The production migration batch rendered with the new migration once. |
| Database | PostgreSQL 16 passed the zero-follow genre match, complementary roles in both directions, niche fit ahead of six mutuals, follow mutation, opt-outs, listening consent, revocation and both directions of social and directory blocks. The hidden-edge test compared the entire response before and after physically removing those edges. |
| Authenticated HTTP | An anonymous graph request received 401. A fixture account saved preferences, loaded its home graph, explored an artist, followed a drummer, and saw the drummer disappear from that artist’s neighborhood after the drummer hid connections. |
| Web | Twelve Jest tests passed across the new keyboard journey and existing social workspace. A Chromium run selected nodes, re-centered, rotated and followed at 1280 × 800 and 390 × 844. Each recenter took 60 ms in a single local run with a one-neighbor fixture and a mocked transport. |
| Native mobile | Eight React Native screen tests passed across Social and the new journey using a mocked transport. Physical-device rendering and frame timing remain unmeasured. |
| Ranking model | The chronological fixture excluded an immature training label and exercised both modes and cohorts. In its constructed held-out slates, mean reciprocal rank rose from 0.5 to 1.0. This checks the trainer and evaluator only. No production lift, return-listening rate or completed recording collaboration has been measured. |

The PostgreSQL fixture is in `scripts/social/music-neighborhood-test.sql` and requires an empty disposable database. Run it with `psql -X -v ON_ERROR_STOP=1 -f scripts/social/music-neighborhood-test.sql`. Run the offline model fixture with `python3 scripts/social/test-neighborhood-model.py`.
