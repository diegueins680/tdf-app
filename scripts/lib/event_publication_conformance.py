"""Exercise individual publication through the booking runner's isolated API and database."""
import concurrent.futures
import json


def verify_event_publication(request, check, admin_id):
    base = '/social-events/event-research'

    def call(path, body=None, method=None, token='fixture-admin', expected=200):
        status, raw = request(path, body, method=method, token=token)
        assert status == expected, (method, path, status, raw[:200])
        return json.loads(raw) if status == 200 else None

    call(base + '/pilot/approve', {'erPilotApprovalReference': 'Synthetic pilot approval'}, 'POST')
    run = call(base + '/runs', {'erRunKey': 'fixture-individual-publication',
                                'erRunReconciliation': False}, 'POST')['erRunId']
    url = 'https://example.org/fixture-concert'
    at = '2026-12-11T12:00:00Z'
    candidate = {
        'erCandidateRunId': run, 'erCandidateProvider': 'research-fixture',
        'erCandidateExternalId': 'individual-publication', 'erCandidateReviewState': 'draft',
        'erCandidateTitle': 'Synthetic reviewed event', 'erCandidateStartTime': '2035-01-02T01:00:00Z',
        'erCandidateTimezone': 'America/Guayaquil', 'erCandidateVenueName': 'Synthetic research venue',
        'erCandidateCity': 'Quito', 'erCandidateCountryCode': 'EC',
        'erCandidatePurchaseUrl': url, 'erCandidateSourceUrl': url,
        'erCandidatePayload': {'eventType': 'concert', 'lineup': ['Synthetic research ensemble']},
        'erCandidateEvidence': [{'erEvidenceUrl': url, 'erEvidenceKind': 'official_sale',
                                 'erEvidenceConsultedAt': at}],
        'erCandidateConfidence': 'high', 'erCandidateManagedFields': ['title'],
        'erCandidateVerifiedAt': at,
    }
    saved = call(base + '/candidates', candidate)
    assert saved['erCandidateIsPilot'] is False
    candidate_id = saved['erCandidateId']
    publish = base + '/candidates/' + candidate_id + '/materialize'
    legacy = {'erMaterializationRunId': run, 'erMaterializationPublish': True}
    reviewed = {**legacy, 'erApprovedPublicationHash': saved['erCandidateContentHash']}
    call(publish, legacy, 'POST', expected=409)
    call(publish, {**reviewed, 'erApprovedPublicationHash': '0' * 64}, 'POST', expected=409)
    call(publish, reviewed, 'POST', token='fixture-fan', expected=403)
    # First approval and a concurrent retry must share one event and one audit receipt.
    with concurrent.futures.ThreadPoolExecutor(max_workers=2) as executor:
        receipts = list(executor.map(lambda _: call(publish, reviewed, 'POST'), range(2)))
    event_id = receipts[0]['erMaterializationEventId']
    check('Concurrent individual approvals publish once',
          all(row['erMaterializationEventId'] == event_id and row['erMaterializationPublished'] for row in receipts)
          and sum(row['erMaterializationCreated'] for row in receipts) == 1)
    changes = call(base + '/changes?run_id=' + run)
    audits = [row for row in changes if row['erChangeAction'] == 'materialized']
    check('Publication records the reviewer and reviewed revision in one audit receipt',
          len(audits) == 1 and audits[0]['erChangeAfterValue']['publicationApprovedByPartyId'] == str(admin_id)
          and audits[0]['erChangeAfterValue']['erCandidateContentHash'] == reviewed['erApprovedPublicationHash']
          and all(row['erMaterializationChangeId'] == audits[0]['erChangeId'] for row in receipts))
    public = call('/social-events/upcoming?limit=200', token=None)
    check('The approved event is visible without a session',
          any(row['publicUpcomingEventId'] == event_id for row in public))
    edited = call(base + '/candidates', {**candidate, 'erCandidateTitle': 'Updated synthetic research title'})
    call(publish, reviewed, 'POST', expected=409)
    call(publish, {**reviewed, 'erApprovedPublicationHash': edited['erCandidateContentHash']},
         'POST', expected=409)
    check('A linked event cannot acquire a different revision on replay',
          len([r for r in call(base + '/changes?run_id=' + run) if r['erChangeAction'] == 'materialized']) == 1)
