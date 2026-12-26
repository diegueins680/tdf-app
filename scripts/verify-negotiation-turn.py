#!/usr/bin/env python3
"""Source-derived contract of counterAllowedFor and acceptAllowedFor in TDF.Directory.Policy.

The clauses of both functions and the constructors of ApplicationStatus and
NegotiationActor are read from the pinned source and lowered with
scripts/lib/haskell_expr.py; an unrecognized shape, or clauses that leave a case
uncovered, fail closed. The status ranges over its eleven constructors and the
actor over its two. No other function of the module is read: which participant
a session stands for, the stored status, the round limit and the transition
relation are outside this contract.
"""
import argparse
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import haskell_expr as hs  # noqa: E402
import smt_suite  # noqa: E402

CONTRACT = 'formal/system/negotiation-turn-function.json'
SCRIPT = 'scripts/verify-negotiation-turn.py'
SOURCE = 'tdf-hq/src/TDF/Directory/Policy.hs'
STATUSES = ['ApplicationSubmitted', 'ApplicationViewed', 'ApplicationShortlisted', 'ApplicationCounteredByAuthor',
            'ApplicationCounteredByApplicant', 'ApplicationAccepted', 'ApplicationRejected',
            'ApplicationWithdrawn', 'ApplicationExpired', 'ApplicationConversationOpen', 'ApplicationConverted']
ACTORS = ['ActorApplicant', 'ActorAuthor']
SIGNATURES = ('counterAllowedFor :: ApplicationStatus -> NegotiationActor -> Bool\n',
              'acceptAllowedFor :: ApplicationStatus -> NegotiationActor -> Bool\n')
# Restated from MKT-DEMAND-OFFER-001: the states in which the applicant made the last move,
# the one in which the author did, and the states in which the offer is no longer open.
AFTER_APPLICANT = ('ApplicationSubmitted', 'ApplicationViewed', 'ApplicationShortlisted',
                   'ApplicationCounteredByApplicant')
AFTER_AUTHOR = ('ApplicationCounteredByAuthor',)
CLOSED = ('ApplicationAccepted', 'ApplicationRejected', 'ApplicationWithdrawn', 'ApplicationExpired',
          'ApplicationConversationOpen', 'ApplicationConverted')


def translate(source):
    import z3
    text = hs.strip_comments(source)
    if any(signature not in text for signature in SIGNATURES):
        raise hs.Unsupported('Unexpected negotiation turn signatures')
    if hs.constructors(source, 'ApplicationStatus') != STATUSES \
            or hs.constructors(source, 'NegotiationActor') != ACTORS:
        raise hs.Unsupported('Unexpected ApplicationStatus or NegotiationActor constructors')
    names = {**hs.enumeration('ApplicationStatus', STATUSES), **hs.enumeration('NegotiationActor', ACTORS)}
    status, actor = z3.Int('status'), z3.Int('actor')
    domain = z3.And(status >= 0, status < len(STATUSES), actor >= 0, actor < len(ACTORS))

    def allowed(name, actor_term):
        return hs.function(source, name, [hs.Value(status, hs.data('ApplicationStatus')),
                                          hs.Value(actor_term, hs.data('NegotiationActor'))],
                           names, 'Bool', domain).term

    def among(group):
        return z3.Or(*[status == names[constructor].term for constructor in group])
    author, applicant = names['ActorAuthor'].term, names['ActorApplicant'].term
    return {'status': status, 'actor': actor, 'domain': domain, 'author': author, 'applicant': applicant,
            'after_applicant': among(AFTER_APPLICANT), 'after_author': among(AFTER_AUTHOR), 'closed': among(CLOSED),
            'counter': allowed('counterAllowedFor', actor), 'accept': allowed('acceptAllowedFor', actor),
            'counter_by': {who: allowed('counterAllowedFor', term) for who, term in
                           (('author', author), ('applicant', applicant))},
            'accept_by': {who: allowed('acceptAllowedFor', term) for who, term in
                          (('author', author), ('applicant', applicant))}}


def obligations(t):
    """Negations of the claims. The right-hand sides restate MKT-DEMAND-OFFER-001, not the source."""
    import z3
    turn = z3.Or(z3.And(t['actor'] == t['author'], t['after_applicant']),
                 z3.And(t['actor'] == t['applicant'], t['after_author']))
    return {
        'accept-turn': z3.And(t['domain'], t['accept'] != turn),
        'counter-turn': z3.And(t['domain'], t['counter'] != turn),
        'one-side-at-a-time': z3.And(t['domain'], z3.Or(
            z3.And(t['accept_by']['author'], t['accept_by']['applicant']),
            z3.And(t['counter_by']['author'], t['counter_by']['applicant']))),
        'last-mover-waits': z3.And(t['domain'], z3.Or(
            z3.And(t['after_applicant'], z3.Or(t['accept_by']['applicant'], t['counter_by']['applicant'])),
            z3.And(t['after_author'], z3.Or(t['accept_by']['author'], t['counter_by']['author'])))),
        'closed-offers-refuse': z3.And(t['domain'], t['closed'], z3.Or(t['accept'], t['counter'])),
    }


def problems(sources):
    import z3
    source = sources[SOURCE]
    t = translate(source)
    status = t['status']
    for name, formula in obligations(t).items():
        yield name, formula, 'unsat'
    yield 'witness-author-accepts-first-offer', z3.And(t['domain'], status == STATUSES.index('ApplicationSubmitted'),
                                                       t['accept_by']['author']), 'sat'
    yield 'witness-author-counters-first-offer', z3.And(t['domain'], status == STATUSES.index('ApplicationSubmitted'),
                                                        t['counter_by']['author']), 'sat'
    yield 'witness-applicant-accepts-counter', z3.And(
        t['domain'], status == STATUSES.index('ApplicationCounteredByAuthor'), t['accept_by']['applicant']), 'sat'
    yield 'witness-applicant-counters-back', z3.And(
        t['domain'], status == STATUSES.index('ApplicationCounteredByAuthor'), t['counter_by']['applicant']), 'sat'
    yield 'witness-accepted-offer-refuses', z3.And(t['domain'], status == STATUSES.index('ApplicationAccepted'),
                                                   z3.Not(t['accept']), z3.Not(t['counter'])), 'sat'
    waiting = '  status `elem` [ApplicationSubmitted, ApplicationViewed, ApplicationShortlisted, ' \
              'ApplicationCounteredByApplicant]'
    accept_author, counter_author = 'acceptAllowedFor status ActorAuthor =\n', 'counterAllowedFor status ActorAuthor =\n'
    accept_applicant = 'acceptAllowedFor status ActorApplicant = status == ApplicationCounteredByAuthor'
    counter_applicant = 'counterAllowedFor status ActorApplicant = status == ApplicationCounteredByAuthor'
    mutations = (
        ('author-accepts-own-counter', accept_author + waiting,
         accept_author + waiting[:-1] + ', ApplicationCounteredByAuthor]', 'one-side-at-a-time'),
        ('shortlisted-offer-not-acceptable', accept_author + waiting,
         accept_author + waiting.replace('ApplicationShortlisted, ', ''), 'accept-turn'),
        ('applicant-accepts-own-offer', accept_applicant,
         'acceptAllowedFor status ActorApplicant = status == ApplicationSubmitted', 'last-mover-waits'),
        ('author-counters-accepted-offer', counter_author + waiting,
         counter_author + waiting[:-1] + ', ApplicationAccepted]', 'closed-offers-refuse'),
        ('viewed-offer-not-counterable', counter_author + waiting,
         counter_author + waiting.replace('ApplicationViewed, ', ''), 'counter-turn'),
        ('applicant-counters-any-open-offer', counter_applicant,
         'counterAllowedFor status ActorApplicant = status /= ApplicationAccepted', 'last-mover-waits'),
    )
    for name, old, new, claim in mutations:
        if source.count(old) != 1 or old == new:
            raise ValueError('Source mutation did not apply: ' + name)
        yield 'control-' + name, obligations(translate(source.replace(old, new)))[claim], 'sat'


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--output', type=Path, required=True)
    sys.exit(smt_suite.run(parser.parse_args().output.resolve(), CONTRACT, SCRIPT, 'LIA', problems))
