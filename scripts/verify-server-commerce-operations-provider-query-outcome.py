#!/usr/bin/env python3
"""Source-derived contract of providerQueryOutcome in TDF.Server.CommerceOperations.

The text ranges over every finite sequence of Unicode code points, of any
length. The functions of Data.Text the body uses are read as the text package
defines them on such a sequence, and characters are compared by code point. An
unrecognized shape fails closed. What callers do with the outcome are outside
this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/server-commerce-operations-provider-query-outcome-function.json'
SCRIPT = 'scripts/verify-server-commerce-operations-provider-query-outcome.py'
SOURCE = 'tdf-hq/src/TDF/Server/CommerceOperations.hs'
MUTATIONS = (
    ('changed-literal-1',
     'providerQueryOutcome code = case code of\n  "retry_exhausted" -> "retry_exhausted"\n  "process_switch_disabled" -> "process_switch_disabled"\n  "binding_changed" -> "binding_changed"\n  "query_unavailable" -> "query_unavailable"\n  "query_unsupported" -> "query_unsupported"\n  "query_binding_mismatch" -> "query_binding_mismatch"\n  "query_application_rejected" -> "query_application_rejected"\n  "query_applied" -> "query_applied"\n  "provider_nonterminal" -> "provider_nonterminal"\n  "provider_requires_review" -> "provider_requires_review"\n  "configuration_revoked" -> "configuration_revoked"\n  "operation_already_terminal" -> "operation_already_terminal"\n  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n  _ -> "unrecognized"',
     'providerQueryOutcome code = case code of\n  "retry_exhaustedx" -> "retry_exhausted"\n  "process_switch_disabled" -> "process_switch_disabled"\n  "binding_changed" -> "binding_changed"\n  "query_unavailable" -> "query_unavailable"\n  "query_unsupported" -> "query_unsupported"\n  "query_binding_mismatch" -> "query_binding_mismatch"\n  "query_application_rejected" -> "query_application_rejected"\n  "query_applied" -> "query_applied"\n  "provider_nonterminal" -> "provider_nonterminal"\n  "provider_requires_review" -> "provider_requires_review"\n  "configuration_revoked" -> "configuration_revoked"\n  "operation_already_terminal" -> "operation_already_terminal"\n  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n  _ -> "unrecognized"', 'case-1'),
    ('changed-literal-2',
     'providerQueryOutcome code = case code of\n  "retry_exhausted" -> "retry_exhausted"\n  "process_switch_disabled" -> "process_switch_disabled"\n  "binding_changed" -> "binding_changed"\n  "query_unavailable" -> "query_unavailable"\n  "query_unsupported" -> "query_unsupported"\n  "query_binding_mismatch" -> "query_binding_mismatch"\n  "query_application_rejected" -> "query_application_rejected"\n  "query_applied" -> "query_applied"\n  "provider_nonterminal" -> "provider_nonterminal"\n  "provider_requires_review" -> "provider_requires_review"\n  "configuration_revoked" -> "configuration_revoked"\n  "operation_already_terminal" -> "operation_already_terminal"\n  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n  _ -> "unrecognized"',
     'providerQueryOutcome code = case code of\n  "etry_exhausted" -> "retry_exhausted"\n  "process_switch_disabled" -> "process_switch_disabled"\n  "binding_changed" -> "binding_changed"\n  "query_unavailable" -> "query_unavailable"\n  "query_unsupported" -> "query_unsupported"\n  "query_binding_mismatch" -> "query_binding_mismatch"\n  "query_application_rejected" -> "query_application_rejected"\n  "query_applied" -> "query_applied"\n  "provider_nonterminal" -> "provider_nonterminal"\n  "provider_requires_review" -> "provider_requires_review"\n  "configuration_revoked" -> "configuration_revoked"\n  "operation_already_terminal" -> "operation_already_terminal"\n  "immutable_binding_unavailable" -> "immutable_binding_unavailable"\n  _ -> "unrecognized"', 'other-texts'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.text_input('value')
    text = value.term
    found = m.call('providerQueryOutcome', value)
    payload = found.term
    every, some, lit = m.texts.every, m.texts.some, fc.hs.text_literal
    norm = fc.hs.lower('t', {**m.names, 't': value})
    is_ = lambda characters: fc.hs.identical(norm, lit(characters))
    same = lambda term, characters: fc.hs.identical(fc.hs.Value(term, 'Text'), lit(characters))
    def same_runs(term, pieces):
        built = pieces[0]
        for piece in pieces[1:]:
            built = fc.hs.joined(built, piece)
        return fc.hs.same_text(fc.hs.Value(fc.hs.run_of(term), 'Text'), built)
    claims = {
        'case-1': z3.And(is_('retry_exhausted'), z3.Not(same(payload, 'retry_exhausted'))),
        'case-2': z3.And(z3.Not(is_('retry_exhausted')), is_('process_switch_disabled'), z3.Not(same(payload, 'process_switch_disabled'))),
        'case-3': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), is_('binding_changed'), z3.Not(same(payload, 'binding_changed'))),
        'case-4': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), is_('query_unavailable'), z3.Not(same(payload, 'query_unavailable'))),
        'case-5': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), is_('query_unsupported'), z3.Not(same(payload, 'query_unsupported'))),
        'case-6': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), z3.Not(is_('query_unsupported')), is_('query_binding_mismatch'), z3.Not(same(payload, 'query_binding_mismatch'))),
        'case-7': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), z3.Not(is_('query_unsupported')), z3.Not(is_('query_binding_mismatch')), is_('query_application_rejected'), z3.Not(same(payload, 'query_application_rejected'))),
        'case-8': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), z3.Not(is_('query_unsupported')), z3.Not(is_('query_binding_mismatch')), z3.Not(is_('query_application_rejected')), is_('query_applied'), z3.Not(same(payload, 'query_applied'))),
        'case-9': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), z3.Not(is_('query_unsupported')), z3.Not(is_('query_binding_mismatch')), z3.Not(is_('query_application_rejected')), z3.Not(is_('query_applied')), is_('provider_nonterminal'), z3.Not(same(payload, 'provider_nonterminal'))),
        'case-10': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), z3.Not(is_('query_unsupported')), z3.Not(is_('query_binding_mismatch')), z3.Not(is_('query_application_rejected')), z3.Not(is_('query_applied')), z3.Not(is_('provider_nonterminal')), is_('provider_requires_review'), z3.Not(same(payload, 'provider_requires_review'))),
        'case-11': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), z3.Not(is_('query_unsupported')), z3.Not(is_('query_binding_mismatch')), z3.Not(is_('query_application_rejected')), z3.Not(is_('query_applied')), z3.Not(is_('provider_nonterminal')), z3.Not(is_('provider_requires_review')), is_('configuration_revoked'), z3.Not(same(payload, 'configuration_revoked'))),
        'case-12': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), z3.Not(is_('query_unsupported')), z3.Not(is_('query_binding_mismatch')), z3.Not(is_('query_application_rejected')), z3.Not(is_('query_applied')), z3.Not(is_('provider_nonterminal')), z3.Not(is_('provider_requires_review')), z3.Not(is_('configuration_revoked')), is_('operation_already_terminal'), z3.Not(same(payload, 'operation_already_terminal'))),
        'case-13': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), z3.Not(is_('query_unsupported')), z3.Not(is_('query_binding_mismatch')), z3.Not(is_('query_application_rejected')), z3.Not(is_('query_applied')), z3.Not(is_('provider_nonterminal')), z3.Not(is_('provider_requires_review')), z3.Not(is_('configuration_revoked')), z3.Not(is_('operation_already_terminal')), is_('immutable_binding_unavailable'), z3.Not(same(payload, 'immutable_binding_unavailable'))),
        'other-texts': z3.And(z3.Not(is_('retry_exhausted')), z3.Not(is_('process_switch_disabled')), z3.Not(is_('binding_changed')), z3.Not(is_('query_unavailable')), z3.Not(is_('query_unsupported')), z3.Not(is_('query_binding_mismatch')), z3.Not(is_('query_application_rejected')), z3.Not(is_('query_applied')), z3.Not(is_('provider_nonterminal')), z3.Not(is_('provider_requires_review')), z3.Not(is_('configuration_revoked')), z3.Not(is_('operation_already_terminal')), z3.Not(is_('immutable_binding_unavailable')), z3.Not(same(payload, 'unrecognized'))),
    }
    witnesses = {
        'text-1': z3.And(fc.hs.same_text(value, lit('retry_exhausted')), same(payload, 'retry_exhausted')),
        'text-2': z3.And(fc.hs.same_text(value, lit('process_switch_disabled')), same(payload, 'process_switch_disabled')),
        'text-3': z3.And(fc.hs.same_text(value, lit('binding_changed')), same(payload, 'binding_changed')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
