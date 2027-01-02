#!/usr/bin/env python3
"""Source-derived contract of validateRefundQueryBinding in TDF.Commerce.ProviderAdapter.PayPalRefund.

The definition is read whole from the source as one unless over a conjunction
of five tests: validProviderIdentifier of each of the three identifiers, the
amount greater than zero, and the currency equal to USD; any other shape stops
the suite, and so does a module that defines or imports otherwise unless,
validProviderIdentifier or the refusal. The amount ranges over the signed
64-bit integers and the currency over the texts; the validity of each
identifier is a Boolean the claims hold for either way. An unrecognized shape
fails closed. ValidProviderIdentifier, how a binding is built from stored rows,
the request sent to PayPal and the reading of its answer are outside this
contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/paypal-refund-query-binding-function.json'
SCRIPT = 'scripts/verify-paypal-refund-query-binding.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/ProviderAdapter/PayPalRefund.hs'
MUTATIONS = (
    ('merchant-not-checked',
     '    && validProviderIdentifier (rqbMerchantId binding)\n',
     '', 'no-lookup-without-a-valid-merchant-identifier'),
    ('capture-not-checked',
     '    && validProviderIdentifier (rqbCaptureId binding)\n',
     '', 'no-lookup-without-a-valid-capture-identifier'),
    ('amount-not-checked',
     '    && rqbAmountMinor binding > 0 && rqbCurrency binding == "USD") (Left invalidQuery)\n',
     '    && rqbCurrency binding == "USD") (Left invalidQuery)\n', 'no-lookup-for-an-amount-of-zero-or-less'),
    ('currency-not-checked',
     '    && rqbAmountMinor binding > 0 && rqbCurrency binding == "USD") (Left invalidQuery)\n',
     '    && rqbAmountMinor binding > 0) (Left invalidQuery)\n', 'no-lookup-in-another-currency'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = hs.strip_comments(m.text)
    NAME = 'validateRefundQueryBinding'
    head = NAME + ' :: RefundQueryBinding -> Either AdapterError ()\n' + NAME + ' binding =\n'
    if text.count(head) != 1 or len(re.findall(r'(?m)^' + NAME + r"\b(?!')", text)) != 2:
        raise hs.Unsupported('Expected one signature and one clause of ' + NAME)
    rest = text.split(head)[1]
    following = re.search(r'\n(?=\S)', rest)
    block = (rest[:following.start()] if following else rest).rstrip('\n')
    # The definition runs to the next declaration, without a blank line: one unless over a conjunction.
    if '\n\n' in block:
        raise hs.Unsupported('Expected the definition without a blank line')
    written = re.fullmatch(r'unless \((.+)\) \(Left invalidQuery\)', ' '.join(block.split()))
    if written is None:
        raise hs.Unsupported('Expected unless (conditions) (Left invalidQuery)')
    # The names read must be the expected ones: unless from Control.Monad, validProviderIdentifier from
    # the provider adapter module, imported whole, and the operators of the Prelude.
    imports = [' '.join(piece.split()) for piece in re.split(r'\n(?=\S)', text) if piece.startswith('import')]
    word = lambda name: r"(?<![A-Za-z0-9_'.])" + name + r"(?![A-Za-z0-9_'])"
    if [piece for piece in imports if re.search(word('unless'), piece)] != ['import Control.Monad (unless)'] \
            or 'import TDF.Commerce.ProviderAdapter' not in imports \
            or any(re.search(word(name), piece) for name in ('validProviderIdentifier', 'invalidQuery', 'Prelude') for piece in imports) \
            or re.search(r"(?m)^(?:unless|validProviderIdentifier)\b(?!')", text) \
            or len(re.findall(r'(?m)^invalidQuery = AdapterError "[^"\\]+"$', text)) != 1 \
            or len(re.findall(r"(?m)^invalidQuery\b(?!')", text)) != 2 \
            or re.search(r'\{-#\s*LANGUAGE\b[^#]*\b(?:RebindableSyntax|QualifiedDo)\b[^#]*#-\}', m.source):
        raise hs.Unsupported('unless, validProviderIdentifier and invalidQuery must be the expected ones')
    # What the gate reads of the binding. Whether each of the three identifiers is a valid provider
    # identifier is left open: validProviderIdentifier has its own contract and is not read here.
    valid = {field: z3.Bool('valid_' + field) for field in ('rqbRefundId', 'rqbCaptureId', 'rqbMerchantId')}
    amount = z3.Int('amount_minor')
    m.constraints += [amount >= -2**63, amount <= 2**63 - 1]
    currency = m.text_input('currency')
    usd = hs.lower('currency == "USD"', {**m.names, 'currency': currency}).term
    atoms = {'validProviderIdentifier (%s binding)' % field: holds for field, holds in valid.items()}
    atoms.update({'rqbAmountMinor binding > 0': amount > 0, 'rqbCurrency binding == "USD"': usd})
    parts = written.group(1).split(' && ')
    if len(set(parts)) != len(parts) or any(part not in atoms for part in parts):
        raise hs.Unsupported('Every condition must be one of the five tests, joined by &&')
    accepted = z3.And(*[atoms[part] for part in parts])

    every = z3.And(*valid.values())
    claims = {
        'decision': z3.Xor(accepted, z3.And(every, amount > 0, usd)),
        'no-lookup-without-a-valid-refund-identifier': z3.And(accepted, z3.Not(valid['rqbRefundId'])),
        'no-lookup-without-a-valid-capture-identifier': z3.And(accepted, z3.Not(valid['rqbCaptureId'])),
        'no-lookup-without-a-valid-merchant-identifier': z3.And(accepted, z3.Not(valid['rqbMerchantId'])),
        'no-lookup-for-an-amount-of-zero-or-less': z3.And(accepted, amount <= 0),
        'no-lookup-in-another-currency': z3.And(accepted, z3.Not(usd)),
    }
    def currency_is(value):
        return hs.lower('currency == "%s"' % value, {**m.names, 'currency': currency}).term
    witnesses = {
        'a-bound-refund-is-looked-up': z3.And(every, amount == 1500, currency_is('USD'), accepted),
        'lower-case-currency-is-refused': z3.And(every, amount == 1500, currency_is('usd'), z3.Not(accepted)),
        'another-currency-is-refused': z3.And(every, amount == 1500, currency_is('EUR'), z3.Not(accepted)),
        'a-zero-amount-is-refused': z3.And(every, amount == 0, currency_is('USD'), z3.Not(accepted)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
