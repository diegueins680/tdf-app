#!/usr/bin/env python3
"""Source-derived contract of validatePaypalWebhookCaptureBinding in TDF.Commerce.PaypalWebhook.

Every text ranges over all texts and the expected amount over the signed 64-bit
integers. The definition is a do block, which the translator does not read: the
proof program reads it with a reader of its own that accepts only the shape
present, one parsed amount followed by `unless (condition) $ Left "message"`
statements, and stops on anything else. Each condition except the currency
check is read by the translator. An unrecognized shape fails closed. The
authentication of the webhook, the lookup of the stored payment, the amount
parser, the case conversion of the currency, and the recording of the payment
or of a reconciliation case are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/paypal-webhook-capture-binding-function.json'
SCRIPT = 'scripts/verify-paypal-webhook-capture-binding.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/PaypalWebhook.hs'
MUTATIONS = (
    ('amount-not-compared',
     '  unless (capturedMinor == bpcExpectedAmount bound) $\n    Left "PayPal webhook amount does not match the immutable checkout"\n',
     '', 'never-another-amount'),
    ('stored-merchant-not-compared',
     '\n      && pwcMerchantId capture == bpcMerchantRef bound) $',
     ') $', 'never-another-merchant'),
    ('status-not-checked',
     '  unless (pwcStatus capture == "COMPLETED") $\n    Left "PayPal webhook capture is not completed"\n',
     '', 'never-an-incomplete-capture'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = hs.strip_comments(m.text)
    NAME = 'validatePaypalWebhookCaptureBinding'
    head = (NAME + '\n  :: Text\n  -> BoundPaypalCapture\n  -> PaypalWebhookCapture\n  -> Either Text ()\n'
            + NAME + ' configuredMerchant bound capture = do\n')
    if text.count(head) != 1 or len(re.findall(r'(?m)^' + NAME + r'\b', text)) != 2:
        raise hs.Unsupported('Expected one signature and one clause of ' + NAME)
    rest = text.split(head)[1]
    following = re.search(r'\n(?=\S)', rest)
    block = (rest[:following.start()] if following else rest).rstrip('\n')
    # The parser of the amount and `unless` must be the ones the statements name.
    if len(re.findall(r'(?m)^parseDatafastCents :: Text -> Either Text Int$', text)) != 1 \
            or len(re.findall(r'(?m)^import +Control\.Monad +\((?:[^)\n]*, *)?unless(?:, *[^)\n]*)?\)$', text)) != 1 \
            or re.search(r"(?m)^(?:unless|fromIntegral)\b(?!')", text) \
            or re.search(r'\{-#\s*LANGUAGE\b[^#]*\b(?:RebindableSyntax|QualifiedDo|ApplicativeDo)\b[^#]*#-\}', m.source):
        raise hs.Unsupported('unless and the amount parser must be the plain ones')
    statements = [' '.join(piece.split()) for piece in re.split(r'\n(?=  \S)', block)]
    if any(not line.startswith('  ') for line in block.split('\n')) \
            or statements[0] != 'capturedMinor <- fromIntegral <$> parseDatafastCents (pwcAmount capture)':
        raise hs.Unsupported('Expected the amount to be parsed first')
    bound, capture = m.variable('bound', 'BoundPaypalCapture'), m.variable('capture', 'PaypalWebhookCapture')
    merchant = m.text_input('configuredMerchant')
    # What the parser answers for the written amount is an input: a refusal, or any Int.
    parsed, cents = z3.Bool('amount_parsed'), z3.Int('amount_cents')
    m.constraints.append(z3.And(cents >= -2**63, cents <= 2**63 - 1))
    scope = {**m.names, 'bound': bound, 'capture': capture, 'configuredMerchant': merchant,
             'capturedMinor': hs.Value(cents, 'Int64')}
    # Whether a text equals the upper-case form of another is not decided here: it is one open fact.
    currency_as_written = z3.Bool('currency_as_written')
    checks = []
    for statement in statements[1:]:
        parts = re.fullmatch(r'unless \((.+)\) \$ Left "([^"\\]+)"', statement)
        if parts is None:
            raise hs.Unsupported('Every later statement must be unless (condition) $ Left "message": ' + statement)
        if parts.group(1) == 'pwcCurrency capture == T.toUpper (T.strip (bpcCurrency bound))':
            holds = currency_as_written
            for name in ('pwcCurrency capture', 'bpcCurrency bound'):
                if hs.lower(name, scope).kind != 'Text':
                    raise hs.Unsupported('The currencies must be texts')
        else:
            value = hs.lower(parts.group(1), scope)
            if value.kind != 'Bool':
                raise hs.Unsupported('Non-Boolean condition: ' + statement)
            holds = value.term
        checks.append((holds, parts.group(2)))
    if not checks or len({message for _, message in checks}) != len(checks):
        raise hs.Unsupported('Expected checks with different messages')

    lit = hs.text_literal
    b, c = bound.term, capture.term
    completed = hs.identical(c['pwcStatus'], lit('COMPLETED'))
    same_order = hs.same_text(c['pwcPaypalOrderId'], b['bpcPaypalOrderId'])
    same_merchant = z3.And(hs.same_text(c['pwcMerchantId'], merchant), hs.same_text(c['pwcMerchantId'], b['bpcMerchantRef']))
    same_amount = cents == b['bpcExpectedAmount'].term
    wanted = [(completed, 'PayPal webhook capture is not completed'), (same_order, 'PayPal webhook order ID does not match the immutable provider binding'), (same_merchant, 'PayPal webhook merchant does not match the configured merchant binding'), (same_amount, 'PayPal webhook amount does not match the immutable checkout'), (currency_as_written, 'PayPal webhook currency does not match the immutable checkout')]
    # The result of the do block: the parser's refusal, else the message of the first check that fails, else acceptance.
    failed_before = z3.Not(parsed)
    refusal = {}
    for holds, message in checks:
        refusal[message] = z3.And(z3.Not(failed_before), z3.Not(holds))
        failed_before = z3.Or(failed_before, z3.Not(holds))
    accepted = z3.Not(failed_before)
    order = z3.BoolVal(True)
    earlier = parsed
    for holds, message in wanted:
        order = z3.And(order, refusal.get(message, z3.BoolVal(False)) == z3.And(earlier, z3.Not(holds)))
        earlier = z3.And(earlier, holds)
    claims = {
        'decision': z3.Not(z3.And(order, accepted == earlier, z3.BoolVal([text for _, text in checks] == [text for _, text in wanted]))),
        'never-an-unparsed-amount': z3.And(accepted, z3.Not(parsed)),
        'never-an-incomplete-capture': z3.And(accepted, z3.Not(completed)),
        'never-another-paypal-order': z3.And(accepted, z3.Not(same_order)),
        'never-another-merchant': z3.And(accepted, z3.Not(same_merchant)),
        'never-another-amount': z3.And(accepted, z3.Not(same_amount)),
        'never-without-the-currency-check': z3.And(accepted, z3.Not(currency_as_written)),
    }
    pinned = z3.And(hs.identical(c['pwcPaypalOrderId'], lit('5O190127TN364715T')),
                    hs.identical(b['bpcPaypalOrderId'], lit('5O190127TN364715T')),
                    hs.identical(c['pwcMerchantId'], lit('MERCHANT1')), hs.identical(merchant, lit('MERCHANT1')),
                    hs.identical(b['bpcMerchantRef'], lit('MERCHANT1')), completed, parsed, currency_as_written)
    witnesses = {
        'matching-capture-accepted': z3.And(pinned, cents == 2500, b['bpcExpectedAmount'].term == 2500, accepted),
        'other-amount-refused': z3.And(pinned, cents == 2400, b['bpcExpectedAmount'].term == 2500, refusal.get('PayPal webhook amount does not match the immutable checkout', z3.BoolVal(False)),
                                       z3.Not(accepted)),
        'pending-capture-refused': z3.And(parsed, hs.identical(c['pwcStatus'], lit('PENDING')), refusal.get('PayPal webhook capture is not completed', z3.BoolVal(False)),
                                          z3.Not(accepted)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
