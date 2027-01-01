#!/usr/bin/env python3
"""Source-derived contract of validatePaypalSuccessfulCapture in TDF.Server.ServiceStorefront.

Every text ranges over all texts, every optional field is absent or any text,
and the expected amount ranges over the machine integers. The definition is a
do block, which the translator does not read: the proof program reads it with a
reader of its own that accepts only the shape present, bindings `name <- maybe
(Left "message") reader (field outcome)` followed by `unless (condition) (Left
"message")` statements, and stops on anything else. Each condition except the
currency check is read by the translator, with each bound name standing for the
trimmed field. An unrecognized shape fails closed. The call to PayPal, the
reading of its answer into the record, the test of the capture status, the
amount parser, the case conversion of the currencies, and the recording of the
payment or of a reconciliation case are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/paypal-capture-validation-function.json'
SCRIPT = 'scripts/verify-paypal-capture-validation.py'
SOURCE = 'tdf-hq/src/TDF/Server/ServiceStorefront.hs'
MUTATIONS = (
    ('amount-not-compared',
     '  unless (capturedCents == expectedCents) (Left "PayPal captured amount does not match the immutable order total")\n',
     '', 'never-another-amount'),
    ('order-not-compared',
     '  unless (customId == expectedOrderId) (Left "PayPal custom_id does not match the internal order")\n',
     '', 'never-another-order'),
    ('merchant-not-compared',
     '  unless (merchantId == T.strip expectedMerchant) (Left "PayPal payee merchant ID does not match the configured merchant")\n',
     '', 'never-another-merchant'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = hs.strip_comments(m.text)
    NAME, RECORD, KIND = 'validatePaypalSuccessfulCapture', 'outcome', 'ServicePaypalCaptureOutcome'
    head = (NAME + '\n  :: ' + '\n  -> '.join(['Text', 'Int', 'Text', 'Text', 'ServicePaypalCaptureOutcome']) + '\n  -> Either Text ()\n'
            + NAME + ' ' + ' '.join(['expectedOrderId', 'expectedCents', 'expectedCurrency', 'expectedMerchant', 'outcome']) + ' = do\n')
    if text.count(head) != 1 or len(re.findall(r'(?m)^' + NAME + r'\b', text)) != 2:
        raise hs.Unsupported('Expected one signature and one clause of ' + NAME)
    rest = text.split(head)[1]
    following = re.search(r'\n(?=\S)', rest)
    block = (rest[:following.start()] if following else rest).rstrip('\n')
    # unless, maybe and the amount parser must be the ones the statements name.
    if len(re.findall(r'(?m)^import +TDF\.Commerce\.PaypalWebhook$', text)) != 1 \
            or len(re.findall(r'(?m)^import +Control\.Monad +\((?:[^)\n]*, *)?unless(?:, *[^)\n]*)?\)$', text)) != 1 \
            or re.search(r"(?m)^(?:unless|maybe|parseDatafastCents)\b(?!')", text) \
            or re.search(r'(?m)^import +(?:qualified +)?Prelude\b', text) \
            or re.search(r'\{-#\s*LANGUAGE\b[^#]*\b(?:RebindableSyntax|QualifiedDo|ApplicativeDo)\b[^#]*#-\}', m.source):
        raise hs.Unsupported('unless, maybe and the amount parser must be the plain ones')
    statements = [' '.join(piece.split()) for piece in block.split('\n')]
    if any(not line.startswith('  ') or line.startswith('   ') for line in block.split('\n')):
        raise hs.Unsupported('Expected one statement a line')
    record = m.variable(RECORD, KIND)
    inputs = {name: (m.variable(name, 'Int') if kind == 'Int' else m.text_input(name))
              for name, kind in zip(['expectedOrderId', 'expectedCents', 'expectedCurrency', 'expectedMerchant', 'outcome'][:-1], ['Text', 'Int', 'Text', 'Text', 'ServicePaypalCaptureOutcome'][:-1])}
    # What the parser answers for the written amount is an input: a refusal, or any Int.
    parsed, cents = z3.Bool('amount_parsed'), z3.Int('amount_cents')
    m.constraints.append(z3.And(cents >= -2**63, cents <= 2**63 - 1))
    # Whether a text equals the upper-case form of another is not decided here: it is one open fact.
    currency_as_written = z3.Bool('currency_as_written')
    scope = {**m.names, **inputs}
    # One term stands for each trimmed text, wherever it is written.
    trims = {}
    def trimmed(key, value):
        if key not in trims:
            trims[key] = hs.lower('T.strip written', {**m.names, 'written': value})
        return trims[key]
    def trimmed_input(match):
        name = match.group(1)
        if name not in inputs or inputs[name].kind != 'Text':
            raise hs.Unsupported('Only a text argument is trimmed in a condition: ' + name)
        scope['trimmed_' + name] = trimmed(name, inputs[name])
        return 'trimmed_' + name
    steps, upper, amounts, checking = [], [], [], False
    for statement in statements:
        bind = re.fullmatch(r'([a-z]\w*) <- maybe \(Left "([^"\\]+)"\) '
                            r'(\(Right \. T\.strip\)|\(Right \. T\.toUpper \. T\.strip\)|parseDatafastCents) \(([a-z]\w*) ' + RECORD + r'\)', statement)
        if bind is not None:
            name, message, how, field = bind.groups()
            value = record.term.get(field)
            if checking or name in scope or name in upper or name == RECORD or name.startswith('trimmed_') or value is None or value.kind != 'Maybe Text':
                raise hs.Unsupported('Unreadable binding: ' + statement)
            present, payload = value.term
            steps.append((present, message))
            if how == 'parseDatafastCents':
                amounts.append(name)
                steps.append((parsed, None))
                scope[name] = hs.Value(cents, 'Int')
            elif how == '(Right . T.strip)':
                scope[name] = trimmed(field, hs.Value(payload, 'Text'))
            else:
                upper.append(name)
            continue
        check = re.fullmatch(r'unless \((.+)\) \(Left "([^"\\]+)"\)', statement)
        if check is None:
            raise hs.Unsupported('Every statement must bind a present field or be unless (condition) (Left "message"): ' + statement)
        checking = True
        if upper and check.group(1) == upper[0] + ' == T.toUpper (T.strip expectedCurrency)':
            holds = currency_as_written
        else:
            value = hs.lower(re.sub(r'\bT\.strip ([a-z]\w*)', trimmed_input, check.group(1)), scope)
            if value.kind != 'Bool':
                raise hs.Unsupported('Non-Boolean condition: ' + statement)
            holds = value.term
        steps.append((holds, check.group(2)))
    messages = [message for _, message in steps if message is not None]
    if len(amounts) > 1 or len(upper) > 1 or len(set(messages)) != len(messages):
        raise hs.Unsupported('Expected one parsed amount, one upper-case currency and different messages')
    # The result of the do block: the refusal of the first step that fails, else acceptance.
    failed_before, refusal, parser_refusal = z3.BoolVal(False), {}, z3.BoolVal(False)
    for holds, message in steps:
        stops = z3.And(z3.Not(failed_before), z3.Not(holds))
        if message is None:
            parser_refusal = stops
        else:
            refusal[message] = stops
        failed_before = z3.Or(failed_before, z3.Not(holds))
    accepted = z3.Not(failed_before)

    lit = hs.text_literal
    def field(name):
        return record.term[name].term
    def stripped(name):
        return trimmed(name, hs.Value(field(name)[1], 'Text'))
    def holds_for(expression, **names):
        return hs.lower(expression, {**m.names, **inputs, **names}).term

    has_id, has_amount, has_currency = field('spcoCaptureId')[0], field('spcoAmount')[0], field('spcoCurrency')[0]
    has_order, has_merchant = field('spcoInternalOrderId')[0], field('spcoMerchantId')[0]
    valid_id = holds_for('not (T.null written) && T.length written <= 128', written=stripped('spcoCaptureId'))
    same_amount = cents == inputs['expectedCents'].term
    same_order = holds_for('written == expectedOrderId', written=stripped('spcoInternalOrderId'))
    same_merchant = holds_for('written == expected', written=stripped('spcoMerchantId'),
                              expected=trimmed('expectedMerchant', inputs['expectedMerchant']))
    wanted = [(has_id, 'PayPal response did not include a capture ID'), (has_amount, 'PayPal response did not include a captured amount'), (parsed, None), (has_currency, 'PayPal response did not include a captured currency'), (has_order, 'PayPal response did not include the internal order binding'), (has_merchant, 'PayPal response did not include the payee merchant ID'),
              (valid_id, 'PayPal capture ID is invalid'), (same_amount, 'PayPal captured amount does not match the immutable order total'), (currency_as_written, 'PayPal captured currency does not match the immutable order currency'), (same_order, 'PayPal custom_id does not match the internal order'), (same_merchant, 'PayPal payee merchant ID does not match the configured merchant')]
    never = [('never-without-a-capture-identifier', z3.And(has_id, valid_id)),
             ('never-an-unparsed-amount', z3.And(has_amount, parsed)),
             ('never-another-amount', same_amount),
             ('never-without-the-currency-check', z3.And(has_currency, currency_as_written)),
             ('never-another-order', z3.And(has_order, same_order)),
             ('never-another-merchant', z3.And(has_merchant, same_merchant))]
    def pin(name, characters):
        return z3.And(field(name)[0], hs.identical(hs.Value(field(name)[1], 'Text'), lit(characters)))
    pinned = z3.And(pin('spcoCaptureId', '3C679366HH908993F'), has_amount, parsed, has_currency, currency_as_written,
                    pin('spcoInternalOrderId', 'order-17'), hs.identical(inputs['expectedOrderId'], lit('order-17')),
                    pin('spcoMerchantId', 'MERCHANT1'), hs.identical(inputs['expectedMerchant'], lit('MERCHANT1')))
    witnesses = {
        'matching-capture-accepted': z3.And(pinned, cents == 2500, inputs['expectedCents'].term == 2500, accepted),
        'other-amount-refused': z3.And(pinned, cents == 2400, inputs['expectedCents'].term == 2500,
                                       refusal.get('PayPal captured amount does not match the immutable order total', z3.BoolVal(False)), z3.Not(accepted)),
        'missing-capture-identifier-refused': z3.And(z3.Not(has_id), refusal.get('PayPal response did not include a capture ID', z3.BoolVal(False)), z3.Not(accepted)),
        'other-order-refused': z3.And(pin('spcoCaptureId', '3C679366HH908993F'), has_amount, parsed, has_currency,
                                      currency_as_written, cents == inputs['expectedCents'].term, has_merchant,
                                      pin('spcoInternalOrderId', 'order-18'), hs.identical(inputs['expectedOrderId'], lit('order-17')),
                                      refusal.get('PayPal custom_id does not match the internal order', z3.BoolVal(False)), z3.Not(accepted)),
    }
    order, earlier = z3.BoolVal(True), z3.BoolVal(True)
    for holds, message in wanted:
        actual = parser_refusal if message is None else refusal.get(message, z3.BoolVal(False))
        order = z3.And(order, actual == z3.And(earlier, z3.Not(holds)))
        earlier = z3.And(earlier, holds)
    same_steps = z3.BoolVal([message for _, message in steps] == [message for _, message in wanted])
    claims = {'decision': z3.Not(z3.And(order, accepted == earlier, same_steps))}
    claims.update({name: z3.And(accepted, z3.Not(needed)) for name, needed in never})
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
