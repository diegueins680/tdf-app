#!/usr/bin/env python3
"""Source-derived contract of isDatafastPaymentSuccess in TDF.Commerce.DatafastStatus.

The definition is read whole from the source as a case of the environment with
one branch for production and one for the sandbox, each an equality of the
trimmed code with a written code or its membership in a written list of codes;
any other shape stops the suite, and so does a module where Checkout is not the
checkout store or where elem or the Prelude is imported or defined otherwise.
The result code ranges over the texts; trimming is the one of Data.Text. An
unrecognized shape fails closed. The request that reads the result from
Datafast, the environment setting, and the routes that call the test are
outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/datafast-payment-success-function.json'
SCRIPT = 'scripts/verify-datafast-payment-success.py'
SOURCE = 'tdf-hq/src/TDF/Commerce/DatafastStatus.hs'
MUTATIONS = (
    ('test-approval-paid-in-production',
     '    Checkout.CheckoutProduction -> code == "000.000.000"\n',
     '    Checkout.CheckoutProduction -> code `elem` ["000.000.000", "000.100.110"]\n', 'a-test-approval-is-not-paid-in-production'),
    ('production-code-paid-in-sandbox',
     '    Checkout.CheckoutSandbox -> code `elem` ["000.100.110", "000.100.112"]\n',
     '    Checkout.CheckoutSandbox -> code `elem` ["000.100.110", "000.100.112", "000.000.000"]\n', 'the-production-code-is-not-paid-in-sandbox'),
    ('second-approval-refused-in-sandbox',
     '    Checkout.CheckoutSandbox -> code `elem` ["000.100.110", "000.100.112"]\n',
     '    Checkout.CheckoutSandbox -> code == "000.100.110"\n', 'sandbox-success'),
    ('pending-paid-in-sandbox',
     '    Checkout.CheckoutSandbox -> code `elem` ["000.100.110", "000.100.112"]\n',
     '    Checkout.CheckoutSandbox -> code `elem` ["000.100.110", "000.100.112", "000.200.100"]\n', 'a-pending-result-is-not-paid'),
    ('branches-exchanged',
     '    Checkout.CheckoutProduction -> code == "000.000.000"\n    Checkout.CheckoutSandbox -> code `elem` ["000.100.110", "000.100.112"]\n',
     '    Checkout.CheckoutProduction -> code `elem` ["000.100.110", "000.100.112"]\n    Checkout.CheckoutSandbox -> code == "000.000.000"\n', 'production-success'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = hs.strip_comments(m.text)
    NAME = 'isDatafastPaymentSuccess'
    head = NAME + ' :: Checkout.CheckoutEnvironment -> Text -> Bool\n' + NAME + ' environment rawCode =\n'
    if text.count(head) != 1 or len(re.findall(r'(?m)^' + NAME + r"\b(?!')", text)) != 2:
        raise hs.Unsupported('Expected one signature and one clause of ' + NAME)
    rest = text.split(head)[1]
    following = re.search(r'\n(?=\S)', rest)
    lines = [' '.join(line.split()) for line in (rest[:following.start()] if following else rest).rstrip('\n').split('\n')]
    # The definition runs to the next declaration: a case of the environment with one branch for each
    # of the two environments, over the trimmed code. Anything else, also a blank line, stops the suite.
    if len(lines) != 5 or lines[0] != 'case environment of' or lines[3:] != ['where', 'code = T.strip rawCode']:
        raise hs.Unsupported('Expected a case of the environment with two branches over the trimmed code')
    # The names read must be the expected ones: Checkout the checkout store, T Data.Text (which the
    # translator checks), elem and the operators those of the Prelude, and no local code or elem.
    imports = [' '.join(block.split()) for block in re.split(r'\n(?=\S)', text) if block.startswith('import')]
    word = lambda name: r"(?<![A-Za-z0-9_'.])" + name + r"(?![A-Za-z0-9_'])"
    if [block for block in imports if re.search(r'\bas Checkout\b', block)] != ['import qualified TDF.Commerce.CheckoutStore as Checkout'] \
            or any(re.search(word(name), block) for name in ('elem', 'code', 'Prelude') for block in imports) \
            or re.search(r"(?m)^(?:elem|code)\b(?!')", text) \
            or re.search(r'\{-#\s*LANGUAGE\b[^#]*\b(?:RebindableSyntax|OverloadedLists)\b[^#]*#-\}', m.source):
        raise hs.Unsupported('Checkout, elem and the operators must be the expected ones')
    raw = m.text_input('rawCode')
    code = hs.lower('T.strip rawCode', {**m.names, 'rawCode': raw})
    scope = {**m.names, 'code': code}
    branches = {}
    for line in lines[1:3]:
        branch = re.fullmatch(r'Checkout\.(CheckoutProduction|CheckoutSandbox) -> '
                              r'(code == "[0-9.]+"|code `elem` \["[0-9.]+"(?:, "[0-9.]+")*\])', line)
        if branch is None or branch.group(1) in branches:
            raise hs.Unsupported('Unsupported branch: ' + line)
        branches[branch.group(1)] = hs.lower(branch.group(2), scope).term
    production = z3.Bool('production')
    success = z3.If(production, branches['CheckoutProduction'], branches['CheckoutSandbox'])

    def holds(expression, **names):
        return hs.lower(expression, {**m.names, 'code': code, 'rawCode': raw, **names}).term
    live = holds('code == "000.000.000"')
    test = z3.Or(holds('code == "000.100.110"'), holds('code == "000.100.112"'))
    claims = {
        'production-success': z3.And(production, z3.Xor(success, live)),
        'sandbox-success': z3.And(z3.Not(production), z3.Xor(success, test)),
        'a-test-approval-is-not-paid-in-production': z3.And(production, success, test),
        'the-production-code-is-not-paid-in-sandbox': z3.And(z3.Not(production), success, live),
        'no-other-code-is-paid': z3.And(success, z3.Not(live), z3.Not(test)),
        'a-pending-result-is-not-paid': z3.And(success, z3.Or(holds('code == "000.200.100"'), holds('code == "000.200.000"'))),
        'the-exact-production-code-is-paid': z3.And(production, holds('rawCode == "000.000.000"'), z3.Not(success)),
        'the-exact-test-approvals-are-paid-in-sandbox':
            z3.And(z3.Not(production), z3.Or(holds('rawCode == "000.100.110"'), holds('rawCode == "000.100.112"')), z3.Not(success)),
    }
    witnesses = {
        'production-payment': z3.And(production, holds('rawCode == "000.000.000"'), success),
        'production-payment-with-spaces-around': z3.And(production, holds('rawCode == " 000.000.000 "'), success),
        'sandbox-first-approval': z3.And(z3.Not(production), holds('rawCode == "000.100.110"'), success),
        'sandbox-second-approval': z3.And(z3.Not(production), holds('rawCode == "000.100.112"'), success),
        'test-approval-refused-in-production': z3.And(production, holds('rawCode == "000.100.110"'), z3.Not(success)),
        'other-test-range-code-refused-in-sandbox': z3.And(z3.Not(production), holds('rawCode == "000.100.111"'), z3.Not(success)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
