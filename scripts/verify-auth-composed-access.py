#!/usr/bin/env python3
"""Source-derived contract of hasOperationsAccess and hasAiToolingAccess and hasSocialSyncAccess and hasSocialInboxAccess in TDF.Auth.

The definitions of the four predicates and of the three they are built from
(hasValidAuthPartyId, hasCoherentRoleGrants, hasStrictAdminAccess,
hasModuleAccess) are read whole from the source as conjunctions and
disjunctions of named tests; any other shape stops the suite. The party
identifier ranges over the signed 64-bit integers; membership of each role in
the list and of each module in the set are independent Booleans; whether the
roles are unique and whether all are in the strict scope are Booleans the
claims hold for either way. An unrecognized shape fails closed. How a user and
its modules are loaded, the role list type and rolesAreUnique (covered by AUTH-
PREDICATE-STRICT-ADMIN-001), and the routes that call the predicates are
outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/auth-composed-access-function.json'
SCRIPT = 'scripts/verify-auth-composed-access.py'
SOURCE = 'tdf-hq/src/TDF/Auth.hs'
MUTATIONS = (
    ('inbox-without-the-crm-module',
     '    && hasModuleAccess ModuleCRM user\n',
     '', 'inbox-needs-the-crm-module'),
    ('customer-reads-the-inbox',
     '      , Webmaster\n      ]',
     '      , Webmaster\n      , Customer\n      ]', 'inbox-needs-a-staff-role'),
    ('sync-without-strict-administrator',
     '  hasStrictAdminAccess user\n    && hasModuleAccess ModuleAdmin user\n    && hasCoherentRoleGrants user',
     '  hasModuleAccess ModuleAdmin user\n    && hasCoherentRoleGrants user', 'sync-needs-the-admin-role-and-module'),
    ('operations-for-crm',
     '  hasModuleAccess ModuleOps user || hasModuleAccess ModuleAdmin user',
     '  hasModuleAccess ModuleOps user || hasModuleAccess ModuleCRM user', 'operations-access'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = m.text
    m.kind('ModuleAccess')

    def body(name, signature, arguments):
        """The whole definition of `name`, on one line, after its head; anything else stops the suite.

        The definition runs to the next line that starts a declaration, through blank lines.
        """
        blocks = re.findall(r'(?m)^' + name + r' :: ([^\n]+)\n(\S[^\n]*(?:\n(?:[ \t][^\n]*)?)*)', text)
        if len(blocks) != 1 or len(re.findall(r'(?m)^' + name + r"\b(?!')", text)) != 2:
            raise hs.Unsupported('Expected one complete definition of ' + name)
        written, definition = blocks[0]
        normalized = ' '.join(definition.split())
        head = name + (' ' + arguments if arguments else '') + ' = '
        if written != signature or not normalized.startswith(head):
            raise hs.Unsupported('Unsupported signature or arguments of ' + name)
        return normalized[len(head):]

    def boolean(expression, atoms):
        """Conjunctions and disjunctions of the given atoms; && binds tighter than ||, and nothing else is read."""
        if '||' in expression:
            return z3.Or(*[boolean(part.strip(), atoms) for part in expression.split('||')])
        if '&&' in expression:
            return z3.And(*[boolean(part.strip(), atoms) for part in expression.split('&&')])
        if expression in atoms:
            return atoms[expression]
        raise hs.Unsupported('Unsupported Boolean expression: ' + expression)

    # What the predicates read of a user. The party identifier is a 64-bit key. Whether the role list
    # has no repeated role, and whether every role is in the strict administrator scope, are left open:
    # the claims hold whatever they are. A role is in the list or not, and a module in the set or not,
    # independently for each constructor.
    # The names the predicates call must be the library ones: fromSqlKey from Database.Persist.Sql,
    # Set from Data.Set, and any and all from the Prelude. None is defined or imported otherwise.
    imports = [block for block in re.split(r'\n(?=\S)', text) if block.startswith('import')]
    naming = lambda word: [block for block in imports if re.search(r"(?<![A-Za-z0-9_'.])" + word + r"(?![A-Za-z0-9_'])", block)]
    keyed = naming('fromSqlKey')
    if len(keyed) != 1 or not re.match(r'import +Database\.Persist\.Sql +\(', keyed[0]) or naming('any') or naming('all') \
            or re.search(r"(?m)^(?:fromSqlKey|any|all)\b(?!')", text) \
            or [' '.join(block.split()) for block in imports if re.search(r'\bas +Set\b', block)] != ['import qualified Data.Set as Set']:
        raise hs.Unsupported('fromSqlKey, Set, any and all must be the library ones')
    party = z3.Int('party')
    m.constraints += [party >= -2**63, party <= 2**63 - 1]
    unique, scoped = z3.Bool('roles_unique'), z3.Bool('roles_in_strict_scope')
    grant = {name: z3.Bool('grant_' + name) for name in m.types['ModuleAccess']}
    roles = {}
    role = lambda name: roles.setdefault(name, z3.Bool('role_' + name))
    if body('hasValidAuthPartyId', 'AuthedUser -> Bool', 'AuthedUser{..}') != 'fromSqlKey auPartyId > 0':
        raise hs.Unsupported('Unsupported identity predicate')
    valid = party > 0
    coherent = boolean(body('hasCoherentRoleGrants', 'AuthedUser -> Bool', 'user@AuthedUser{..}'),
                       {'hasValidAuthPartyId user': valid, 'rolesAreUnique auRoles': unique})
    strict = boolean(body('hasStrictAdminAccess', 'AuthedUser -> Bool', 'user@AuthedUser{..}'),
                     {'Admin `elem` auRoles': role('Admin'), 'all isStrictAdminRoleScope auRoles': scoped,
                      'hasCoherentRoleGrants user': coherent})
    access = body('hasModuleAccess', 'ModuleAccess -> AuthedUser -> Bool', 'moduleTag user@AuthedUser{..}')
    module = lambda name: boolean(access, {'hasCoherentRoleGrants user': coherent,
                                           'moduleTag `Set.member` auModules': grant[name]})
    modules = {'hasModuleAccess %s user' % name: module(name) for name in grant}
    operations = boolean(body('hasOperationsAccess', 'AuthedUser -> Bool', 'user'), modules)
    if body('hasAiToolingAccess', 'AuthedUser -> Bool', '') != 'hasOperationsAccess':
        raise hs.Unsupported('hasAiToolingAccess must be hasOperationsAccess')
    tooling = operations
    sync = boolean(body('hasSocialSyncAccess', 'AuthedUser -> Bool', 'user'),
                   {**modules, 'hasStrictAdminAccess user': strict, 'hasCoherentRoleGrants user': coherent})
    written = body('hasSocialInboxAccess', 'AuthedUser -> Bool', 'user@AuthedUser{..}')
    listed = re.fullmatch(r'(.+) && any \(`elem` auRoles\) \[ ([A-Z]\w*(?: , [A-Z]\w*)*) \]', written)
    if not listed or len(set(listed.group(2).split(' , '))) != len(listed.group(2).split(' , ')):
        raise hs.Unsupported('Unsupported role list of hasSocialInboxAccess')
    # `&&` binds tighter than `||`: with an `||` before it the role test would join only the last part.
    if '||' in listed.group(1):
        raise hs.Unsupported('The tests before the role list of hasSocialInboxAccess must all be joined by &&')
    inbox = z3.And(boolean(listed.group(1), {**modules, 'hasCoherentRoleGrants user': coherent}),
                   z3.Or(*[role(name) for name in listed.group(2).split(' , ')]))

    staff = z3.Or(*[role(name) for name in ('Admin', 'Manager', 'StudioManager', 'Reception', 'LiveSessionsProducer', 'Producer', 'AandR', 'Webmaster')])
    sound = z3.And(party > 0, unique)
    any_access = z3.Or(operations, tooling, sync, inbox)
    claims = {
        'operations-access': z3.Xor(operations, z3.And(sound, z3.Or(grant['ModuleOps'], grant['ModuleAdmin']))),
        'ai-tooling-access': z3.Xor(tooling, z3.And(sound, z3.Or(grant['ModuleOps'], grant['ModuleAdmin']))),
        'social-sync-access': z3.Xor(sync, z3.And(sound, role('Admin'), scoped, grant['ModuleAdmin'])),
        'social-inbox-access': z3.Xor(inbox, z3.And(sound, grant['ModuleCRM'], staff)),
        'no-access-without-a-valid-party': z3.And(any_access, party <= 0),
        'no-access-with-repeated-roles': z3.And(any_access, z3.Not(unique)),
        'inbox-needs-a-staff-role': z3.And(inbox, z3.Not(staff)),
        'inbox-needs-the-crm-module': z3.And(inbox, z3.Not(grant['ModuleCRM'])),
        'sync-needs-the-admin-role-and-module': z3.And(sync, z3.Not(z3.And(role('Admin'), grant['ModuleAdmin']))),
    }
    witnesses = {
        'operator': z3.And(party == 7, unique, grant['ModuleOps'], z3.Not(grant['ModuleAdmin']), operations, tooling),
        'reception-reads-the-inbox': z3.And(party == 7, unique, grant['ModuleCRM'], role('Reception'), inbox),
        'crm-module-alone-is-refused': z3.And(party == 7, unique, grant['ModuleCRM'], z3.Not(staff), z3.Not(inbox)),
        'administrator-syncs': z3.And(party == 7, unique, role('Admin'), scoped, grant['ModuleAdmin'], sync),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
