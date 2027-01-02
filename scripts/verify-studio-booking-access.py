#!/usr/bin/env python3
"""Source-derived contract of hasStudioBookingAccess and canAccessBooking in TDF.Server.

The two definitions are read whole from the source: the first as a test that
any role of a written list is among the roles of the user, the second as
alternatives of that test and of the two comparisons of a stored identity with
the party of the user; any other shape stops the suite, and so does a module
that defines or imports otherwise any, elem or the fields read, or that imports
the Prelude explicitly. Membership of each role in the list is an independent
Boolean; the party of the user and the stored customer and engineer range over
the signed 64-bit integers, the last two optional. An unrecognized shape fails
closed. How a user is loaded, admission to the Scheduling module, the database
filters built by bookingScopeFilters, and the routes that call the predicates
are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/studio-booking-access-function.json'
SCRIPT = 'scripts/verify-studio-booking-access.py'
SOURCE = 'tdf-hq/src/TDF/Server.hs'
MUTATIONS = (
    ('engineer-role-opens-the-calendar',
     'hasStudioBookingAccess user = any (`elem` auRoles user) [Admin, Manager, StudioManager, Reception]',
     'hasStudioBookingAccess user = any (`elem` auRoles user) [Admin, Manager, StudioManager, Reception, Engineer]', 'studio-booking-access'),
    ('reception-loses-the-calendar',
     'hasStudioBookingAccess user = any (`elem` auRoles user) [Admin, Manager, StudioManager, Reception]',
     'hasStudioBookingAccess user = any (`elem` auRoles user) [Admin, Manager, StudioManager]', 'studio-booking-access'),
    ('assigned-engineer-loses-the-booking',
     '  || bookingPartyId booking == Just (auPartyId user)\n  || bookingEngineerPartyId booking == Just (auPartyId user)\n',
     '  || bookingPartyId booking == Just (auPartyId user)\n', 'booking-access'),
    ('customer-loses-the-booking',
     'canAccessBooking user booking = hasStudioBookingAccess user\n  || bookingPartyId booking == Just (auPartyId user)\n',
     'canAccessBooking user booking = hasStudioBookingAccess user\n', 'booking-access'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    import re
    hs = fc.hs
    text = m.text

    def body(name, signature, arguments):
        """The whole definition of `name`, on one line, after its head; anything else stops the suite.

        The definition runs to the next line that starts a declaration, through blank lines.
        """
        blocks = re.findall(r'(?m)^' + name + r' :: ([^\n]+)\n(\S[^\n]*(?:\n(?:[ \t][^\n]*)?)*)', text)
        if len(blocks) != 1 or len(re.findall(r'(?m)^' + name + r"\b(?!')", text)) != 2:
            raise hs.Unsupported('Expected one complete definition of ' + name)
        written, definition = blocks[0]
        normalized = ' '.join(definition.split())
        head = name + ' ' + arguments + ' = '
        if written != signature or not normalized.startswith(head):
            raise hs.Unsupported('Unsupported signature or arguments of ' + name)
        return normalized[len(head):]

    # The names the two definitions call must be the expected ones: any and elem from the Prelude,
    # auRoles and auPartyId the fields of AuthedUser imported from TDF.Auth, and bookingPartyId and
    # bookingEngineerPartyId the fields of Booking from TDF.Models. None is defined in the module or
    # named by another import, and the Prelude is imported whole, so ||, == and Just are its own.
    imports = [' '.join(block.split()) for block in re.split(r'\n(?=\S)', text) if block.startswith('import')]
    word = lambda name: r"(?<![A-Za-z0-9_'.])" + name + r"(?![A-Za-z0-9_'])"
    special = ('any', 'elem', 'auRoles', 'auPartyId', 'bookingPartyId', 'bookingEngineerPartyId')
    user_type = [block for block in imports if re.search(word('AuthedUser'), block)]
    if any(re.search(word(name), block) for name in special for block in imports) \
            or re.search(r"(?m)^(?:" + '|'.join(special) + r")\b(?!')", text) \
            or len(user_type) != 1 or not re.match(r'import TDF\.Auth \( AuthedUser\(\.\.\) [,)]', user_type[0]) \
            or 'import TDF.Models' not in imports or any(re.search(word('Prelude'), block) for block in imports):
        raise hs.Unsupported('any, elem and the fields of AuthedUser and Booking must be the expected ones')

    # What the two predicates read: whether each role is in the role list (independently for each
    # role), the party of the user, and the stored customer and assigned engineer of the booking,
    # each absent or a party. Parties are 64-bit keys.
    party, customer, engineer = z3.Int('party'), z3.Int('customer'), z3.Int('engineer')
    has_customer, has_engineer = z3.Bool('has_customer'), z3.Bool('has_engineer')
    m.constraints += [key >= -2**63 for key in (party, customer, engineer)]
    m.constraints += [key <= 2**63 - 1 for key in (party, customer, engineer)]
    roles = {}
    role = lambda name: roles.setdefault(name, z3.Bool('role_' + name))

    written = body('hasStudioBookingAccess', 'AuthedUser -> Bool', 'user')
    listed = re.fullmatch(r'any \(`elem` auRoles user\) \[([A-Z]\w*(?:, [A-Z]\w*)*)\]', written)
    if not listed or len(set(listed.group(1).split(', '))) != len(listed.group(1).split(', ')):
        raise hs.Unsupported('Unsupported role list of hasStudioBookingAccess')
    studio = z3.Or(*[role(name) for name in listed.group(1).split(', ')])

    atoms = {'hasStudioBookingAccess user': studio,
             'bookingPartyId booking == Just (auPartyId user)': z3.And(has_customer, customer == party),
             'bookingEngineerPartyId booking == Just (auPartyId user)': z3.And(has_engineer, engineer == party)}
    parts = body('canAccessBooking', 'AuthedUser -> Booking -> Bool', 'user booking').split(' || ')
    if len(set(parts)) != len(parts) or any(part not in atoms for part in parts):
        raise hs.Unsupported('canAccessBooking must be alternatives of the staff test and the two stored identities')
    booking = z3.Or(*[atoms[part] for part in parts])

    staff = z3.Or(*[role(name) for name in ('Admin', 'Manager', 'StudioManager', 'Reception')])
    other = [role(name) for name in ('Engineer', 'Customer', 'Artist', 'Teacher', 'Producer', 'Webmaster')]
    own = z3.Or(z3.And(has_customer, customer == party), z3.And(has_engineer, engineer == party))
    claims = {
        'studio-booking-access': z3.Xor(studio, staff),
        'booking-access': z3.Xor(booking, z3.Or(staff, own)),
        'other-roles-do-not-open-the-calendar': z3.And(studio, z3.Not(staff), z3.Or(*other)),
        'no-access-to-the-booking-of-another-party': z3.And(booking, z3.Not(staff), z3.Not(own)),
        'no-access-to-an-unassigned-booking-without-a-staff-role':
            z3.And(booking, z3.Not(staff), z3.Not(has_customer), z3.Not(has_engineer)),
    }
    witnesses = {
        'reception-sees-any-booking': z3.And(role('Reception'), has_customer, customer != party, z3.Not(has_engineer), booking),
        'customer-sees-the-own-booking': z3.And(z3.Not(staff), party == 7, has_customer, customer == 7, booking),
        'engineer-sees-the-assigned-booking': z3.And(z3.Not(staff), party == 7, has_customer, customer == 8,
                                                     has_engineer, engineer == 7, booking),
        'engineer-role-alone-is-refused': z3.And(z3.Not(staff), other[0], party == 7, has_customer, customer == 8,
                                                 has_engineer, engineer == 9, z3.Not(booking), z3.Not(studio)),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
