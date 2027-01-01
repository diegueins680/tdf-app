#!/usr/bin/env python3
"""Source-derived contract of moduleName in TDF.Auth.

The value ranges over the constructors of ModuleAccess, read from its
declaration in the same module. An unrecognized shape fails closed. What
callers do with the result are outside this contract.
"""
from pathlib import Path
import sys

sys.dont_write_bytecode = True
sys.path.insert(0, str(Path(__file__).resolve().parent/'lib'))
import function_contract as fc  # noqa: E402

CONTRACT = 'formal/system/auth-module-name-function.json'
SCRIPT = 'scripts/verify-auth-module-name.py'
SOURCE = 'tdf-hq/src/TDF/Auth.hs'
MUTATIONS = (
    ('changed-value-1',
     'moduleName ModuleCRM        = "CRM"\nmoduleName ModuleScheduling = "Scheduling"\nmoduleName ModulePackages   = "Packages"\nmoduleName ModuleInvoicing  = "Invoicing"\nmoduleName ModuleAdmin      = "Admin"\nmoduleName ModuleInternships = "Internships"\nmoduleName ModuleOps        = "Ops"\nmoduleName ModuleCatalog    = "Catalog"',
     'moduleName ModuleCRM        = "CRMx"\nmoduleName ModuleScheduling = "Scheduling"\nmoduleName ModulePackages   = "Packages"\nmoduleName ModuleInvoicing  = "Invoicing"\nmoduleName ModuleAdmin      = "Admin"\nmoduleName ModuleInternships = "Internships"\nmoduleName ModuleOps        = "Ops"\nmoduleName ModuleCatalog    = "Catalog"', 'value-1'),
    ('changed-value-2',
     'moduleName ModuleCRM        = "CRM"\nmoduleName ModuleScheduling = "Scheduling"\nmoduleName ModulePackages   = "Packages"\nmoduleName ModuleInvoicing  = "Invoicing"\nmoduleName ModuleAdmin      = "Admin"\nmoduleName ModuleInternships = "Internships"\nmoduleName ModuleOps        = "Ops"\nmoduleName ModuleCatalog    = "Catalog"',
     'moduleName ModuleCRM        = "CRM"\nmoduleName ModuleScheduling = "Schedulingx"\nmoduleName ModulePackages   = "Packages"\nmoduleName ModuleInvoicing  = "Invoicing"\nmoduleName ModuleAdmin      = "Admin"\nmoduleName ModuleInternships = "Internships"\nmoduleName ModuleOps        = "Ops"\nmoduleName ModuleCatalog    = "Catalog"', 'value-2'),
)


def build(m):
    """Negated claims and witnesses. The right-hand sides restate the contract, not the source."""
    import z3
    value = m.variable('value', 'ModuleAccess')
    found = m.call('moduleName', value)
    other = m.variable('other', 'ModuleAccess')
    other_found = m.call('moduleName', other)
    claims = {
        'value-1': z3.And(z3.Or(value.term == m.constructor('ModuleCRM')), z3.Not(found.term == z3.StringVal('CRM'))),
        'value-2': z3.And(z3.Or(value.term == m.constructor('ModuleScheduling')), z3.Not(found.term == z3.StringVal('Scheduling'))),
        'value-3': z3.And(z3.Or(value.term == m.constructor('ModulePackages')), z3.Not(found.term == z3.StringVal('Packages'))),
        'value-4': z3.And(z3.Or(value.term == m.constructor('ModuleInvoicing')), z3.Not(found.term == z3.StringVal('Invoicing'))),
        'value-5': z3.And(z3.Or(value.term == m.constructor('ModuleAdmin')), z3.Not(found.term == z3.StringVal('Admin'))),
        'value-6': z3.And(z3.Or(value.term == m.constructor('ModuleInternships')), z3.Not(found.term == z3.StringVal('Internships'))),
        'value-7': z3.And(z3.Or(value.term == m.constructor('ModuleOps')), z3.Not(found.term == z3.StringVal('Ops'))),
        'value-8': z3.And(z3.Or(value.term == m.constructor('ModuleCatalog')), z3.Not(found.term == z3.StringVal('Catalog'))),
        'distinct-texts': z3.And(value.term != other.term, fc.hs.identical(found, other_found)),
    }
    witnesses = {
        'module-crm': z3.And(value.term == m.constructor('ModuleCRM'), found.term == z3.StringVal('CRM')),
        'module-scheduling': z3.And(value.term == m.constructor('ModuleScheduling'), found.term == z3.StringVal('Scheduling')),
        'module-packages': z3.And(value.term == m.constructor('ModulePackages'), found.term == z3.StringVal('Packages')),
    }
    return claims, witnesses


GENERATE = fc.problems(build, MUTATIONS)


def problems(sources):
    return GENERATE(sources[SOURCE])


if __name__ == '__main__':
    sys.exit(fc.main(__doc__, CONTRACT, SCRIPT, 'ALL', problems))
