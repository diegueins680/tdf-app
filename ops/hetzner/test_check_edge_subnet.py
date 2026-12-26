"""Unit checks for check-edge-subnet.py and its agreement with the compose file."""
import importlib.util
import re
import unittest
from pathlib import Path

HERE = Path(__file__).resolve().parent
SPEC = importlib.util.spec_from_file_location('check_edge_subnet', HERE / 'check-edge-subnet.py')
check = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(check)
OWN = 'docker:tdf-production_outbound'


class EdgeSubnetPreflight(unittest.TestCase):
    def test_constants_match_the_production_compose_file(self):
        compose = (HERE / 'compose.production.yaml').read_text()
        self.assertEqual(re.findall(r'- subnet: (\S+)', compose), [check.SUBNET])
        self.assertEqual(re.findall(r'ipv4_address: (\S+)', compose), [check.EDGE_ADDRESS])
        self.assertEqual(re.findall(r'DATAFAST_TRUSTED_PROXY_IPS: (\S+)', compose), [check.EDGE_ADDRESS])

    def test_overlap_is_found_in_either_direction_and_only_within_a_family(self):
        used = [('a', '172.18.0.0/16'), ('b', '10.0.0.0/8'), ('c', '10.213.47.8/29'),
                ('d', '10.213.48.0/24'), ('e', 'fd00::/8')]
        self.assertEqual(check.overlaps(check.SUBNET, used), [('b', '10.0.0.0/8'), ('c', '10.213.47.8/29')])

    def test_own_outbound_network_and_bridge_routes_are_not_conflicts(self):
        docker = [(OWN, '172.19.0.0/16'), ('docker:bridge', '172.17.0.0/16')]
        routes = [('route:br-1', '172.19.0.0/16'), ('route:docker0', '172.17.0.0/16'),
                  ('route:eth0', '10.213.0.0/16')]
        others = check.others_in_use(OWN, docker, routes)
        self.assertEqual(others, [('docker:bridge', '172.17.0.0/16'), ('route:eth0', '10.213.0.0/16')])
        self.assertEqual(check.overlaps(check.SUBNET, others), [('route:eth0', '10.213.0.0/16')])

    def test_reapplying_the_same_subnet_is_free(self):
        docker = [(OWN, check.SUBNET)]
        routes = [('route:br-1', check.SUBNET)]
        self.assertEqual(check.overlaps(check.SUBNET, check.others_in_use(OWN, docker, routes)), [])


if __name__ == '__main__':
    unittest.main()
