#!/usr/bin/env python3
"""Read-only preflight for the fixed edge address in compose.production.yaml.

Run on the production host before the outbound network is recreated:

    ssh -i KEY root@HOST python3 - < ops/hetzner/check-edge-subnet.py

It lists the subnets Docker and the host routing table already use and says
whether the planned outbound subnet overlaps any of them. It changes nothing:
it only runs `docker network ls`, `docker network inspect` and `ip route`.
Exit status 0 means the subnet is free, 1 that it overlaps or could not be
checked.
"""
import ipaddress
import json
import subprocess
import sys

PROJECT = 'tdf-production'
SUBNET = '10.213.47.0/28'
EDGE_ADDRESS = '10.213.47.2'


def overlaps(planned, used):
    """The (owner, subnet) pairs that overlap the planned subnet."""
    network = ipaddress.ip_network(planned)
    found = []
    for owner, subnet in used:
        other = ipaddress.ip_network(subnet, strict=False)
        if other.version == network.version and other.overlaps(network):
            found.append((owner, subnet))
    return found


def others_in_use(own, docker, routes):
    """Subnets that stay in use once the project's own outbound network is replaced.

    A Docker bridge also appears as a host route, so a route equal to a Docker
    subnet is that network again, not a second user of the range.
    """
    bridged = {ipaddress.ip_network(subnet, strict=False) for _, subnet in docker}
    return [(owner, subnet) for owner, subnet in docker if owner != own] + [
        (owner, subnet) for owner, subnet in routes
        if ipaddress.ip_network(subnet, strict=False) not in bridged]


def run(*command):
    return subprocess.run(command, check=True, capture_output=True, text=True, timeout=30).stdout


def docker_subnets():
    names = run('docker', 'network', 'ls', '--format', '{{.Name}}').split()
    used = []
    for network in json.loads(run('docker', 'network', 'inspect', *names)) if names else []:
        for config in (network.get('IPAM') or {}).get('Config') or []:
            if config.get('Subnet'):
                used.append(('docker:' + network['Name'], config['Subnet']))
    return used


def route_subnets():
    used = []
    for line in run('ip', '-4', 'route', 'show').splitlines():
        fields = line.split()
        if fields and fields[0] != 'default' and '/' in fields[0]:
            device = fields[fields.index('dev') + 1] if 'dev' in fields else 'unknown'
            used.append(('route:' + device, fields[0]))
    return used


def main():
    try:
        docker, routes = docker_subnets(), route_subnets()
    except Exception:  # never print raw process output from the host
        print(json.dumps({'checked': False, 'free': False}))
        return 1
    own = 'docker:' + PROJECT + '_outbound'
    current = [subnet for owner, subnet in docker if owner == own]
    conflicts = overlaps(SUBNET, others_in_use(own, docker, routes))
    print(json.dumps({
        'checked': True,
        'plannedSubnet': SUBNET,
        'plannedEdgeAddress': EDGE_ADDRESS,
        'currentOutboundSubnets': current,
        'alreadyApplied': current == [SUBNET],
        'dockerSubnets': sorted(subnet for _, subnet in docker),
        'routeSubnets': sorted(subnet for _, subnet in routes),
        'conflicts': [{'owner': owner, 'subnet': subnet} for owner, subnet in conflicts],
        'free': not conflicts,
    }, indent=2))
    return 0 if not conflicts else 1


if __name__ == '__main__':
    sys.exit(main())
