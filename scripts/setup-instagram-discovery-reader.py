#!/usr/bin/env python3
"""Verify an operator-approved Facebook User grant and store the artist reader."""
import argparse
import getpass
import json
import re
import shlex
import subprocess
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path


SCOPES = {"instagram_basic", "instagram_manage_insights", "pages_read_engagement"}


class Direct(urllib.request.HTTPRedirectHandler):
    def redirect_request(self, *args):
        return None


def graph(base, path, bearer, params):
    opener = urllib.request.build_opener(urllib.request.ProxyHandler({}), Direct())
    url = base + '/' + path + '?' + urllib.parse.urlencode(params)
    req = urllib.request.Request(url, headers={'Authorization': 'Bearer ' + bearer})
    try:
        with opener.open(req, timeout=25) as response:
            return json.load(response)
    except urllib.error.HTTPError as error:
        try:
            code = json.loads(error.read()).get('error', {}).get('code')
        except (ValueError, AttributeError):
            code = None
        raise ValueError(f'Meta declined {path} (HTTP {error.code}, Graph {code if type(code) is int else "unknown"}).') from None


def verify_grant(data, app):
    if not data.get('is_valid') or str(data.get('app_id')) != app or data.get('type') != 'USER':
        raise ValueError('Use a valid Facebook User token issued to the selected TDF app.')
    granted = set(data.get('scopes') or [])
    missing = SCOPES - granted
    if missing:
        raise ValueError('Facebook authorization is missing ' + ', '.join(sorted(missing)))
    # Meta adds Page enumeration as a dependency in Facebook Login for Business.
    extra = granted - SCOPES - {'public_profile', 'pages_show_list'}
    if extra:
        raise ValueError('This reader grant includes additional permissions: ' + ', '.join(sorted(extra)))
    for name in ('expires_at', 'data_access_expires_at'):
        if data.get(name) and data[name] <= time.time():
            raise ValueError('Facebook authorization expired. Generate a new grant.')


def verify_on_host():
    submitted = json.load(sys.stdin)
    docker = ['docker', '--host', 'unix:///var/run/docker.sock']
    cid = subprocess.check_output(docker + ['ps', '--filter', 'label=com.docker.compose.project=tdf-production',
        '--filter', 'label=com.docker.compose.service=api', '--format', '{{.ID}}'], text=True).strip()
    if not re.fullmatch(r'[0-9a-f]+', cid):
        raise ValueError('Expected one deployed TDF API.')
    source = subprocess.check_output(docker + ['inspect', '-f', '{{json .Config.Env}}', cid], text=True)
    env = dict(s.split('=', 1) for s in json.loads(source) if '=' in s)
    app = env.get('FACEBOOK_APP_ID') or env.get('META_APP_ID')
    secret = env.get('FACEBOOK_APP_SECRET') or env.get('META_APP_SECRET')
    if app != submitted['app'] or not secret:
        raise ValueError('Deployed TDF Facebook application does not match.')
    json.dump(verify_reader(submitted, app, secret), sys.stdout)


def verify_reader(submitted, app, secret):
    actor, version, account = (submitted[k] for k in ('viewer', 'version', 'account'))
    token = submitted.get('token')
    if not (re.fullmatch(r'v[0-9]+\.0', version) and re.fullmatch(r'[0-9]+', actor)
            and re.fullmatch(r'[a-zA-Z0-9_.]{1,30}', account)):
        raise ValueError('Invalid reader configuration.')
    base = 'https://graph.facebook.com/' + version
    def inspect(value):
        data = graph(base, 'debug_token', app + '|' + secret, {'input_token': value})['data']
        verify_grant(data, app)
        return data
    if not token and submitted.get('code'):
        token = graph(base, 'oauth/access_token', app + '|' + secret, {
            'client_id': app, 'client_secret': secret, 'code': submitted['code'],
            'redirect_uri': 'https://tdf-app.pages.dev/oauth/instagram/callback'
        })['access_token']
    if not token:
        raise ValueError('Missing Facebook authorization.')
    short = inspect(token)
    if (short.get('expires_at') or 0) - time.time() < 7 * 86400:
        token = graph(base, 'oauth/access_token', app + '|' + secret,
                      {'grant_type': 'fb_exchange_token', 'client_id': app, 'client_secret': secret,
                       'fb_exchange_token': token})['access_token']
    verified = inspect(token)
    fields = 'business_discovery.username(' + account + '){username,media.limit(50){id,caption,permalink,timestamp,like_count,comments_count}}'
    target = graph(base, actor, token, {'fields': fields}).get('business_discovery') or {}
    rows = (target.get('media') or {}).get('data')
    if target.get('username', '').lower() != account.lower() or not isinstance(rows, list):
        raise ValueError('Meta could not confirm this professional account and its published media.')
    return {'token': token, 'posts': len(rows), 'expiresAt': verified.get('expires_at')}


def verify_using_deployment(submitted):
    from production_access import DEFAULT_HOST, DEFAULT_KEY
    program = Path(__file__).read_text()
    cmd = ['ssh', '-o', 'BatchMode=yes', '-o', 'IdentitiesOnly=yes', '-o', 'StrictHostKeyChecking=yes',
           '-o', 'ConnectTimeout=10', '-i', str(DEFAULT_KEY), DEFAULT_HOST,
           'python3 -c ' + shlex.quote(program) + ' --verify-on-host']
    result = subprocess.run(cmd, input=json.dumps(submitted), text=True,
                            stdout=subprocess.PIPE, timeout=150)
    if result.returncode:
        raise ValueError('Verification stopped before storing the credential.')
    return json.loads(result.stdout)


def setup():
    parser = argparse.ArgumentParser(description=__doc__)
    for key in ('app', 'viewer', 'version', 'account', 'environment'):
        parser.add_argument('--' + key, required=True)
    parser.add_argument('--dedicated-app', action='store_true',
                        help='Use the separate reader app secret via a hidden local prompt.')
    args = parser.parse_args()
    repo = 'diegueins680/tdf-app'
    if not sys.stdin.isatty():
        raise ValueError('Open the setup in a local Terminal for hidden input.')
    token = getpass.getpass('Paste the Facebook User token from the TDF app (hidden), then press Return: ').strip()
    if not token or not token.isascii() or any(c.isspace() for c in token):
        raise ValueError('No valid token was entered.')
    submitted = dict(vars(args), token=token)
    if args.dedicated_app:
        secret = getpass.getpass('Dedicated reader app secret (hidden): ').strip()
        if not secret:
            raise ValueError('Missing reader app secret.')
        verified = verify_reader(submitted, args.app, secret)
    else:
        verified = verify_using_deployment(submitted)
    subprocess.run(['gh','secret','set','INSTAGRAM_READ_TOKEN','--repo',repo,'--env',args.environment],
                   input=verified['token'], text=True, check=True, timeout=45)
    print(f"Verified @{args.account}: {verified['posts']} public posts observed; no imports submitted.")
    print('Verified reader stored in GitHub environment ' + args.environment + '.')
    if verified['expiresAt']:
        print('Token expiration (UTC): ' + time.strftime('%Y-%m-%d %H:%M', time.gmtime(verified['expiresAt'])))


if __name__ == '__main__':
    try:
        if sys.argv[1:] == ['--verify-on-host']:
            if sys.stdout.isatty():
                raise ValueError('Private verification requires a pipe.')
            verify_on_host()
        else:
            setup()
    except (ValueError, KeyboardInterrupt, EOFError) as error:
        print(str(error) if isinstance(error, ValueError) else 'Setup cancelled.', file=sys.stderr)
        sys.exit(1)
    except Exception:
        print('Reader setup failed. Check the connection and TDF app configuration.', file=sys.stderr)
        sys.exit(1)
