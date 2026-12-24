import contextlib
import importlib.util
import io
import json
import sys
import time
import unittest
from pathlib import Path
from unittest.mock import patch


spec = importlib.util.spec_from_file_location('reader', Path(__file__).resolve().parents[1] / 'setup-instagram-discovery-reader.py')
reader = importlib.util.module_from_spec(spec)
spec.loader.exec_module(reader)


class DiscoveryReaderTest(unittest.TestCase):
    def grant(self, **extra):
        return dict({'app_id': '123', 'is_valid': True, 'type': 'USER', 'scopes': list(reader.SCOPES),
                     'expires_at': int(time.time()) + 3600}, **extra)

    def test_rejects_invalid_or_incomplete_grants(self):
        for changes in ({'app_id': '456'}, {'type': 'PAGE'}, {'is_valid': False},
                        {'scopes': ['instagram_basic']}, {'expires_at': 1}, {'data_access_expires_at': 1}):
            with self.subTest(changes=changes), self.assertRaises(ValueError):
                reader.verify_grant(self.grant(**changes), '123')

    def test_accepts_default_profile_scope_but_rejects_unrelated_grants(self):
        reader.verify_grant(self.grant(scopes=[*reader.SCOPES, 'public_profile', 'pages_show_list']), '123')
        for extra in ('pages_messaging', 'whatsapp_business_management', 'ads_management', 'ads_read'):
            with self.subTest(extra=extra), self.assertRaisesRegex(ValueError, 'additional permissions'):
                reader.verify_grant(self.grant(scopes=[*reader.SCOPES, extra]), '123')

    def verify(self, target, use_code=False):
        submitted = {'token': 'test-short', 'viewer': '456', 'version': 'v27.0', 'account': 'artist', 'app': '123'}
        if use_code:
            del submitted['token']
            submitted['code'] = 'test-authorization-code'
        def graph(base, endpoint, bearer, params):
            self.assertEqual(base, 'https://graph.facebook.com/v27.0')
            if endpoint == 'debug_token':
                self.assertEqual(bearer, '123|test-secret')
                return {'data': self.grant(expires_at=int(time.time()) + (3600 if params['input_token'] == 'test-short' else 30*86400))}
            if endpoint == 'oauth/access_token':
                if 'code' in params:
                    self.assertEqual(params['redirect_uri'], 'https://tdf-app.pages.dev/oauth/instagram/callback')
                    self.assertEqual(params['code'], 'test-authorization-code')
                    return {'access_token': 'test-short'}
                self.assertEqual(params['fb_exchange_token'], 'test-short')
                return {'access_token': 'test-long'}
            self.assertEqual((endpoint, bearer), ('456', 'test-long'))
            self.assertIn('business_discovery.username(artist)', params['fields'])
            return {'business_discovery': {'username': target, 'media': {'data': [{'id': 'post1'}]}}}
        output = io.StringIO()
        with patch.object(reader.subprocess, 'check_output', side_effect=['abcd', '["FACEBOOK_APP_ID=123","FACEBOOK_APP_SECRET=test-secret"]']), \
             patch.object(reader, 'graph', side_effect=graph), patch.object(sys, 'stdin', io.StringIO(json.dumps(submitted))), \
             contextlib.redirect_stdout(output):
            reader.verify_on_host()
        return json.loads(output.getvalue())

    def test_exchanges_and_checks_the_target(self):
        result = self.verify('artist')
        self.assertEqual((result['posts'], result['token']), (1, 'test-long'))

    def test_exchanges_authorization_code_using_registered_callback(self):
        self.assertEqual(self.verify('artist', use_code=True)['posts'], 1)

    def test_dedicated_app_uses_local_secret_and_stores_verified_token(self):
        args = ['setup', '--dedicated-app', '--app', '123', '--viewer', '456', '--version', 'v27.0',
                '--account', 'artist', '--environment', 'artist-28-instagram']
        verified = {'token': 'verified-long', 'posts': 3, 'expiresAt': None}
        with patch.object(sys, 'argv', args), patch.object(sys.stdin, 'isatty', return_value=True), \
             patch.object(reader.getpass, 'getpass', side_effect=['short-user-token', 'local-app-secret']), \
             patch.object(reader, 'verify_reader', return_value=verified) as verify, \
             patch.object(reader, 'verify_using_deployment') as production, \
             patch.object(reader.subprocess, 'run') as run, contextlib.redirect_stdout(io.StringIO()):
            reader.setup()
        production.assert_not_called()
        submitted, app, secret = verify.call_args.args
        self.assertEqual((submitted['token'], app, secret), ('short-user-token', '123', 'local-app-secret'))
        self.assertEqual(run.call_args.args[0][-2:], ['--env', 'artist-28-instagram'])
        self.assertEqual(run.call_args.kwargs['input'], 'verified-long')

    def test_refuses_another_artist(self):
        with self.assertRaisesRegex(ValueError, 'confirm this professional account'):
            self.verify('another-artist')
