import json
import unittest
from unittest.mock import Mock, patch
from providers import Providers, ProviderError
from domain import Denied


class InstagramCollaborators(unittest.TestCase):
    def publish(self, settings):
        provider = Providers(Mock(), Mock(), {})
        provider.effect_guard = Mock()
        provider.token = Mock(return_value='test')
        piece = dict(settings=json.dumps(settings), platform='instagram',
                     format='post', copy='Flyer', destination='')
        provider.publish(piece, {'external_id': 'studio'}, 'https://example.org/flyer.jpg')

    def test_container_creation(self):
        for settings in ({}, {'collaborators': ['banda.ejemplo']}):
            with self.subTest(settings=settings), patch('providers.request', side_effect=ProviderError('stop')) as request:
                with self.assertRaises(ProviderError):
                    self.publish(settings)
                request.assert_called_once()
                self.assertEqual(request.call_args.args[2], dict(caption='Flyer', image_url='https://example.org/flyer.jpg', **settings))

    def test_invalid_handle_stops_before_container_creation(self):
        with patch('providers.request') as request, self.assertRaises(Denied):
            self.publish({'collaborators': ['@banda.ejemplo']})
        request.assert_not_called()
