from unittest import TestCase

from gnucash.gnucash_core import GUID, GUIDString


class TestGUID(TestCase):

    def test_from_string(self):
        value = "0123456789abcdef0123456789abcdef"
        guid = GUID.from_string(value)
        self.assertIsInstance(guid, GUID)
        self.assertEqual(guid.to_string(), value)

    def test_from_string_uppercase(self):
        value = "0123456789ABCDEF0123456789ABCDEF"
        self.assertEqual(GUID.from_string(value).to_string(),
                         value.lower())

    def test_from_string_with_hyphens(self):
        value = "01234567-89ab-cdef-0123-456789abcdef"
        self.assertEqual(GUID.from_string(value).to_string(),
                         value.replace("-", ""))

    def test_from_string_invalid(self):
        for value in ("", "not-a-guid", "g" * 32,
                      "0" * 32 + "\x00invalid"):
            with self.subTest(value=value):
                with self.assertRaises(ValueError):
                    GUID.from_string(value)

    def test_from_string_invalid_type(self):
        with self.assertRaises(TypeError):
            GUID.from_string(None)

    def test_roundtrip(self):
        original = GUID()
        restored = GUID.from_string(original.to_string())
        self.assertEqual(restored.to_string(), original.to_string())


class TestGUIDString(TestCase):

    def test_from_string(self):
        value = "0123456789abcdef0123456789abcdef"
        guid = GUID()
        GUIDString(value, guid)
        self.assertEqual(guid.to_string(), value)

    def test_from_string_uppercase(self):
        value = "0123456789ABCDEF0123456789ABCDEF"
        guid = GUID()
        GUIDString(value, guid)
        self.assertEqual(guid.to_string(), value.lower())

    def test_from_string_with_hyphens(self):
        value = "01234567-89ab-cdef-0123-456789abcdef"
        guid = GUID()
        GUIDString(value, guid)
        self.assertEqual(guid.to_string(), value.replace("-", ""))

    def test_empty_string_preserves_guid(self):
        guid = GUID()
        original = guid.to_string()
        GUIDString("", guid)
        self.assertEqual(guid.to_string(), original)

    def test_roundtrip(self):
        original = GUID()
        restored = GUID()
        GUIDString(original.to_string(), restored)
        self.assertEqual(restored.to_string(), original.to_string())
