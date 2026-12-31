from unittest import TestCase

from gnucash import GncNumeric, GUID, gnucash_core_c


class TestGUIDHash(TestCase):
    def test_hash_to_guint(self):
        a = GUID()
        b = GUID()
        text = "0123456789abcdef0123456789abcdef"
        self.assertTrue(gnucash_core_c.string_to_guid(text, a.instance))
        self.assertTrue(gnucash_core_c.string_to_guid(text, b.instance))
        self.assertTrue(a.equal(b))

        value = a.hash_to_guint()
        self.assertIsInstance(value, int)
        self.assertGreaterEqual(value, 0)
        self.assertLessEqual(value, 0xffffffff)
        self.assertEqual(value, b.hash_to_guint())
        self.assertEqual(value, gnucash_core_c.guid_hash_to_guint(a.instance))

    def test_hash_rejects_non_guid(self):
        numeric = GncNumeric(1)
        with self.assertRaises(TypeError):
            gnucash_core_c.guid_hash_to_guint(numeric.instance)

    def test_hash_table_equal(self):
        a = GUID()
        b = GUID()
        c = GUID()
        text = "0123456789abcdef0123456789abcdef"
        self.assertTrue(gnucash_core_c.string_to_guid(text, a.instance))
        self.assertTrue(gnucash_core_c.string_to_guid(text, b.instance))
        self.assertTrue(gnucash_core_c.string_to_guid(
            "1123456789abcdef0123456789abcdef", c.instance))
        self.assertTrue(a.equal(b))
        self.assertFalse(a.equal(c))

        self.assertTrue(a.g_hash_table_equal(b))
        self.assertFalse(a.g_hash_table_equal(c))
        self.assertTrue(gnucash_core_c.guid_g_hash_table_equal(
            a.instance, b.instance))
        self.assertFalse(gnucash_core_c.guid_g_hash_table_equal(
            a.instance, c.instance))

    def test_hash_table_equal_rejects_non_guid(self):
        guid = GUID()
        numeric = GncNumeric(1)
        with self.assertRaises(TypeError):
            gnucash_core_c.guid_g_hash_table_equal(
                numeric.instance, guid.instance)
        with self.assertRaises(TypeError):
            gnucash_core_c.guid_g_hash_table_equal(
                guid.instance, numeric.instance)

    def test_hash_table_factory_not_exposed_on_guid(self):
        self.assertFalse(hasattr(GUID, "hash_table_new"))
        self.assertTrue(callable(gnucash_core_c.guid_hash_table_new))
