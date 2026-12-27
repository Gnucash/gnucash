from unittest import main

from gnucash import Book, Account, Split, Transaction
from gnucash.gnucash_core import GUID
from unittest_support import *

from test_book import BookSession

class SplitSession(BookSession):
    def setUp(self):

        BookSession.setUp(self)
        self.split = Split(self.book)

    def tearDown(self):
        pass

class TestSplit(SplitSession):
    def test_lookup(self):
        guid = self.split.GetGUID()
        found = Split.Lookup(guid, self.book)
        self.assertTrue( found.GetGUID().equal(guid) )
        # Lookup must not pass self.split as an extra argument:
        found = self.split.Lookup(guid, self.book)
        self.assertTrue( found.GetGUID().equal(guid) )
        self.assertIsNone( Split.Lookup(GUID(), self.book) )

    def test_memo(self):
        MEMO = "cookie monster"
        self.assertEqual( '', self.split.GetMemo() )
        self.split.SetMemo(MEMO)
        self.assertEqual( MEMO, self.split.GetMemo() )

    def test_online_id(self):
        FITID = "20240131-0001-1234567890"
        # Unset online_id reads back as None (no KVP slot present).
        self.assertEqual( None, self.split.GetOnlineID() )
        self.assertFalse( self.split.HasOnlineID() )
        self.split.SetOnlineID(FITID)
        self.assertEqual( FITID, self.split.GetOnlineID() )
        self.assertTrue( self.split.HasOnlineID() )
        # Passing "" (or None) clears it.
        self.split.SetOnlineID("")
        self.assertEqual( None, self.split.GetOnlineID() )
        self.assertFalse( self.split.HasOnlineID() )

    def test_account(self):
        ACCT = Account(self.book)
        ACCT.SetCommodity(self.currency)
        self.split.SetAccount(ACCT)
        self.assertTrue( ACCT.Equal(self.split.GetAccount(), True) )

    def test_transaction(self):
        domain1 = "gnc.engine.scrub"
        msg1 = "[xaccScrubUtilityGetOrMakeAccount()] No currency specified!"
        level = G_LOG_LEVEL_CRITICAL
        check1 = TestErrorStruct()
        check1.log_domain = domain1
        check1.log_level = level
        check1.msg = msg1
        hdlr1 = test_set_checked_handler(domain1, level, check1)
        domain2 = "gnc.engine"
        msg2 = "[xaccTransScrubSplits()] Transaction doesn't have a currency!"
        level = G_LOG_LEVEL_CRITICAL
        check2 = TestErrorStruct()
        check2.log_domain = domain2
        check2.log_level = level
        check2.msg = msg2
        hdlr2 = test_set_checked_handler(domain2, level, check2)

        TRANS = Transaction(self.book)
        self.split.SetParent(TRANS)
        TRANS.SetCurrency(self.currency)
        TRANS.SetDescription("Foo")
        self.assertEqual( TRANS.GetDescription(), self.split.GetParent().GetDescription() )

        g_log_remove_handler(domain2, hdlr2)
        g_log_remove_handler(domain1, hdlr1)

    def test_equal(self):
        COPY = self.split
        self.assertTrue( self.split.Equal(COPY, True, False, False) )
        # test __eq__ implementation
        TRANS = Transaction(self.book)
        self.split.SetParent(TRANS)
        self.assertTrue( self.split == TRANS.GetSplitList()[0] )
        self.assertTrue( self.split != Split(self.book) )

if __name__ == '__main__':
    main()
