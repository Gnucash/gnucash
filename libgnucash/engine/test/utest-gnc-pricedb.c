/********************************************************************
 * utest-gnc-pricedb.c: GLib g_test test suite for gnc-pricedb.c.   *
 * Copyright 2015 John Ralls <jralls@ceridwen.us>		    *
 *                                                                  *
 * This program is free software; you can redistribute it and/or    *
 * modify it under the terms of the GNU General Public License as   *
 * published by the Free Software Foundation; either version 2 of   *
 * the License, or (at your option) any later version.              *
 *                                                                  *
 * This program is distributed in the hope that it will be useful,  *
 * but WITHOUT ANY WARRANTY; without even the implied warranty of   *
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the    *
 * GNU General Public License for more details.                     *
 *                                                                  *
 * You should have received a copy of the GNU General Public License*
 * along with this program; if not, you can retrieve it from        *
 * https://www.gnu.org/licenses/old-licenses/gpl-2.0.html            *
 * or contact:                                                      *
 *                                                                  *
 * Free Software Foundation           Voice:  +1-617-542-5942       *
 * 51 Franklin Street, Fifth Floor    Fax:    +1-617-542-2652       *
 * Boston, MA  02110-1301,  USA       gnu@gnu.org                   *
 ********************************************************************/
#include <config.h>
#include <string.h>
#include <glib.h>
#include <unittest-support.h>
/* Add specific headers for this class */
#include <gnc-pricedb.h>
#include <gnc-pricedb-p.h>

static const gchar *suitename = "/engine/gnc-pricedb";
void test_suite_gnc_pricedb ( void );

typedef struct
{
    gnc_commodity *aud;
    gnc_commodity *bgn;
    gnc_commodity *dkk;
    gnc_commodity *eur;
    gnc_commodity *gbp;
    gnc_commodity *usd;
    gnc_commodity *amzn;
} Commodities;

static Commodities *
setup_commodities (QofBook *book)
{
    Commodities *com = g_new0(Commodities, 1);
    com->aud = gnc_commodity_new(book, "Australian Dollar",
                                 "ISO4217", "AUD", "036", 100);
    com->bgn = gnc_commodity_new(book, "Bulgarian Lev",
                                 "ISO4217", "BGN", "975", 100);
    com->dkk = gnc_commodity_new(book, "Danish Krone",
                                 "ISO4217", "DKK", "208", 100);
    com->eur = gnc_commodity_new(book, "Euro",
                                 "ISO4217", "EUR", "978", 100);
    com->gbp = gnc_commodity_new(book, "Pound Sterling",
                                 "ISO4217", "GBP", "826", 100);
    com->usd = gnc_commodity_new(book, "US Dollar",
                                 "ISO4217", "USD", "840", 100);
    com->amzn = gnc_commodity_new(book, "Amazon.com",
                                  "NASDAQ", "AMZN", "", 1);
    return com;
}

/* Create a new GNCPrice and populate it. Could do this with g_object_new, but
 * this is faster. It's not reffed, so if you don't put it into a GNCPriceDB or
 * a PriceList you'll have to call gnc_price_destroy on it.
 */
static GNCPrice *
construct_price(QofBook *book, gnc_commodity *com, gnc_commodity *cur,
                time64 t, PriceSource source, gnc_numeric price)
{
    GNCPrice *p = gnc_price_create(book);
    gnc_price_set_commodity(p, com);
    gnc_price_set_currency(p, cur);
    gnc_price_set_time64(p, t);
    gnc_price_set_source(p, source);
    gnc_price_set_value(p, price);
    return p;
}

/* gnc_price_init
static void
gnc_price_init(GNCPrice* price)*/
/* static void
test_gnc_price_init (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_dispose
static void
gnc_price_dispose(GObject *pricep)*/
/* static void
test_gnc_price_dispose (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_finalize
static void
gnc_price_finalize(GObject* pricep)*/
/* static void
test_gnc_price_finalize (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_get_property
static void
gnc_price_get_property(GObject* object, guint prop_id, GValue* value, GParamSpec* pspec)*/
/* static void
test_gnc_price_get_property (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_set_property
static void
gnc_price_set_property(GObject* object, guint prop_id, const GValue* value, GParamSpec* pspec)*/
/* static void
test_gnc_price_set_property (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_class_init
static void
gnc_price_class_init(GNCPriceClass *klass)*/
/* static void
test_gnc_price_class_init (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_create
GNCPrice *
gnc_price_create (QofBook *book)// C: 9 in 8 SCM: 1  Local: 2:0:0
*/
/* static void
test_gnc_price_create (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_destroy
static void
gnc_price_destroy (GNCPrice *p)// Local: 1:0:0
*/
/* static void
test_gnc_price_destroy (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_ref
void
gnc_price_ref(GNCPrice *p)// C: 1 SCM: 3 in 2 Local: 17:0:0
*/
/* static void
test_gnc_price_ref (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_unref
void
gnc_price_unref(GNCPrice *p)// C: 23 in 10 SCM: 7 in 4 Local: 9:0:0
*/
/* static void
test_gnc_price_unref (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_clone
GNCPrice *
gnc_price_clone (GNCPrice* p, QofBook *book)// C: 4 in 3  Local: 0:0:0
*/
/* static void
test_gnc_price_clone (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_begin_edit
void
gnc_price_begin_edit (GNCPrice *p)// C: 10 in 8 SCM: 2 in 1 Local: 8:0:0
*/
/* static void
test_gnc_price_begin_edit (Fixture *fixture, gconstpointer pData)
{
}*/
/* commit_err
static void commit_err (QofInstance *inst, QofBackendError errcode)// Local: 0:2:0
*/
/* static void
test_commit_err (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_commit_edit
static void noop (QofInstance *inst) {}
void
gnc_price_commit_edit (GNCPrice *p)// Local: 8:0:0
*/
/* static void
test_gnc_price_commit_edit (Fixture *fixture, gconstpointer pData)
{
}*/
// Make Static
/* gnc_pricedb_begin_edit
void
gnc_pricedb_begin_edit (GNCPriceDB *pdb)// Local: 2:0:0
*/
/* static void
test_gnc_pricedb_begin_edit (Fixture *fixture, gconstpointer pData)
{
}*/
// Make Static
/* gnc_pricedb_commit_edit
void
gnc_pricedb_commit_edit (GNCPriceDB *pdb)// Local: 2:0:0
*/
/* static void
test_gnc_pricedb_commit_edit (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_set_dirty
static void
gnc_price_set_dirty (GNCPrice *p)// Local: 6:0:0
*/
/* static void
test_gnc_price_set_dirty (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_set_commodity
void
gnc_price_set_commodity(GNCPrice *p, gnc_commodity *c)// C: 7 in 7 SCM: 1  Local: 3:0:0
*/
/* static void
test_gnc_price_set_commodity (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_set_currency
void
gnc_price_set_currency(GNCPrice *p, gnc_commodity *c)// C: 7 in 7 SCM: 1  Local: 3:0:0
*/
/* static void
test_gnc_price_set_currency (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_set_time64
void
gnc_price_set_time64(GNCPrice *p, time64 t)// C: 9 in 7 SCM: 2 in 1 Local: 2:0:0
*/
/* static void
test_gnc_price_set_time64 (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_set_source
void
gnc_price_set_source(GNCPrice *p, PriceSource s)// C: 10 in 7 SCM: 2 in 1 Local: 2:0:0
*/
/* static void
test_gnc_price_set_source (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_set_source_string
void
gnc_price_set_source_string(GNCPrice *p, const char* str)// C: 3 in 3  Local: 1:0:0
*/
/* static void
test_gnc_price_set_source_string (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_set_typestr
void
gnc_price_set_typestr(GNCPrice *p, const char* type)// C: 9 in 7 SCM: 2 in 1 Local: 2:0:0
*/
/* static void
test_gnc_price_set_typestr (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_set_value
void
gnc_price_set_value(GNCPrice *p, gnc_numeric value)// C: 9 in 7 SCM: 2 in 1 Local: 2:0:0
*/
/* static void
test_gnc_price_set_value (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_lookup
GNCPrice *
gnc_price_lookup (const GncGUID *guid, QofBook *book)// C: 2 in 2  Local: 0:0:0
*/
/* static void
test_gnc_price_lookup (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_get_commodity
gnc_commodity *
gnc_price_get_commodity(const GNCPrice *p)// C: 12 in 5  Local: 20:1:0
*/
/* static void
test_gnc_price_get_commodity (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_get_time64
time64
gnc_price_get_time64(const GNCPrice *p)// C: 7 in 4 SCM: 1  Local: 18:1:0
*/
/* static void
test_gnc_price_get_time64 (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_get_source
PriceSource
gnc_price_get_source(const GNCPrice *p)// C: 7 in 7 SCM: 1  Local: 4:1:0
*/
/* static void
test_gnc_price_get_source (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_get_source_string
const char*
gnc_price_get_source_string(const GNCPrice *p)// C: 3 in 3  Local: 1:0:0
*/
/* static void
test_gnc_price_get_source_string (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_get_typestr
const char *
gnc_price_get_typestr(const GNCPrice *p)// C: 5 in 4  Local: 4:1:0
*/
/* static void
test_gnc_price_get_typestr (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_get_value
gnc_numeric
gnc_price_get_value(const GNCPrice *p)// C: 22 in 12 SCM: 9 in 5 Local: 9:1:0
*/
/* static void
test_gnc_price_get_value (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_get_currency
gnc_commodity *
gnc_price_get_currency(const GNCPrice *p)// C: 14 in 8 SCM: 6 in 2 Local: 16:1:0
*/
/* static void
test_gnc_price_get_currency (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_equal
gboolean
gnc_price_equal (const GNCPrice *p1, const GNCPrice *p2)// Local: 1:0:0
*/
/* static void
test_gnc_price_equal (Fixture *fixture, gconstpointer pData)
{
}*/
/* compare_prices_by_date
static gint
compare_prices_by_date(gconstpointer a, gconstpointer b)// Local: 0:2:0
*/
/* static void
test_compare_prices_by_date (Fixture *fixture, gconstpointer pData)
{
}*/
/* price_list_is_duplicate
static void
price_list_is_duplicate( gpointer data, gpointer user_data )// Local: 0:1:0
*/
/* static void
test_price_list_is_duplicate (Fixture *fixture, gconstpointer pData)
{
}*/
// Make Static
/* gnc_price_list_insert
gboolean
gnc_price_list_insert(PriceList **prices, GNCPrice *p, gboolean check_dupl)// Local: 3:0:0
*/
/* gnc_price_list_remove
gboolean
gnc_price_list_remove(PriceList **prices, GNCPrice *p)// Local: 1:0:0
*/
/* static void
test_gnc_price_list_remove (Fixture *fixture, gconstpointer pData)
{
}*/
/* price_list_destroy_helper
static void
price_list_destroy_helper(gpointer data, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_price_list_destroy_helper (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_list_destroy
void
gnc_price_list_destroy(PriceList *prices)// C: 12 in 6 SCM: 3 in 2 Local: 7:0:0
*/
/* static void
test_gnc_price_list_destroy (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_list_equal
gboolean
gnc_price_list_equal(PriceList *prices1, PriceList *prices2)// Local: 1:0:0
*/
typedef struct
{
    GNCPriceDB *pricedb;
    Commodities *com;
} PriceDBFixture;

static void
create_some_prices (PriceDBFixture *fixture)
{
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_instance_get_book(QOF_INSTANCE(db));
    Commodities *c = fixture->com;
    gnc_pricedb_set_bulk_update(db, TRUE);
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->aud,
                                              gnc_dmy2time64(11, 4, 2009),
                                              PRICE_SOURCE_FQ,
                                            gnc_numeric_create(131190, 10000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->aud,
                                              gnc_dmy2time64(12, 4, 2009),
                                              PRICE_SOURCE_USER_PRICE,
                                            gnc_numeric_create(131190, 10000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->aud,
                                              gnc_dmy2time64(21, 8, 2010),
                                              PRICE_SOURCE_FQ,
                                            gnc_numeric_create(111794, 10000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->aud,
                                              gnc_dmy2time64(1, 8, 2013),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(111878, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->aud,
                                              gnc_dmy2time64(12, 11, 2014),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(114784, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->usd,
                                              gnc_dmy2time64(11, 4, 2009),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(166651, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->aud, c->usd,
                                              gnc_dmy2time64(20, 7, 2011),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(106480, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->aud, c->usd,
                                              gnc_dmy2time64(17, 11, 2012),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(103415, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->usd,
                                              gnc_dmy2time64(21, 8, 2010),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(159037, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->usd,
                                              gnc_dmy2time64(20, 7, 2011),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(161643, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->usd,
                                              gnc_dmy2time64(17, 11, 2012),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(158855, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->usd,
                                              gnc_dmy2time64(13, 10, 2012),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(160705, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->usd,
                                              gnc_dmy2time64(1, 8, 2013),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(151173, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->usd,
                                              gnc_dmy2time64(12, 11, 2014),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(157658, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(11, 4, 2009),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(111257, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(21, 8, 2010),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(122195, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(20, 7, 2011),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(113289, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(17, 11, 2012),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(124646, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(13, 10, 2012),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(124072, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(1, 8, 2013),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(114420, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(12, 11, 2014),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(126836, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->dkk,
                                              gnc_dmy2time64(11, 4, 2009),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(567859, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->dkk,
                                              gnc_dmy2time64(21, 8, 2010),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(585810, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->dkk,
                                              gnc_dmy2time64(20, 7, 2011),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(522449, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->dkk,
                                              gnc_dmy2time64(17, 11, 2012),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(585380, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->dkk,
                                              gnc_dmy2time64(1, 8, 2013),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(564281, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->usd, c->dkk,
                                              gnc_dmy2time64(12, 11, 2014),
                                              PRICE_SOURCE_FQ,
                                           gnc_numeric_create(598693, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->amzn, c->usd,
                                              gnc_dmy2time64(13, 4, 2009),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(7805, 100)));
    gnc_pricedb_add_price(db, construct_price(book, c->amzn, c->usd,
                                              gnc_dmy2time64(23, 8, 2010),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(12664, 100)));
    gnc_pricedb_add_price(db, construct_price(book, c->amzn, c->usd,
                                              gnc_dmy2time64(25, 7, 2011),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(22252, 100)));
    gnc_pricedb_add_price(db, construct_price(book, c->amzn, c->usd,
                                              gnc_dmy2time64(19, 11, 2012),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(23988, 100)));
    gnc_pricedb_add_price(db, construct_price(book, c->amzn, c->usd,
                                              gnc_dmy2time64(5, 8, 2013),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(29726, 100)));
    gnc_pricedb_add_price(db, construct_price(book, c->amzn, c->usd,
                                              gnc_dmy2time64(12, 11, 2014),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(31151, 100)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(12, 05, 2007),
                                              PRICE_SOURCE_USER_PRICE,
                                              gnc_numeric_create(126836, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(12, 05, 2008),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(126836, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(13, 05, 2008),
                                              PRICE_SOURCE_USER_PRICE,
                                              gnc_numeric_create(126836, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(14, 05, 2008),
                                              PRICE_SOURCE_USER_PRICE,
                                              gnc_numeric_create(126836, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(19, 05, 2008),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(126836, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(22, 05, 2008),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(126836, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(12, 06, 2008),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(126836, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(12, 07, 2008),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(126836, 100000)));
    gnc_pricedb_add_price(db, construct_price(book, c->gbp, c->eur,
                                              gnc_dmy2time64(12, 11, 2008),
                                              PRICE_SOURCE_FQ,
                                              gnc_numeric_create(126836, 100000)));
    gnc_pricedb_set_bulk_update(db, FALSE);
}

static void
setup_empty (PriceDBFixture *fixture, gconstpointer data)
{
    QofBook *book = NULL;
    gnc_pricedb_register();
    book = qof_book_new();
    fixture->com = setup_commodities(book);
    fixture->pricedb = gnc_pricedb_get_db(book);
}

static void
setup (PriceDBFixture *fixture, gconstpointer data)
{
    setup_empty (fixture, data);
    create_some_prices(fixture);
}

static void
teardown(PriceDBFixture *fixture, gconstpointer data)
{
    QofBook *book = qof_instance_get_book(fixture->pricedb);
    qof_book_destroy(book);
    g_free(fixture->com);
}
/* gnc_pricedb_init
static void
gnc_pricedb_init(GNCPriceDB* pdb)*/
/* static void
test_gnc_pricedb_init (Fixture *fixture, gconstpointer pData)
{
}*/
// Not Used
/* gnc_pricedb_dispose_real
static void
gnc_pricedb_dispose_real (GObject *pdbp)// Local: 0:0:0
*/
// Not Used
/* gnc_pricedb_finalize_real
static void
gnc_pricedb_finalize_real(GObject* pdbp)// Local: 0:0:0
*/
/* gnc_pricedb_create
static GNCPriceDB *
gnc_pricedb_create(QofBook * book)// Local: 1:0:0
*/
/* static void
test_gnc_pricedb_create (Fixture *fixture, gconstpointer pData)
{
}*/
/* destroy_pricedb_currency_hash_data
static void
destroy_pricedb_currency_hash_data(gpointer key,// Local: 0:1:0
*/
/* static void
test_destroy_pricedb_currency_hash_data (Fixture *fixture, gconstpointer pData)
{
}*/
/* destroy_pricedb_commodity_hash_data
static void
destroy_pricedb_commodity_hash_data(gpointer key,// Local: 0:1:0
*/
/* static void
test_destroy_pricedb_commodity_hash_data (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_destroy
void
gnc_pricedb_destroy(GNCPriceDB *db)// C: 2 in 2  Local: 1:0:0
*/
/* static void
test_gnc_pricedb_destroy (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_set_bulk_update
void
gnc_pricedb_set_bulk_update(GNCPriceDB *db, gboolean bulk_update)// C: 4 in 2  Local: 0:0:0
*/
/* static void
test_gnc_pricedb_set_bulk_update (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_collection_get_pricedb
GNCPriceDB *
gnc_collection_get_pricedb(QofCollection *col)// Local: 1:0:0
*/
/* static void
test_gnc_collection_get_pricedb (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_get_db
GNCPriceDB *
gnc_pricedb_get_db(QofBook *book)// C: 26 in 18 SCM: 8 in 6 Local: 0:0:0
*/
/* static void
test_gnc_pricedb_get_db (Fixture *fixture, gconstpointer pData)
{
}*/
/* num_prices_helper
static gboolean
num_prices_helper (GNCPrice *p, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_num_prices_helper (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_get_num_prices
guint
gnc_pricedb_get_num_prices(GNCPriceDB *db)// C: 2 in 1  Local: 0:0:0
*/

static void
test_gnc_price_list_insert (PriceDBFixture *fixture, gconstpointer pData)
{
    GNCPriceDB *db = fixture->pricedb;
    Commodities *c = fixture->com;
    QofBook *book = qof_instance_get_book(QOF_INSTANCE(db));

    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 42);

    // nop because 12/4/09 already exists
    gnc_pricedb_add_price (db, construct_price(book, c->usd, c->aud,
                                               gnc_dmy2time64(12, 4, 2009),
                                               PRICE_SOURCE_USER_PRICE,
                                               gnc_numeric_create(131190, 10000)));
    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 42);

    // num_prices increases because because 14/4/09 doesn't exist yet
    gnc_pricedb_add_price (db, construct_price(book, c->usd, c->aud,
                                               gnc_dmy2time64(14, 4, 2009),
                                               PRICE_SOURCE_USER_PRICE,
                                               gnc_numeric_create(131190, 10000)));
    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 43);

    // nop because because 14/4/09 already exists
    gnc_pricedb_add_price (db, construct_price(book, c->usd, c->aud,
                                               gnc_dmy2time64(14, 4, 2009),
                                               PRICE_SOURCE_USER_PRICE,
                                               gnc_numeric_create(131190, 10000)));
    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 43);
}

static void
test_gnc_price_list_equal (PriceDBFixture *fixture, gconstpointer pData)
{
    PriceList *p1 = NULL;
    PriceList *p2 = NULL;
    Commodities *c = fixture->com;
    gnc_commodity *aud = c->aud;

    /* p1 and p2 are both NULL */
    g_assert_true (gnc_price_list_equal (p1, p2));

    p1 = gnc_pricedb_lookup_latest_any_currency(fixture->pricedb, aud);

    /* p1 is PriceList, p2 is NULL */
    g_assert_true (!gnc_price_list_equal (p1, p2));

    p2 = p1;

    /* p1 and p2 both point to the same PriceList */
    g_assert_true (gnc_price_list_equal (p1, p2));

    p2 = gnc_pricedb_lookup_latest_any_currency(fixture->pricedb, aud);

    /* p1 and p2 are different PriceLists, but are identical in contents */
    g_assert_true (p1 != p2);
    g_assert_true (gnc_price_list_equal (p1, p2));

    gnc_price_list_destroy (p1);
    gnc_price_list_destroy (p2);
}

static void
test_gnc_pricedb_get_num_prices (PriceDBFixture *fixture, gconstpointer pData)
{
    int num = gnc_pricedb_get_num_prices(fixture->pricedb);
    g_assert_cmpint(num, ==, 42);
}
/* pricedb_equal_foreach_pricelist
static void
pricedb_equal_foreach_pricelist(gpointer key, gpointer val, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_pricedb_equal_foreach_pricelist (Fixture *fixture, gconstpointer pData)
{
}*/
/* pricedb_equal_foreach_currencies_hash
static void
pricedb_equal_foreach_currencies_hash (gpointer key, gpointer val,// Local: 0:1:0
*/
/* static void
test_pricedb_equal_foreach_currencies_hash (Fixture *fixture, gconstpointer pData)
{
}*/
// Not Used
/* gnc_pricedb_equal
gboolean
gnc_pricedb_equal (GNCPriceDB *db1, GNCPriceDB *db2)// Local: 0:0:0
*/
/* insert_or_replace_price
static gboolean
insert_or_replace_price(GNCPriceDB *db, GNCPrice *p)// Local: 1:0:0
*/
/* static void
test_insert_or_replace_price (Fixture *fixture, gconstpointer pData)
{
}*/
/* add_price
static gboolean
add_price(GNCPriceDB *db, GNCPrice *p)// Local: 4:0:0
*/
/* static void
test_add_price (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_add_price
gboolean
gnc_pricedb_add_price(GNCPriceDB *db, GNCPrice *p)// C: 7 in 7 SCM: 1  Local: 0:0:0
*/
/* static void
test_gnc_pricedb_add_price (Fixture *fixture, gconstpointer pData)
{
}*/
/* remove_price
static gboolean
remove_price(GNCPriceDB *db, GNCPrice *p, gboolean cleanup)// Local: 4:0:0
*/
/* static void
test_remove_price (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_remove_price
gboolean
gnc_pricedb_remove_price(GNCPriceDB *db, GNCPrice *p)// C: 2 in 2  Local: 1:0:0
*/
/* static void
test_gnc_pricedb_remove_price (Fixture *fixture, gconstpointer pData)
{
}*/
/* check_one_price_date
static gboolean
check_one_price_date (GNCPrice *price, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_check_one_price_date (Fixture *fixture, gconstpointer pData)
{
}*/
/* pricedb_remove_foreach_pricelist
static void
pricedb_remove_foreach_pricelist (gpointer key,// Local: 0:1:0
*/
/* static void
test_pricedb_remove_foreach_pricelist (Fixture *fixture, gconstpointer pData)
{
}*/
/* pricedb_remove_foreach_currencies_hash
static void
pricedb_remove_foreach_currencies_hash (gpointer key,// Local: 0:1:0
*/
/* static void
test_pricedb_remove_foreach_currencies_hash (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_remove_old_prices
gboolean
gnc_pricedb_remove_old_prices(GNCPriceDB *db,// C: 1  Local: 0:0:0
*/
static void test_gnc_pricedb_remove_old_prices (PriceDBFixture *fixture, gconstpointer pData)
{
    GList *comm_list = NULL;
    Commodities *c = fixture->com;
    PriceRemoveSourceFlags source_all = PRICE_REMOVE_SOURCE_FQ |
                                        PRICE_REMOVE_SOURCE_USER |
                                        PRICE_REMOVE_SOURCE_APP;

    time64 t_cut = gnc_dmy2time64(1, 1, 2008);
    time64 t_cut1 = gnc_dmy2time64(1, 1, 2009);
    time64 t_cut2 = gnc_dmy2time64(1, 1, 2010);

    GDate *fiscal_end_date = g_date_new ();
    g_date_set_dmy (fiscal_end_date, 31, 12, 2017);

    comm_list = g_list_append (comm_list, c->usd);
    comm_list = g_list_append (comm_list, c->gbp);

    g_assert_cmpint (gnc_pricedb_num_prices(fixture->pricedb, c->gbp), ==, 23);
    g_assert_cmpint (gnc_pricedb_num_prices(fixture->pricedb, c->usd), ==, 11);

    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 42);

    g_assert_true (gnc_pricedb_remove_old_prices(fixture->pricedb, comm_list,
                                           fiscal_end_date, t_cut1,
                                           PRICE_REMOVE_SOURCE_USER, // source is USER
                                           PRICE_REMOVE_KEEP_NONE)); // keep none

    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 39);

    // there should be no prices before cutoff, returns false
    g_assert_true (!gnc_pricedb_remove_old_prices(fixture->pricedb, comm_list,
                                           NULL, t_cut,
                                           PRICE_REMOVE_SOURCE_FQ,   // source is FQ
                                           PRICE_REMOVE_KEEP_NONE)); // keep none

    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 39);

    g_assert_true (gnc_pricedb_remove_old_prices(fixture->pricedb, comm_list,
                                           fiscal_end_date, t_cut1,
                                           source_all,                      // source is ALL
                                           PRICE_REMOVE_KEEP_LAST_WEEKLY)); // keep last of week

    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 38);

    g_assert_true (gnc_pricedb_remove_old_prices(fixture->pricedb, comm_list,
                                           fiscal_end_date, t_cut2,
                                           PRICE_REMOVE_SOURCE_FQ,           // source is FQ
                                           PRICE_REMOVE_KEEP_LAST_MONTHLY)); // keep last of month

    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 37);

    g_assert_true (gnc_pricedb_remove_old_prices(fixture->pricedb, comm_list,
                                           fiscal_end_date, t_cut2,
                                           source_all,                         // source is all
                                           PRICE_REMOVE_KEEP_LAST_QUARTERLY)); // keep last of quarter

    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 35);

    g_assert_true (gnc_pricedb_remove_old_prices(fixture->pricedb, comm_list,
                                           fiscal_end_date, t_cut2,
                                           source_all,                      // source is all
                                           PRICE_REMOVE_KEEP_LAST_PERIOD)); // keep last of period

    g_assert_cmpint (gnc_pricedb_get_num_prices(fixture->pricedb), ==, 33);

    g_list_free (comm_list);
    g_date_free (fiscal_end_date);
}
/* price_list_from_hashtable
static PriceList *
price_list_from_hashtable (GHashTable *hash, const gnc_commodity *currency)// Local: 2:0:0
*/
/* static void
test_price_list_from_hashtable (Fixture *fixture, gconstpointer pData)
{
}*/
/* pricedb_get_prices_internal
static PriceList*
pricedb_get_prices_internal(GNCPriceDB *db, const gnc_commodity *commodity,// Local: 5:0:0
*/
/* static void
test_pricedb_get_prices_internal (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_lookup_latest
GNCPrice *
gnc_pricedb_lookup_latest(GNCPriceDB *db,// C: 12 in 7  Local: 1:0:0
*/
static void
test_gnc_pricedb_lookup_latest (PriceDBFixture *fixture, gconstpointer pData)
{
    GNCPrice *price2, *price = gnc_pricedb_lookup_latest(fixture->pricedb,
                                                         fixture->com->gbp,
                                                         fixture->com->eur);
    time64 t = gnc_dmy2time64(12, 11, 2014);
    time64 price_time = gnc_price_get_time64(price);
    g_assert_true(gnc_price_get_commodity(price) == fixture->com->gbp);
    g_assert_true(gnc_price_get_currency(price) == fixture->com->eur);
    g_assert_cmpint(price_time, ==, t);
    price2 = gnc_pricedb_lookup_latest(fixture->pricedb, fixture->com->eur,
                                      fixture->com->gbp);
    g_assert_true(price2 == price);
    gnc_price_unref(price);
    gnc_price_unref(price2);
}
// Not Used
/* lookup_latest
static void
lookup_latest(gpointer key, gpointer val, gpointer user_data)// Local: 0:0:0
*/
/* price_uses_commodity
static gboolean
price_uses_commodity(GNCPrice *price, gpointer data)// Local: 0:3:0
*/
/* static void
test_price_uses_commodity (Fixture *fixture, gconstpointer pData)
{
}*/
/* is_in_list
static gboolean
is_in_list (GList *list, const gnc_commodity *c)// Local: 2:0:0
*/
/* static void
test_is_in_list (Fixture *fixture, gconstpointer pData)
{
}*/
/* latest_before
static PriceList*
latest_before (PriceList *prices, const gnc_commodity* target, time64 t)// Local: 2:0:0
*/
/* static void
test_latest_before (Fixture *fixture, gconstpointer pData)
{
}*/
/* find_comtime
static GNCPrice**
find_comtime(GArray* array, gnc_commodity *com)// Local: 1:0:0
*/
/* static void
test_find_comtime (Fixture *fixture, gconstpointer pData)
{
}*/
/* add_nearest_price
static GList*
add_nearest_price(GList *target_list, GArray *price_array, GNCPrice *price,// Local: 1:0:0
*/
/* static void
test_add_nearest_price (Fixture *fixture, gconstpointer pData)
{
}*/
/* nearest_to
static PriceList *
nearest_to (PriceList *prices, const gnc_commodity* target, time64 t)// Local: 1:0:0
*/
/* static void
test_nearest_to (PriceDBFixture *fixture, gconstpointer pData)
{
}*/
#define GET_COM_NAME(x) \
    gnc_commodity_get_mnemonic(gnc_price_get_commodity(x))
#define GET_CUR_NAME(x)                                         \
    gnc_commodity_get_mnemonic(gnc_price_get_currency(x))
static int
compare_price_commodities(gconstpointer a, gconstpointer b)
{
    GNCPrice *p1 = GNC_PRICE(a);
    GNCPrice *p2 = GNC_PRICE(b);
    const gchar *p1other = g_strcmp0(GET_COM_NAME(p1), "USD") == 0 ?
        GET_CUR_NAME(p1) : GET_COM_NAME(p1);
    const gchar *p2other = g_strcmp0(GET_COM_NAME(p2), "USD") == 0 ?
        GET_CUR_NAME(p2) : GET_COM_NAME(p2);
    return g_strcmp0(p1other, p2other);
}
/* gnc_pricedb_lookup_latest_any_currency
PriceList *
gnc_pricedb_lookup_latest_any_currency(GNCPriceDB *db,// C: 4 in 4 SCM: 1  Local: 2:0:0
*/
static void
test_gnc_pricedb_lookup_latest_any_currency (PriceDBFixture *fixture, gconstpointer pData)
{
    PriceList *prices =
        gnc_pricedb_lookup_latest_any_currency(fixture->pricedb,
                                               fixture->com->usd);
    g_assert_cmpint(g_list_length(prices), ==, 4);
    prices = g_list_sort(prices, compare_price_commodities);
    g_assert_cmpstr(GET_COM_NAME(prices->data), ==, "AMZN");
    g_assert_cmpstr(GET_CUR_NAME(prices->next->data), ==, "AUD");
    g_assert_cmpstr(GET_CUR_NAME(prices->next->next->data), ==, "DKK");
    g_assert_cmpstr(GET_COM_NAME(prices->next->next->next->data), ==, "GBP");
    gnc_price_list_destroy(prices);
}
// Make Static
/* gnc_pricedb_lookup_nearest_in_time_any_currency_t64
PriceList *
gnc_pricedb_lookup_nearest_in_time_any_currency_t64(GNCPriceDB *db,// Local: 2:0:0
*/
static void
test_gnc_pricedb_lookup_nearest_in_time_any_currency_t64 (PriceDBFixture *fixture, gconstpointer pData)
{
    time64 t1 = gnc_dmy2time64(25, 3, 2013);
    time64 t2 = gnc_dmy2time64(26, 3, 2013);
    PriceList *prices =
        gnc_pricedb_lookup_nearest_in_time_any_currency_t64(fixture->pricedb,
                                                            fixture->com->usd,
                                                            t1);
    g_assert_cmpint(g_list_length(prices), ==, 4);
    prices = g_list_sort(prices, compare_price_commodities);
    g_assert_cmpstr(GET_COM_NAME(prices->next->data), ==, "AUD");
    g_assert_cmpstr(GET_CUR_NAME(prices->next->data), ==, "USD");
    gnc_price_list_destroy(prices);
    prices =
        gnc_pricedb_lookup_nearest_in_time_any_currency_t64(fixture->pricedb,
                                                            fixture->com->usd,
                                                            t2);
    g_assert_cmpint(g_list_length(prices), ==, 4);
    prices = g_list_sort(prices, compare_price_commodities);
    g_assert_cmpstr(GET_CUR_NAME(prices->next->data), ==, "AUD");
    g_assert_cmpstr(GET_COM_NAME(prices->next->data), ==, "USD");
    gnc_price_list_destroy(prices);
}

// Not Used
/* gnc_pricedb_lookup_nearest_before_any_currency_t64
PriceList *
gnc_pricedb_lookup_nearest_before_any_currency_t64(GNCPriceDB *db,// Local: 0:0:0
*/
static void
test_gnc_pricedb_lookup_nearest_before_any_currency_t64 (PriceDBFixture *fixture,
                                                         gconstpointer pData)
{
    time64 t1 = gnc_dmy2time64(31, 7, 2013);
    time64 t2 = gnc_dmy2time64(5, 8, 2013);
    PriceList *prices =
        gnc_pricedb_lookup_nearest_before_any_currency_t64 (fixture->pricedb,
                                                            fixture->com->usd, t1);
    g_assert_cmpint(g_list_length(prices), ==, 4);
    prices = g_list_sort(prices, compare_price_commodities);
    g_assert_cmpstr(GET_COM_NAME(prices->next->data), ==, "AUD");
    g_assert_cmpstr(GET_CUR_NAME(prices->next->data), ==, "USD");
    gnc_price_list_destroy(prices);
    prices =
        gnc_pricedb_lookup_nearest_before_any_currency_t64 (fixture->pricedb,
                                                            fixture->com->usd, t2);
    g_assert_cmpint(g_list_length(prices), ==, 4);
    prices = g_list_sort(prices, compare_price_commodities);
    g_assert_cmpstr(GET_CUR_NAME(prices->next->data), ==, "AUD");
    g_assert_cmpstr(GET_COM_NAME(prices->next->data), ==, "USD");
    gnc_price_list_destroy(prices);
}
/* hash_values_helper
static void
hash_values_helper(gpointer key, gpointer value, gpointer data)// Local: 0:1:0
*/
/* static void
test_hash_values_helper (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_has_prices
gboolean
gnc_pricedb_has_prices(GNCPriceDB *db,// C: 4 in 3 SCM: 1  Local: 0:0:0
*/
static void
test_gnc_pricedb_has_prices (PriceDBFixture *fixture, gconstpointer pData)
{
    g_assert_true(gnc_pricedb_has_prices(fixture->pricedb, fixture->com->usd,
                                    fixture->com->dkk));
    g_assert_true(!gnc_pricedb_has_prices(fixture->pricedb, fixture->com->usd,
                                     fixture->com->gbp));
}
/* gnc_pricedb_get_prices
PriceList *
gnc_pricedb_get_prices(GNCPriceDB *db,// C: 6 in 1  Local: 1:0:0
*/
static void
test_gnc_pricedb_get_prices (PriceDBFixture *fixture, gconstpointer pData)
{
    PriceList *prices = gnc_pricedb_get_prices(fixture->pricedb,
                                               fixture->com->usd,
                                               fixture->com->aud);
    g_assert_cmpint(g_list_length(prices), ==, 5);
    gnc_price_list_destroy(prices);
}
/* gnc_pricedb_lookup_day_t64
GNCPrice *
gnc_pricedb_lookup_day_t64(GNCPriceDB *db,// C: 4 in 2 SCM: 2 in 1 Local: 1:0:0
*/
static void
test_gnc_pricedb_lookup_day_t64 (PriceDBFixture *fixture, gconstpointer pData)
{
    gchar *msg1 = "[gnc_dmy2time64_internal()] Date computation error from Y-M-D 12-11-18: Year is out of valid range: 1400..9999";
    gint loglevel = G_LOG_LEVEL_WARNING | G_LOG_FLAG_FATAL;
    gchar *logdomain = "qof.engine";
    TestErrorStruct check = {loglevel, logdomain, msg1, 0};
    GLogFunc hdlr = g_log_set_default_handler ((GLogFunc)test_null_handler, &check);
    time64 t = gnc_dmy2time64(17, 11, 2012);
    GNCPrice *price = gnc_pricedb_lookup_day_t64(fixture->pricedb,
                                             fixture->com->usd,
                                             fixture->com->gbp, t);
    g_assert_cmpstr(GET_COM_NAME(price), ==, "GBP");
    t += 20247; /* A random number of seconds later, still the same day.*/
    price = gnc_pricedb_lookup_day_t64(fixture->pricedb,
                                   fixture->com->usd,
                                   fixture->com->gbp, t);
    g_assert_cmpstr(GET_COM_NAME(price), ==, "GBP");
    g_test_log_set_fatal_handler ((GTestLogFatalFunc)test_checked_handler, &check);
    t = gnc_dmy2time64(18, 11, 12);
    price = gnc_pricedb_lookup_day_t64(fixture->pricedb,
                                   fixture->com->usd,
                                   fixture->com->gbp, t);
    g_assert_true(price == NULL);
    g_log_set_default_handler (hdlr, 0);
}

/* lookup_nearest_in_time
static GNCPrice *
lookup_nearest_in_time(GNCPriceDB *db,// Local: 2:0:0
*/
/* test_lookup_nearest_in_time (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_lookup_nearest_in_time64
GNCPrice *
gnc_pricedb_lookup_nearest_in_time64(GNCPriceDB *db,// C: 2 in 1  Local: 1:0:0
*/
static void
test_gnc_pricedb_lookup_nearest_in_time64 (PriceDBFixture *fixture, gconstpointer pData)
{
    time64 t1 = gnc_dmy2time64(25, 3, 2013);
    time64 t2 = gnc_dmy2time64(26, 3, 2013);
    GNCPrice *price =
        gnc_pricedb_lookup_nearest_in_time64(fixture->pricedb,
                                             fixture->com->usd,
                                             fixture->com->aud, t1);
    gnc_numeric result = gnc_price_get_value (price);
    g_assert_cmpint(result.num, ==, 103415);
    g_assert_cmpint(result.denom, ==, 100000);
    g_assert_cmpstr(GET_COM_NAME(price), ==, "AUD");
    g_assert_cmpstr(GET_CUR_NAME(price), ==, "USD");
    price =
        gnc_pricedb_lookup_nearest_in_time64(fixture->pricedb,
                                             fixture->com->usd,
                                             fixture->com->aud, t2);
    result = gnc_price_get_value (price);
    g_assert_cmpint(result.num, ==, 111878);
    g_assert_cmpint(result.denom, ==, 100000);
    g_assert_cmpstr(GET_COM_NAME(price), ==, "USD");
    g_assert_cmpstr(GET_CUR_NAME(price), ==, "AUD");
}

/* gnc_pricedb_lookup_nearest_before_t64
GNCPrice *
gnc_pricedb_lookup_nearest_before_t64 (GNCPriceDB *db,// Local: 0:0:0
*/
static void
test_gnc_pricedb_lookup_nearest_before_t64 (PriceDBFixture *fixture, gconstpointer pData)
{
    time64 t1 = gnc_dmy2time64(16, 11, 2012);
    time64 t2 = gnc_dmy2time64(17, 11, 2012);
    GNCPrice *price =
        gnc_pricedb_lookup_nearest_before_t64(fixture->pricedb,
                                             fixture->com->usd,
                                             fixture->com->aud, t1);
    gnc_numeric result = gnc_price_get_value (price);
    g_assert_cmpint(result.num, ==, 106480);
    g_assert_cmpint(result.denom, ==, 100000);
    g_assert_cmpstr(GET_COM_NAME(price), ==, "AUD");
    g_assert_cmpstr(GET_CUR_NAME(price), ==, "USD");
    price =
        gnc_pricedb_lookup_nearest_before_t64(fixture->pricedb,
                                             fixture->com->usd,
                                             fixture->com->aud, t2);
    result = gnc_price_get_value (price);
    g_assert_cmpint(result.num, ==, 103415);
    g_assert_cmpint(result.denom, ==, 100000);
    g_assert_cmpstr(GET_COM_NAME(price), ==, "AUD");
    g_assert_cmpstr(GET_CUR_NAME(price), ==, "USD");

}
/* direct_balance_conversion
static gnc_numeric
direct_balance_conversion (GNCPriceDB *db, gnc_numeric bal,// Local: 2:0:0
*/
/* static void
test_direct_balance_conversion (Fixture *fixture, gconstpointer pData)
{
}*/
/* extract_common_prices
static PriceTuple
extract_common_prices (PriceList *from_prices, PriceList *to_prices)// Local: 1:0:0
*/
/* static void
test_extract_common_prices (Fixture *fixture, gconstpointer pData)
{
}*/
/* convert_balance
static gnc_numeric
convert_balance(gnc_numeric bal, const gnc_commodity *from,// Local: 1:0:0
*/
/* static void
test_convert_balance (Fixture *fixture, gconstpointer pData)
{
}*/
/* indirect_balance_conversion
static gnc_numeric
indirect_balance_conversion (GNCPriceDB *db, gnc_numeric bal,// Local: 2:0:0
*/
/* static void
test_indirect_balance_conversion (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_convert_balance_latest_price
gnc_numeric
gnc_pricedb_convert_balance_latest_price(GNCPriceDB *pdb,// C: 2 in 2  Local: 0:0:0
*/
static void
test_gnc_pricedb_convert_balance_latest_price (PriceDBFixture *fixture, gconstpointer pData)
{
    gnc_numeric from = gnc_numeric_create(10000, 100);
    gnc_numeric result =
        gnc_pricedb_convert_balance_latest_price(fixture->pricedb, from,
                                                 fixture->com->usd,
                                                 fixture->com->aud);
    g_assert_cmpint(result.num, ==, 11478);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_latest_price(fixture->pricedb, from,
                                                      fixture->com->usd,
                                                      fixture->com->gbp);
    g_assert_cmpint(result.num, ==, 6343);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_latest_price(fixture->pricedb, from,
                                                      fixture->com->usd,
                                                      fixture->com->eur);
    g_assert_cmpint(result.num, ==, 8045);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_latest_price(fixture->pricedb, from,
                                                      fixture->com->gbp,
                                                      fixture->com->dkk);
    g_assert_cmpint(result.num, ==, 94389);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_latest_price(fixture->pricedb, from,
                                                      fixture->com->amzn,
                                                      fixture->com->aud);
    g_assert_cmpint(result.num, ==, 3575636);
    g_assert_cmpint(result.denom, ==, 100);


}
/* gnc_pricedb_convert_balance_nearest_price_t64
gnc_numeric
gnc_pricedb_convert_balance_nearest_price_t64(GNCPriceDB *pdb,// C: 1  Local: 0:0:0
*/
static void
test_gnc_pricedb_convert_balance_nearest_price_t64 (PriceDBFixture *fixture, gconstpointer pData)
{
    time64 t = gnc_dmy2time64(15, 8, 2011);
    gnc_numeric from = gnc_numeric_create(10000, 100);
    gnc_numeric result =
        gnc_pricedb_convert_balance_nearest_price_t64(fixture->pricedb, from,
                                                      fixture->com->usd,
                                                      fixture->com->aud, t);
    g_assert_cmpint(result.num, ==, 9391);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_nearest_price_t64(fixture->pricedb,
                                                           from,
                                                           fixture->com->usd,
                                                           fixture->com->gbp,
                                                           t);
    g_assert_cmpint(result.num, ==, 6186);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_nearest_price_t64(fixture->pricedb,
                                                           from,
                                                           fixture->com->usd,
                                                           fixture->com->eur,
                                                           t);
    g_assert_cmpint(result.num, ==, 7009);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_nearest_price_t64(fixture->pricedb,
                                                           from,
                                                           fixture->com->gbp,
                                                           fixture->com->dkk,
                                                           t);
    g_assert_cmpint(result.num, ==, 84450);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_nearest_price_t64(fixture->pricedb,
                                                           from,
                                                           fixture->com->amzn,
                                                           fixture->com->aud,
                                                           t);
    g_assert_cmpint(result.num, ==, 2089782);
    g_assert_cmpint(result.denom, ==, 100);

}

static void
test_gnc_pricedb_convert_balance_nearest_before_price_t64 (PriceDBFixture *fixture, gconstpointer pData)
{
    time64 t = gnc_dmy2time64(16, 11, 2012);
    gnc_numeric from = gnc_numeric_create(10000, 100);
    gnc_numeric result =
        gnc_pricedb_convert_balance_nearest_before_price_t64(fixture->pricedb, from,
                                                            fixture->com->usd,
                                                            fixture->com->aud, t);
    g_assert_cmpint(result.num, ==, 9391);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_nearest_before_price_t64(fixture->pricedb,
                                                                 from,
                                                                 fixture->com->usd,
                                                                 fixture->com->gbp,
                                                                 t);
    g_assert_cmpint(result.num, ==, 6223);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_nearest_before_price_t64(fixture->pricedb,
                                                                 from,
                                                                 fixture->com->usd,
                                                                 fixture->com->eur,
                                                                 t);
    g_assert_cmpint(result.num, ==, 7720);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_nearest_before_price_t64(fixture->pricedb,
                                                                 from,
                                                                 fixture->com->gbp,
                                                                 fixture->com->dkk,
                                                                 t);
    g_assert_cmpint(result.num, ==, 83960);
    g_assert_cmpint(result.denom, ==, 100);
    result = gnc_pricedb_convert_balance_nearest_before_price_t64(fixture->pricedb,
                                                                 from,
                                                                 fixture->com->amzn,
                                                                 fixture->com->aud,
                                                                 t);
    g_assert_cmpint(result.num, ==, 2089782);
    g_assert_cmpint(result.denom, ==, 100);

}

static void
test_gnc_pricedb_get_latest_price (PriceDBFixture *fixture, gconstpointer pData)
{
    gnc_numeric result;

    result = gnc_pricedb_get_latest_price (fixture->pricedb,
                                           fixture->com->usd,
                                           fixture->com->aud);
    g_assert_cmpint(result.num, ==, 3587);
    g_assert_cmpint(result.denom, ==, 3125);

    result = gnc_pricedb_get_latest_price (fixture->pricedb,
                                           fixture->com->usd,
                                           fixture->com->gbp);
    g_assert_cmpint(result.num, ==, 50000);
    g_assert_cmpint(result.denom, ==, 78829);

    result = gnc_pricedb_get_latest_price (fixture->pricedb,
                                           fixture->com->usd,
                                           fixture->com->eur);
    g_assert_cmpint(result.num, ==, 63418);
    g_assert_cmpint(result.denom, ==, 78829);

    result = gnc_pricedb_get_latest_price (fixture->pricedb,
                                           fixture->com->gbp,
                                           fixture->com->dkk);
    g_assert_cmpint(result.num, ==, 47194370497);
    g_assert_cmpint(result.denom, ==, 5000000000);

    result = gnc_pricedb_get_latest_price (fixture->pricedb,
                                           fixture->com->amzn,
                                           fixture->com->aud);
    g_assert_cmpint(result.num, ==, 111738637);
    g_assert_cmpint(result.denom, ==, 312500);
}

static void
test_gnc_pricedb_get_nearest_price (PriceDBFixture *fixture, gconstpointer pData)
{
    time64 t = gnc_dmy2time64(15, 8, 2011);
    gnc_numeric result;

    result = gnc_pricedb_get_nearest_price (fixture->pricedb,
                                            fixture->com->usd,
                                            fixture->com->aud, t);
    g_assert_cmpint(result.num, ==, 1250);
    g_assert_cmpint(result.denom, ==, 1331);

    result = gnc_pricedb_get_nearest_price (fixture->pricedb,
                                            fixture->com->usd,
                                            fixture->com->gbp,
                                            t);
    g_assert_cmpint(result.num, ==, 100000);
    g_assert_cmpint(result.denom, ==, 161643);

    result = gnc_pricedb_get_nearest_price (fixture->pricedb,
                                            fixture->com->usd,
                                            fixture->com->eur,
                                            t);
    g_assert_cmpint(result.num, ==, 37763);
    g_assert_cmpint(result.denom, ==, 53881);

    result = gnc_pricedb_get_nearest_price (fixture->pricedb,
                                            fixture->com->gbp,
                                            fixture->com->dkk,
                                            t);
    g_assert_cmpint(result.num, ==, 84450223707);
    g_assert_cmpint(result.denom, ==, 10000000000);

    result = gnc_pricedb_get_nearest_price (fixture->pricedb,
                                            fixture->com->amzn,
                                            fixture->com->aud,
                                            t);
    g_assert_cmpint(result.num, ==, 278150);
    g_assert_cmpint(result.denom, ==, 1331);
}

static void
test_gnc_pricedb_get_nearest_before_price (PriceDBFixture *fixture, gconstpointer pData)
{
    time64 t = gnc_dmy2time64(16, 11, 2012);
    gnc_numeric result;

    result = gnc_pricedb_get_nearest_before_price (fixture->pricedb,
                                                   fixture->com->usd,
                                                   fixture->com->aud, t);
    g_assert_cmpint(result.num, ==, 1250);
    g_assert_cmpint(result.denom, ==, 1331);

    result = gnc_pricedb_get_nearest_before_price (fixture->pricedb,
                                                   fixture->com->usd,
                                                   fixture->com->gbp,
                                                   t);
    g_assert_cmpint(result.num, ==, 20000);
    g_assert_cmpint(result.denom, ==, 32141);

    result = gnc_pricedb_get_nearest_before_price (fixture->pricedb,
                                                   fixture->com->usd,
                                                   fixture->com->eur,
                                                   t);
    g_assert_cmpint(result.num, ==, 124072);
    g_assert_cmpint(result.denom, ==, 160705);

    result = gnc_pricedb_get_nearest_before_price (fixture->pricedb,
                                                   fixture->com->gbp,
                                                   fixture->com->dkk,
                                                   t);
    g_assert_cmpint(result.num, ==, 16792033309);
    g_assert_cmpint(result.denom, ==, 2000000000);

    result = gnc_pricedb_get_nearest_before_price (fixture->pricedb,
                                                   fixture->com->amzn,
                                                   fixture->com->aud,
                                                   t);
    g_assert_cmpint(result.num, ==, 278150);
    g_assert_cmpint(result.denom, ==, 1331);
}

/* gnc_pricedb_foreach_price
gboolean
gnc_pricedb_foreach_price(GNCPriceDB *db,// C: 2 in 2  Local: 6:0:0
*/

static gboolean prepend_price_time64 (GNCPrice *p, GList **lst)
{
    time64* time = g_new0(time64, 1);
    *time = gnc_price_get_time64 (p);
    *lst = g_list_prepend (*lst, time);
    return TRUE;
}

static gboolean inc_counter (GNCPrice *p, guint *count)
{
    (*count)++;
    return TRUE;
}

static void
test_gnc_pricedb_foreach_price (PriceDBFixture *fixture, gconstpointer pData)
{
    /* unstable -- cannot guarantee order. count number prices. */
    guint count = 0;
    gnc_pricedb_foreach_price (fixture->pricedb, (GncPriceForeachFunc)inc_counter, &count, FALSE);
    g_assert_cmpint (count, ==, 42);

    /* stable -- can guarantee order. check price dates. */
    GList *lst = NULL;
    gnc_pricedb_foreach_price (fixture->pricedb, (GncPriceForeachFunc)prepend_price_time64, &lst, TRUE);

    gchar *date = qof_print_date(*(time64*)g_list_first (lst)->data);
    g_assert_cmpstr (date, ==, "04/11/09");
    g_free (date);

    date = qof_print_date(*(time64*)g_list_last (lst)->data);
    g_assert_cmpstr (date, ==, "11/12/14");
    g_free (date);

    g_list_free_full (lst, g_free);
}

/* pricedb_foreach_pricelist
static void
pricedb_foreach_pricelist(gpointer key, gpointer val, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_pricedb_foreach_pricelist (Fixture *fixture, gconstpointer pData)
{
}*/
/* pricedb_foreach_currencies_hash
static void
pricedb_foreach_currencies_hash(gpointer key, gpointer val, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_pricedb_foreach_currencies_hash (Fixture *fixture, gconstpointer pData)
{
}*/
/* unstable_price_traversal
static gboolean
unstable_price_traversal(GNCPriceDB *db,// Local: 1:0:0
*/
/* static void
test_unstable_price_traversal (Fixture *fixture, gconstpointer pData)
{
}*/
/* compare_kvpairs_by_commodity_key
static gint
compare_kvpairs_by_commodity_key(gconstpointer a, gconstpointer b)// Local: 0:2:0
*/
/* static void
test_compare_kvpairs_by_commodity_key (Fixture *fixture, gconstpointer pData)
{
}*/
/* stable_price_traversal
static gboolean
stable_price_traversal(GNCPriceDB *db,// Local: 1:0:0
*/
/* static void
test_stable_price_traversal (Fixture *fixture, gconstpointer pData)
{
}*/
/* add_price_to_list
static gboolean
add_price_to_list (GNCPrice *p, gpointer data)// Local: 0:1:0
*/
/* static void
test_add_price_to_list (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_fixup_legacy_commods
static void
gnc_price_fixup_legacy_commods(gpointer data, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_gnc_price_fixup_legacy_commods (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_price_print
void
gnc_price_print(GNCPrice *p, FILE *f, int indent)// Local: 1:0:0
*/
/* static void
test_gnc_price_print (Fixture *fixture, gconstpointer pData)
{
}*/
/* print_pricedb_adapter
static gboolean
print_pricedb_adapter(GNCPrice *p, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_print_pricedb_adapter (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_print_contents
void
gnc_pricedb_print_contents(GNCPriceDB *db, FILE *f)// C: 1  Local: 0:0:0
*/
/* static void
test_gnc_pricedb_print_contents (Fixture *fixture, gconstpointer pData)
{
}*/
/* pricedb_book_begin
static void
pricedb_book_begin (QofBook *book)// Local: 0:1:0
*/
/* static void
test_pricedb_book_begin (Fixture *fixture, gconstpointer pData)
{
}*/
/* pricedb_book_end
static void
pricedb_book_end (QofBook *book)// Local: 0:1:0
*/
/* static void
test_pricedb_book_end (Fixture *fixture, gconstpointer pData)
{
}*/
/* price_create
static gpointer
price_create (QofBook *book)// Local: 0:1:0
*/
/* static void
test_price_create (Fixture *fixture, gconstpointer pData)
{
}*/
/* void_pricedb_foreach_pricelist
static void
void_pricedb_foreach_pricelist(gpointer key, gpointer val, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_void_pricedb_foreach_pricelist (Fixture *fixture, gconstpointer pData)
{
}*/
/* void_pricedb_foreach_currencies_hash
static void
void_pricedb_foreach_currencies_hash(gpointer key, gpointer val, gpointer user_data)// Local: 0:1:0
*/
/* static void
test_void_pricedb_foreach_currencies_hash (Fixture *fixture, gconstpointer pData)
{
}*/
/* void_unstable_price_traversal
static void
void_unstable_price_traversal(GNCPriceDB *db,// Local: 1:0:0
*/
/* static void
test_void_unstable_price_traversal (Fixture *fixture, gconstpointer pData)
{
}*/
/* price_foreach
static void
price_foreach(const QofCollection *col, QofInstanceForeachCB cb, gpointer data)// Local: 0:1:0
*/
/* static void
test_price_foreach (Fixture *fixture, gconstpointer pData)
{
}*/
/* price_printable
static const char *
price_printable(gpointer obj)// Local: 0:1:0
*/
/* static void
test_price_printable (Fixture *fixture, gconstpointer pData)
{
}*/
/* gnc_pricedb_register
gboolean
gnc_pricedb_register (void)// C: 1  Local: 0:0:0
*/
/* static void
test_gnc_pricedb_register (Fixture *fixture, gconstpointer pData)
{
}*/


/* Return a borrowed price, owned by the database. */
static GNCPrice *
add_quote (GNCPriceDB *db, gnc_commodity *base, gnc_commodity *currency,
           time64 when, int value)
{
    GNCPrice *price = construct_price (qof_instance_get_book (db), base, currency,
                                       when, PRICE_SOURCE_FQ, gnc_numeric_create (value, 1));
    g_assert_true (gnc_pricedb_add_price (db, price));
    gnc_price_unref (price);
    return price;
}

static void
test_price_identity (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_instance_get_book (db);
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024);
    GNCPrice *price = add_quote (db, c->amzn, c->usd, t, 12);
    gnc_price_set_typestr (price, "bid");
    GNCPrice *copy = gnc_price_clone (price, book);
    GNCPrice *inverse = gnc_price_invert (price);

    g_assert_true (gnc_price_equal (price, copy));
    g_assert_false (guid_equal (gnc_price_get_guid (price), gnc_price_get_guid (copy)));
    g_assert_true (gnc_price_lookup (gnc_price_get_guid (copy), book) == copy);
    g_assert_null (gnc_price_lookup (guid_null (), book));
    g_assert_true (gnc_price_get_commodity (inverse) == c->usd);
    g_assert_true (gnc_price_get_currency (inverse) == c->amzn);
    g_assert_cmpint (gnc_price_get_time64 (inverse), ==, t);
    g_assert_cmpstr (gnc_price_get_typestr (inverse), ==, "bid");
    g_assert_cmpint (gnc_price_get_source (inverse), ==, PRICE_SOURCE_TEMP);
    g_assert_true (gnc_numeric_equal (gnc_price_get_value (inverse), gnc_numeric_create (1, 12)));
    g_assert_cmpuint (gnc_pricedb_get_num_prices (db), ==, 1);

    gnc_price_set_commodity (copy, c->aud);
    g_assert_false (gnc_price_equal (price, copy));
    gnc_price_set_commodity (copy, c->amzn);
    gnc_price_set_currency (copy, c->eur);
    g_assert_false (gnc_price_equal (price, copy));
    gnc_price_set_currency (copy, c->usd);
    gnc_price_set_time64 (copy, t + 1);
    g_assert_false (gnc_price_equal (price, copy));
    gnc_price_set_time64 (copy, t);
    gnc_price_set_source (copy, PRICE_SOURCE_TEMP);
    g_assert_false (gnc_price_equal (price, copy));
    gnc_price_set_source (copy, PRICE_SOURCE_FQ);
    gnc_price_set_typestr (copy, "ask");
    g_assert_false (gnc_price_equal (price, copy));
    gnc_price_set_typestr (copy, "bid");
    gnc_price_set_value (copy, gnc_numeric_zero ());
    g_assert_false (gnc_price_equal (price, copy));
    gnc_price_set_value (copy, gnc_numeric_create (12, 1));
    g_assert_true (gnc_price_equal (price, copy));
    gnc_price_unref (copy);
    gnc_price_unref (inverse);
}

static void
test_price_properties (PriceDBFixture *fixture, gconstpointer data)
{
    QofBook *book = qof_instance_get_book (fixture->pricedb);
    Commodities *c = fixture->com;
    GNCPrice *price = qof_object_new_instance (GNC_ID_PRICE, book);
    gnc_numeric value = gnc_numeric_create (23, 4);
    gnc_numeric *result = NULL;
    gchar *type = NULL, *source = NULL;
    gnc_commodity *base = NULL, *currency = NULL;

    g_assert_cmpint (gnc_price_get_source (price), ==, PRICE_SOURCE_INVALID);
    gnc_price_begin_edit (price);
    g_object_set (price, "commodity", c->amzn, "currency", c->usd,
                  "source", "Finance::Quote", "type", "last", "value", &value, NULL);
    gnc_price_commit_edit (price);
    g_object_get (price, "commodity", &base, "currency", &currency,
                  "source", &source, "type", &type, "value", &result, NULL);
    g_assert_true (base == c->amzn);
    g_assert_true (currency == c->usd);
    g_assert_cmpstr (source, ==, "Finance::Quote");
    g_assert_cmpstr (type, ==, "last");
    g_assert_true (gnc_numeric_eq (*result, value));
    g_boxed_free (GNC_TYPE_NUMERIC, result);
    g_free (source);
    g_free (type);
    gnc_price_unref (price);
}

static void
test_price_sources (PriceDBFixture *fixture, gconstpointer data)
{
    static const char *names[] = {
        "user:price-editor", "Finance::Quote", "user:price", "user:xfer-dialog",
        "user:split-register", "user:split-import", "user:stock-split",
        "user:stock-transaction", "user:invoice-post", "temporary"
    };
    GNCPrice *price = gnc_price_create (qof_instance_get_book (fixture->pricedb));

    G_STATIC_ASSERT (G_N_ELEMENTS (names) == PRICE_SOURCE_INVALID);
    for (guint i = 0; i < G_N_ELEMENTS (names); ++i)
    {
        gnc_price_set_source_string (price, names[i]);
        g_assert_cmpint (gnc_price_get_source (price), ==, i);
        g_assert_cmpstr (gnc_price_get_source_string (price), ==, names[i]);
    }
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_WARNING, "*unknown price source*invalid*");
    gnc_price_set_source_string (price, "invalid");
    g_test_assert_expected_messages ();
    g_assert_cmpint (gnc_price_get_source (price), ==, PRICE_SOURCE_TEMP);
    gnc_price_set_commodity (price, fixture->com->amzn);
    gnc_price_set_currency (price, fixture->com->usd);
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_WARNING, "*unknown price source*bogus*AMZN*USD*");
    gnc_price_set_source_string (price, "bogus");
    g_test_assert_expected_messages ();
    g_assert_cmpint (gnc_price_get_source (price), ==, PRICE_SOURCE_TEMP);
    gnc_price_unref (price);
}

static void
test_indexed_prices (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024);
    gnc_pricedb_nth_price_reset_cache (db);
    g_assert_null (gnc_pricedb_nth_price (db, c->amzn, 0));
    GNCPrice *first = add_quote (db, c->amzn, c->usd, t, 10);
    GNCPrice *last = add_quote (db, c->amzn, c->usd, t + 172800, 12);
    GNCPrice *middle = add_quote (db, c->amzn, c->eur, t + 86400, 11);
    GNCPrice *other = add_quote (db, c->gbp, c->usd, t, 2);
    PriceList *all = gnc_pricedb_get_prices (db, c->amzn, NULL);
    g_assert_cmpuint (g_list_length (all), ==, 3);
    g_assert_true (all->data == last);
    g_assert_true (all->next->data == middle);
    g_assert_true (all->next->next->data == first);

    /* Currency groups can appear in either order in the tree model. */
    GList *remaining = g_list_copy (all);
    gnc_pricedb_nth_price_reset_cache (db);
    g_assert_null (gnc_pricedb_nth_price (db, c->amzn, -1));
    for (int i = 2; i >= 0; --i)
    {
        GNCPrice *p = gnc_pricedb_nth_price (db, c->amzn, i);
        g_assert_nonnull (g_list_find (remaining, p));
        remaining = g_list_remove (remaining, p);
        g_assert_true (gnc_pricedb_nth_price (db, c->amzn, i) == p);
    }
    g_assert_null (remaining);
    g_assert_null (gnc_pricedb_nth_price (db, c->amzn, 3));
    g_assert_true (gnc_pricedb_nth_price (db, c->gbp, 0) == other);
    g_assert_nonnull (gnc_pricedb_nth_price (db, c->amzn, 0));
    g_assert_true (gnc_pricedb_remove_price (db, middle));
    gnc_pricedb_nth_price_reset_cache (db);
    g_assert_true (gnc_pricedb_nth_price (db, c->amzn, 0) == last);
    g_assert_true (gnc_pricedb_nth_price (db, c->amzn, 1) == first);
    g_assert_null (gnc_pricedb_nth_price (db, c->amzn, 2));
    g_assert_null (gnc_pricedb_nth_price (db, c->aud, 0));
    gnc_price_list_destroy (all);
}

static void
test_intraday_lookup (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024) + 36000;
    gnc_pricedb_set_bulk_update (db, TRUE);
    GNCPrice *late = add_quote (db, c->aud, c->usd, t + 7200, 3);
    GNCPrice *early = add_quote (db, c->aud, c->usd, t, 2);
    GNCPrice *prior = add_quote (db, c->usd, c->aud, t - 172800, 1);
    gnc_pricedb_set_bulk_update (db, FALSE);
    const struct { int offset; GNCPrice *expected; } cases[] = {
        {-259200, NULL}, {-172801, prior}, {-86400, NULL}, {-1, early},
        {0, early}, {3599, early}, {3600, early}, {3601, late},
        {7200, late}, {7201, late}, {86400, NULL}
    };
    for (guint i = 0; i < G_N_ELEMENTS (cases); ++i)
    {
        GNCPrice *p = gnc_pricedb_lookup_day_t64 (db, c->aud, c->usd, t + cases[i].offset);
        g_assert_true (p == cases[i].expected);
        gnc_price_unref (p);
    }
    GNCPrice *p = gnc_pricedb_lookup_nearest_in_time64 (db, c->usd, c->aud, t + 3600);
    g_assert_true (p == early);
    gnc_price_unref (p);
    g_assert_null (gnc_pricedb_lookup_nearest_in_time64 (db, c->aud, c->usd, G_MAXINT64));
    g_assert_null (gnc_pricedb_lookup_nearest_before_t64 (db, c->aud, c->usd, t - 259200));
    PriceList *prices = gnc_pricedb_lookup_nearest_in_time_any_currency_t64 (db, c->aud, t - 259200);
    g_assert_cmpuint (g_list_length (prices), ==, 1);
    g_assert_true (prices->data == prior);
    gnc_price_list_destroy (prices);
    prices = gnc_pricedb_lookup_nearest_in_time_any_currency_t64 (db, c->aud, t + 86400);
    g_assert_cmpuint (g_list_length (prices), ==, 1);
    g_assert_true (prices->data == late);
    gnc_price_list_destroy (prices);
}

static void
test_reindex_price (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024);
    GNCPrice *price = add_quote (db, c->amzn, c->usd, t, 12);
    GNCPrice *second = add_quote (db, c->amzn, c->usd, t + 86400, 15);
    gnc_price_set_time64 (price, t + 172800);
    g_assert_null (gnc_pricedb_lookup_day_t64 (db, c->amzn, c->usd, t));
    GNCPrice *latest = gnc_pricedb_lookup_latest (db, c->amzn, c->usd);
    g_assert_true (latest == price);
    gnc_price_unref (latest);
    gnc_price_set_currency (price, c->eur);
    latest = gnc_pricedb_lookup_latest (db, c->amzn, c->usd);
    g_assert_true (latest == second);
    gnc_price_unref (latest);
    g_assert_true (gnc_pricedb_has_prices (db, c->amzn, c->eur));
    gnc_price_set_commodity (price, c->gbp);
    g_assert_false (gnc_pricedb_has_prices (db, c->amzn, c->eur));
    g_assert_true (gnc_pricedb_has_prices (db, c->gbp, NULL));
    g_assert_false (gnc_pricedb_has_prices (db, c->eur, c->gbp));
    g_assert_cmpuint (gnc_pricedb_get_num_prices (db), ==, 2);
    g_assert_true (gnc_pricedb_remove_price (db, price));
    g_assert_false (gnc_pricedb_has_prices (db, c->gbp, NULL));
    g_assert_null (gnc_pricedb_get_prices (db, c->gbp, NULL));
    g_assert_cmpuint (gnc_pricedb_get_num_prices (db), ==, 1);
}

static void
test_source_precedence (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_instance_get_book (db);
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024) + 36000;
    add_quote (db, c->gbp, c->usd, t, 2);
    GNCPrice *replacement = add_quote (db, c->gbp, c->usd, t + 1, 3);
    GNCPrice *latest = gnc_pricedb_lookup_latest (db, c->gbp, c->usd);
    g_assert_true (latest == replacement);
    gnc_price_unref (latest);

    GNCPrice *edit = construct_price (book, c->usd, c->gbp, t + 2,
                                      PRICE_SOURCE_EDIT_DLG, gnc_numeric_create (1, 4));
    g_assert_true (gnc_pricedb_add_price (db, edit));
    GNCPrice *lower = construct_price (book, c->gbp, c->usd, t + 3,
                                       PRICE_SOURCE_FQ, gnc_numeric_create (5, 1));
    g_assert_false (gnc_pricedb_add_price (db, lower));
    g_assert_cmpuint (gnc_pricedb_get_num_prices (db), ==, 1);
    latest = gnc_pricedb_lookup_latest (db, c->gbp, c->usd);
    g_assert_true (latest == edit);
    gnc_price_unref (latest);
    gnc_price_unref (edit);
}

static void
test_price_validation (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_instance_get_book (db);
    QofBook *other = qof_book_new ();
    GNCPrice *price = gnc_price_create (book);
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_WARNING, "*no commodity*");
    g_assert_false (gnc_pricedb_add_price (db, price));
    g_test_assert_expected_messages ();
    gnc_price_set_commodity (price, fixture->com->amzn);
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_WARNING, "*no currency*");
    g_assert_false (gnc_pricedb_add_price (db, price));
    g_test_assert_expected_messages ();
    gnc_price_set_currency (price, fixture->com->usd);
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_CRITICAL, "*different books*");
    g_assert_false (gnc_pricedb_add_price (gnc_pricedb_get_db (other), price));
    g_test_assert_expected_messages ();
    g_assert_cmpuint (gnc_pricedb_get_num_prices (db), ==, 0);
    g_assert_cmpuint (gnc_pricedb_get_num_prices (gnc_pricedb_get_db (other)), ==, 0);
    gnc_price_unref (price);
    qof_book_destroy (other);
}

static void
test_database_equality (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_book_new ();
    GNCPriceDB *other = gnc_pricedb_get_db (book);
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024);
    g_assert_true (gnc_pricedb_equal (db, db));
    g_assert_true (gnc_pricedb_equal (db, other));
    GNCPrice *price = add_quote (db, c->amzn, c->usd, t, 12);
    g_assert_false (gnc_pricedb_equal (db, other));
    GNCPrice *copy = gnc_price_clone (price, book);
    g_assert_true (gnc_pricedb_add_price (other, copy));
    g_assert_true (gnc_pricedb_equal (db, other));
    g_assert_true (gnc_pricedb_equal (other, db));
    gnc_price_set_value (copy, gnc_numeric_create (13, 1));
    g_assert_false (gnc_pricedb_equal (db, other));
    gnc_price_unref (copy);
    qof_book_destroy (book);
}

static void
test_conversion_paths (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024);
    gnc_numeric zero = gnc_numeric_zero ();
    g_assert_true (gnc_numeric_equal (gnc_pricedb_get_latest_price (db, c->aud, c->aud), gnc_numeric_create (1, 1)));
    g_assert_true (gnc_numeric_zero_p (gnc_pricedb_get_latest_price (db, c->aud, c->eur)));
    add_quote (db, c->aud, c->usd, t, 2);
    add_quote (db, c->eur, c->gbp, t, 3);
    g_assert_true (gnc_numeric_zero_p (gnc_pricedb_get_latest_price (db, c->aud, c->eur)));
    add_quote (db, c->usd, c->eur, t, 4);
    g_assert_true (gnc_numeric_equal (gnc_pricedb_get_latest_price (db, c->aud, c->eur), gnc_numeric_create (8, 1)));
    g_assert_true (gnc_numeric_equal (gnc_pricedb_get_latest_price (db, c->eur, c->aud), gnc_numeric_create (1, 8)));
    g_assert_true (gnc_numeric_zero_p (gnc_pricedb_convert_balance_latest_price (db, zero, c->aud, c->eur)));
    /* A direct quote takes precedence over the two-leg route. */
    add_quote (db, c->aud, c->eur, t, 7);
    g_assert_true (gnc_numeric_equal (gnc_pricedb_get_latest_price (db, c->aud, c->eur), gnc_numeric_create (7, 1)));
    gnc_numeric amount = gnc_numeric_create (-1, 1);
    gnc_numeric converted = gnc_pricedb_convert_balance_latest_price (db, amount, c->eur, c->aud);
    g_assert_true (gnc_numeric_eq (converted, gnc_numeric_create (-14, 100)));
}

static void
test_removal_cutoff (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024);
    GList commodities = {c->amzn, NULL, NULL};
    gnc_pricedb_set_bulk_update (db, TRUE);
    GNCPrice *old = add_quote (db, c->amzn, c->usd, t - 1, 12);
    GNCPrice *same_time = add_quote (db, c->amzn, c->usd, t - 1, 13);
    GNCPrice *boundary = add_quote (db, c->amzn, c->usd, t, 14);
    GNCPrice *quote = add_quote (db, c->amzn, c->eur, t - 1, 10);
    GNCPrice *other = add_quote (db, c->gbp, c->usd, t - 1, 2);
    gnc_pricedb_set_bulk_update (db, FALSE);
    gnc_price_set_source (old, PRICE_SOURCE_SPLIT_IMPORT);
    gnc_price_set_source (same_time, PRICE_SOURCE_SPLIT_REG);
    gnc_price_set_source (boundary, PRICE_SOURCE_SPLIT_REG);
    gnc_price_set_source (other, PRICE_SOURCE_SPLIT_REG);

    g_assert_true (gnc_pricedb_remove_old_prices (db, &commodities, NULL, t,
                                                 PRICE_REMOVE_SOURCE_APP, PRICE_REMOVE_KEEP_NONE));
    g_assert_cmpuint (gnc_pricedb_get_num_prices (db), ==, 3);
    PriceList *kept = gnc_pricedb_get_prices (db, c->amzn, NULL);
    g_assert_cmpuint (g_list_length (kept), ==, 2);
    g_assert_true (kept->data == boundary);
    g_assert_true (kept->next->data == quote);
    gnc_price_list_destroy (kept);
    g_assert_true (gnc_pricedb_has_prices (db, c->gbp, c->usd));
    g_assert_false (gnc_pricedb_remove_old_prices (db, &commodities, NULL, t,
                                                  PRICE_REMOVE_SOURCE_APP, PRICE_REMOVE_KEEP_NONE));
}

static gboolean
stop_at_first (GNCPrice *price, gpointer data)
{
    GNCPrice **first = data;
    g_assert_null (*first);
    *first = price;
    return FALSE;
}

static void
collect_price (QofInstance *instance, gpointer data)
{
    GList **prices = data;
    *prices = g_list_prepend (*prices, instance);
}

static void
test_price_traversal (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_instance_get_book (db);
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024);
    GNCPrice *gbp = add_quote (db, c->gbp, c->usd, t, 12);
    GNCPrice *fx = add_quote (db, c->aud, c->usd, t, 2);
    GNCPrice *first = NULL;
    g_assert_false (gnc_pricedb_foreach_price (db, stop_at_first, &first, TRUE));
    g_assert_true (first == fx);

    const QofObject *object = qof_object_lookup (GNC_ID_PRICE);
    QofCollection *collection = qof_book_get_collection (book, GNC_ID_PRICEDB);
    GList *prices = NULL;
    object->foreach (collection, collect_price, &prices);
    g_assert_cmpuint (g_list_length (prices), ==, 2);
    g_assert_nonnull (g_list_find (prices, gbp));
    g_assert_nonnull (g_list_find (prices, fx));
    g_list_free (prices);
}

static void
test_price_output (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    Commodities *c = fixture->com;
    GNCPrice *price = add_quote (db, c->amzn, c->usd, gnc_dmy2time64 (12, 3, 2024), 12);
    gnc_price_set_typestr (price, "ask");
    const char *description = qof_object_printable (GNC_ID_PRICE, price);
    g_assert_nonnull (strstr (description, "AMZN"));
    g_assert_nonnull (strstr (description, "USD"));

    FILE *file = tmpfile ();
    g_assert_nonnull (file);
    gnc_pricedb_print_contents (db, file);
    rewind (file);
    char buf[2048] = {0};
    size_t n = fread (buf, 1, sizeof (buf) - 1, file);
    g_assert_cmpuint (n, >, 0);
    g_assert_true (feof (file));
    fclose (file);
    g_assert_true (g_str_has_prefix (buf, "<gnc:pricedb>"));
    g_assert_nonnull (strstr (buf, "AMZN"));
    g_assert_nonnull (strstr (buf, "USD"));
    g_assert_nonnull (strstr (buf, "Finance::Quote"));
    g_assert_nonnull (strstr (buf, "ask"));
    g_assert_true (g_str_has_suffix (buf, "</gnc:pricedb>\n"));
}

static void
test_price_list_membership (PriceDBFixture *fixture, gconstpointer data)
{
    QofBook *book = qof_instance_get_book (fixture->pricedb);
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024) + 36000;
    GNCPrice *p = construct_price (book, c->gbp, c->usd, t, PRICE_SOURCE_FQ,
                                   gnc_numeric_create (2, 1));
    GNCPrice *copy = gnc_price_clone (p, book);
    PriceList *list = NULL;
    gnc_price_set_time64 (copy, t + 1);
    gnc_price_set_value (copy, gnc_numeric_create (4, 2));
    g_assert_true (gnc_price_list_insert (&list, p, TRUE));
    g_assert_true (gnc_price_list_insert (&list, copy, TRUE));
    g_assert_cmpuint (g_list_length (list), ==, 1);
    g_assert_true (list->data == p);
    g_assert_false (gnc_price_list_equal (NULL, list));
    g_assert_true (gnc_price_list_remove (&list, copy));
    g_assert_true (list->data == p);
    /* The duplicate check takes a reference even when it skips insertion. */
    if (copy->refcount > 1)
        gnc_price_unref (copy);
    gnc_price_set_value (copy, gnc_numeric_create (3, 1));
    g_assert_true (gnc_price_list_insert (&list, copy, TRUE));
    g_assert_cmpuint (g_list_length (list), ==, 2);
    g_assert_true (list->data == copy);
    g_assert_true (gnc_price_list_remove (&list, p));
    g_assert_cmpuint (g_list_length (list), ==, 1);
    gnc_price_list_destroy (list);
    gnc_price_unref (copy);
    gnc_price_unref (p);
}

static void
test_missing_price (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_instance_get_book (db);
    Commodities *c = fixture->com;
    GNCPrice *p = gnc_pricedb_lookup_latest (db, c->aud, c->usd);
    g_assert_null (p);
    g_assert_null (gnc_price_clone (p, book));
    g_assert_null (gnc_price_get_commodity (p));
    g_assert_null (gnc_price_get_currency (p));
    g_assert_null (gnc_price_get_typestr (p));
    g_assert_null (gnc_price_get_source_string (p));
    g_assert_cmpint (gnc_price_get_time64 (p), ==, 0);
    g_assert_cmpint (gnc_price_get_source (p), ==, PRICE_SOURCE_INVALID);
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_CRITICAL, "*price nullptr*");
    g_assert_true (gnc_numeric_zero_p (gnc_price_get_value (p)));
    g_test_assert_expected_messages ();
    g_assert_false (gnc_pricedb_add_price (db, p));
    g_assert_false (gnc_pricedb_remove_price (db, p));
    g_assert_null (gnc_price_lookup (NULL, book));
    g_assert_null (gnc_pricedb_lookup_day_t64 (db, c->aud, c->usd, 0));
    g_assert_null (gnc_pricedb_lookup_nearest_before_t64 (db, c->aud, c->usd, 0));
    g_assert_null (gnc_pricedb_lookup_latest_any_currency (db, c->aud));
    g_assert_null (gnc_pricedb_lookup_nearest_in_time_any_currency_t64 (db, c->aud, 0));
    g_assert_null (gnc_pricedb_lookup_nearest_before_any_currency_t64 (db, c->aud, 0));
    g_assert_true (gnc_numeric_zero_p (gnc_pricedb_get_latest_price (db, c->aud, NULL)));
    g_assert_true (gnc_numeric_zero_p (gnc_pricedb_get_latest_price (db, NULL, c->usd)));
}

static void
test_invalid_rate (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    Commodities *c = fixture->com;
    GNCPrice *price = add_quote (db, c->aud, c->usd, gnc_dmy2time64 (12, 3, 2024), 2);
    gnc_price_set_value (price, gnc_numeric_error (GNC_ERROR_OVERFLOW));
    gnc_numeric amount = gnc_numeric_create (100, 1);
    gnc_numeric result = gnc_pricedb_convert_balance_latest_price (db, amount, c->aud, c->usd);
    g_assert_true (gnc_numeric_zero_p (result));
}

static void
test_equal_timestamps (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    Commodities *c = fixture->com;
    time64 t = gnc_dmy2time64 (12, 3, 2024);
    gnc_pricedb_set_bulk_update (db, TRUE);
    GNCPrice *a = add_quote (db, c->aud, c->usd, t, 2);
    GNCPrice *b = add_quote (db, c->usd, c->aud, t, 3);
    gnc_pricedb_set_bulk_update (db, FALSE);

    /* Both lookup directions must see the same GUID tie-break order. */
    gboolean a_first = guid_compare (gnc_price_get_guid (a), gnc_price_get_guid (b)) < 0;
    GNCPrice *first = a_first ? a : b;
    GNCPrice *last = a_first ? b : a;
    GNCPrice *price = gnc_pricedb_lookup_latest (db, c->aud, c->usd);
    g_assert_true (price == first);
    gnc_price_unref (price);
    price = gnc_pricedb_lookup_nearest_in_time64 (db, c->usd, c->aud, t);
    g_assert_true (price == first);
    gnc_price_unref (price);
    price = gnc_pricedb_lookup_nearest_in_time64 (db, c->aud, c->usd, t - 1);
    g_assert_true (price == last);
    gnc_price_unref (price);
}

static void
test_remove_unstored_price (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_instance_get_book (db);
    Commodities *c = fixture->com;
    GNCPrice *price = gnc_price_create (book);
    g_assert_false (gnc_pricedb_remove_price (db, price));
    gnc_price_unref (price);
    price = gnc_price_create (book);
    gnc_price_set_commodity (price, c->amzn);
    g_assert_false (gnc_pricedb_remove_price (db, price));
    gnc_price_unref (price);
    price = construct_price (book, c->amzn, c->usd, gnc_dmy2time64 (12, 3, 2024),
                             PRICE_SOURCE_FQ, gnc_numeric_create (10, 1));
    g_assert_false (gnc_pricedb_remove_price (db, price));
    gnc_price_unref (price);
    g_assert_cmpuint (gnc_pricedb_get_num_prices (db), ==, 0);
}

static void
test_database_guards (PriceDBFixture *fixture, gconstpointer data)
{
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_instance_get_book (db);
    const QofObject *object = qof_object_lookup (GNC_ID_PRICEDB);
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_WARNING, "*already exists*");
    object->book_begin (book);
    g_test_assert_expected_messages ();
    g_assert_true (gnc_pricedb_get_db (book) == db);
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_WARNING, "*one is nullptr*");
    g_assert_false (gnc_pricedb_equal (db, NULL));
    g_test_assert_expected_messages ();
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_CRITICAL, "*nullptr PriceDB*");
    gnc_pricedb_print_contents (NULL, stdout);
    g_test_assert_expected_messages ();
    g_test_expect_message (GNC_MOD_PRICE, G_LOG_LEVEL_CRITICAL, "*nullptr FILE*");
    gnc_pricedb_print_contents (db, NULL);
    g_test_assert_expected_messages ();
}


/* Stress tests for the storage of long price lists. They use only the public API
 * and a pair of commodities that create_some_prices doesn't touch. Run them
 * under AddressSanitizer to catch stale references into reallocated storage.
 */
#define STRESS_DAYS 3000

/* live[day] is the price stored for that day, or NULL */
static time64
stress_time (int day)
{
    return gnc_dmy2time64_neutral (1, 1, 2000) + (time64)day * 86400;
}

static GNCPrice *
stress_add (GNCPriceDB *db, gnc_commodity *com, gnc_commodity *cur, int day)
{
    QofBook *book = qof_instance_get_book (QOF_INSTANCE (db));
    GNCPrice *p = construct_price (book, com, cur, stress_time (day),
                                   PRICE_SOURCE_FQ,
                                   gnc_numeric_create (day + 1, 100));
    g_assert_true (gnc_pricedb_add_price (db, p));
    gnc_price_unref (p); /* the db holds its own reference */
    return p;
}

/* The db must hold exactly the live prices, newest first. */
static void
stress_verify (PriceDBFixture *fixture, GNCPrice **live)
{
    GNCPriceDB *db = fixture->pricedb;
    gnc_commodity *com = fixture->com->bgn, *cur = fixture->com->dkk;
    PriceList *list = gnc_pricedb_get_prices (db, com, cur);
    PriceList *node = list;
    int count = 0;

    for (int day = STRESS_DAYS - 1; day >= 0; --day)
    {
        if (!live[day]) continue;
        g_assert_nonnull (node);
        g_assert_true (node->data == live[day]);
        g_assert_cmpint (gnc_price_get_time64 (live[day]), ==, stress_time (day));
        node = node->next;
        ++count;
    }
    g_assert_null (node);
    g_assert_cmpint (gnc_pricedb_num_prices (db, com), ==, count);
    g_assert_true (gnc_pricedb_has_prices (db, com, cur) == (count > 0));
    gnc_price_list_destroy (list);

    gnc_pricedb_nth_price_reset_cache (db);
    for (int n = 0; n < count; ++n)
        g_assert_nonnull (gnc_pricedb_nth_price (db, com, n));
    g_assert_null (gnc_pricedb_nth_price (db, com, count));
}

static void
stress_remove_all (PriceDBFixture *fixture, GNCPrice **live)
{
    for (int day = 0; day < STRESS_DAYS; ++day)
        if (live[day])
        {
            g_assert_true (gnc_pricedb_remove_price (fixture->pricedb, live[day]));
            live[day] = NULL;
        }
    stress_verify (fixture, live);
}

/* Grow one list by inserting at its front, its back, and in random places. */
static void
test_stress_insert_order (PriceDBFixture *fixture, gconstpointer pData)
{
    GNCPriceDB *db = fixture->pricedb;
    GNCPrice **live = g_new0 (GNCPrice *, STRESS_DAYS);
    int *order = g_new (int, STRESS_DAYS);
    GRand *rand = g_rand_new_with_seed (42);

    gnc_pricedb_set_bulk_update (db, TRUE);
    for (int pass = 0; pass < 3; ++pass)
    {
        for (int i = 0; i < STRESS_DAYS; ++i)
            order[i] = pass == 1 ? STRESS_DAYS - 1 - i : i;
        if (pass == 2)
            for (int i = STRESS_DAYS - 1; i > 0; --i)
            {
                int j = g_rand_int_range (rand, 0, i + 1);
                int tmp = order[i];
                order[i] = order[j];
                order[j] = tmp;
            }

        for (int i = 0; i < STRESS_DAYS; ++i)
            live[order[i]] = stress_add (db, fixture->com->bgn,
                                         fixture->com->dkk, order[i]);
        stress_verify (fixture, live);

        for (int day = 0; day < STRESS_DAYS; day += 97)
        {
            GNCPrice *p = gnc_pricedb_lookup_day_t64 (db, fixture->com->bgn,
                                                      fixture->com->dkk,
                                                      stress_time (day));
            g_assert_true (p == live[day]);
            gnc_price_unref (p);
        }
        /* also erases the currency entry, which the next pass recreates */
        stress_remove_all (fixture, live);
    }

    g_rand_free (rand);
    g_free (order);
    g_free (live);
}

/* Random adds, removes and date changes, which move a price within the list. */
static void
test_stress_churn (PriceDBFixture *fixture, gconstpointer pData)
{
    GNCPriceDB *db = fixture->pricedb;
    GNCPrice **live = g_new0 (GNCPrice *, STRESS_DAYS);
    GRand *rand = g_rand_new_with_seed (1234);

    /* bulk update skips the same-day checks, which are very slow on long lists */
    gnc_pricedb_set_bulk_update (db, TRUE);
    for (int op = 1; op <= 6000; ++op)
    {
        int day = g_rand_int_range (rand, 0, STRESS_DAYS);
        int other = g_rand_int_range (rand, 0, STRESS_DAYS);

        if (!live[day])
            live[day] = stress_add (db, fixture->com->bgn, fixture->com->dkk, day);
        else if (!live[other] && g_rand_boolean (rand))
        {
            gnc_price_begin_edit (live[day]);
            gnc_price_set_time64 (live[day], stress_time (other));
            gnc_price_commit_edit (live[day]);
            live[other] = live[day];
            live[day] = NULL;
        }
        else
        {
            g_assert_true (gnc_pricedb_remove_price (db, live[day]));
            live[day] = NULL;
        }

        if (op % 500 == 0)
            stress_verify (fixture, live);
    }

    stress_remove_all (fixture, live);
    g_rand_free (rand);
    g_free (live);
}

/* Enough commodities to make the outer container grow several times. */
static void
test_stress_many_commodities (PriceDBFixture *fixture, gconstpointer pData)
{
    enum { COUNT = 500 };
    GNCPriceDB *db = fixture->pricedb;
    QofBook *book = qof_instance_get_book (QOF_INSTANCE (db));
    gnc_commodity *com[COUNT];
    GNCPrice *price[COUNT];

    gnc_pricedb_set_bulk_update (db, TRUE);
    for (int i = 0; i < COUNT; ++i)
    {
        gchar *name = g_strdup_printf ("STRESS%d", i);
        com[i] = gnc_commodity_new (book, name, "NASDAQ", name, "", 100);
        g_free (name);
        price[i] = stress_add (db, com[i], fixture->com->dkk, i);
    }

    for (int i = 0; i < COUNT; ++i)
    {
        GNCPrice *p = gnc_pricedb_lookup_latest (db, com[i], fixture->com->dkk);
        g_assert_true (p == price[i]);
        gnc_price_unref (p);
        g_assert_true (gnc_pricedb_remove_price (db, price[i]));
        g_assert_false (gnc_pricedb_has_prices (db, com[i], NULL));
        gnc_commodity_destroy (com[i]);
    }
}

/* A returned list keeps its prices alive and in place while the storage it was
 * copied from shrinks and grows. */
static void
test_stress_snapshot (PriceDBFixture *fixture, gconstpointer pData)
{
    GNCPriceDB *db = fixture->pricedb;
    gnc_commodity *com = fixture->com->bgn, *cur = fixture->com->dkk;
    GNCPrice **live = g_new0 (GNCPrice *, STRESS_DAYS);

    gnc_pricedb_set_bulk_update (db, TRUE);
    for (int day = 0; day < STRESS_DAYS / 2; ++day)
        live[day] = stress_add (db, com, cur, day);

    PriceList *snapshot = gnc_pricedb_get_prices (db, com, cur);
    for (int day = 0; day < STRESS_DAYS / 2; day += 2)
    {
        g_assert_true (gnc_pricedb_remove_price (db, live[day]));
        live[day] = NULL;
    }
    for (int day = STRESS_DAYS / 2; day < STRESS_DAYS; ++day)
        live[day] = stress_add (db, com, cur, day);
    stress_verify (fixture, live);

    int day = STRESS_DAYS / 2;
    for (PriceList *node = snapshot; node; node = node->next)
        g_assert_cmpint (gnc_price_get_time64 (node->data), ==, stress_time (--day));
    g_assert_cmpint (day, ==, 0);

    gnc_price_list_destroy (snapshot);
    stress_remove_all (fixture, live);
    g_free (live);
}


/* The nth price cache keeps its prices alive until it is reset. */
static void
test_stress_nth_after_remove (PriceDBFixture *fixture, gconstpointer pData)
{
    GNCPriceDB *db = fixture->pricedb;
    gnc_commodity *com = fixture->com->bgn;

    gnc_pricedb_set_bulk_update (db, TRUE);
    stress_add (db, com, fixture->com->dkk, 0);
    GNCPrice *p = gnc_pricedb_nth_price (db, com, 0);
    g_assert_true (gnc_pricedb_remove_price (db, p));
    g_assert_true (gnc_pricedb_nth_price (db, com, 0) == p);
    g_assert_cmpint (gnc_price_get_time64 (p), ==, stress_time (0));
    gnc_pricedb_nth_price_reset_cache (db);
    g_assert_null (gnc_pricedb_nth_price (db, com, 0));
}

void
test_suite_gnc_pricedb (void)
{
    GNC_TEST_ADD (suitename, "price identity", PriceDBFixture, NULL, setup_empty, test_price_identity, teardown);
    GNC_TEST_ADD (suitename, "price properties", PriceDBFixture, NULL, setup_empty, test_price_properties, teardown);
    GNC_TEST_ADD (suitename, "price sources", PriceDBFixture, NULL, setup_empty, test_price_sources, teardown);
    GNC_TEST_ADD (suitename, "indexed prices", PriceDBFixture, NULL, setup_empty, test_indexed_prices, teardown);
    GNC_TEST_ADD (suitename, "intraday lookup", PriceDBFixture, NULL, setup_empty, test_intraday_lookup, teardown);
    GNC_TEST_ADD (suitename, "reindex price", PriceDBFixture, NULL, setup_empty, test_reindex_price, teardown);
    GNC_TEST_ADD (suitename, "source precedence", PriceDBFixture, NULL, setup_empty, test_source_precedence, teardown);
    GNC_TEST_ADD (suitename, "price validation", PriceDBFixture, NULL, setup_empty, test_price_validation, teardown);
    GNC_TEST_ADD (suitename, "database equality", PriceDBFixture, NULL, setup_empty, test_database_equality, teardown);
    GNC_TEST_ADD (suitename, "conversion paths", PriceDBFixture, NULL, setup_empty, test_conversion_paths, teardown);
    GNC_TEST_ADD (suitename, "removal cutoff", PriceDBFixture, NULL, setup_empty, test_removal_cutoff, teardown);
    GNC_TEST_ADD (suitename, "price traversal", PriceDBFixture, NULL, setup_empty, test_price_traversal, teardown);
    GNC_TEST_ADD (suitename, "price output", PriceDBFixture, NULL, setup_empty, test_price_output, teardown);
    GNC_TEST_ADD (suitename, "price list membership", PriceDBFixture, NULL, setup_empty, test_price_list_membership, teardown);
    GNC_TEST_ADD (suitename, "missing price", PriceDBFixture, NULL, setup_empty, test_missing_price, teardown);
    GNC_TEST_ADD (suitename, "invalid rate", PriceDBFixture, NULL, setup_empty, test_invalid_rate, teardown);
    GNC_TEST_ADD (suitename, "equal timestamps", PriceDBFixture, NULL, setup_empty, test_equal_timestamps, teardown);
    GNC_TEST_ADD (suitename, "remove unstored price", PriceDBFixture, NULL, setup_empty, test_remove_unstored_price, teardown);
    GNC_TEST_ADD (suitename, "database guards", PriceDBFixture, NULL, setup_empty, test_database_guards, teardown);

// GNC_TEST_ADD (suitename, "gnc price init", Fixture, NULL, setup, test_gnc_price_init, teardown);
// GNC_TEST_ADD (suitename, "gnc price dispose", Fixture, NULL, setup, test_gnc_price_dispose, teardown);
// GNC_TEST_ADD (suitename, "gnc price finalize", Fixture, NULL, setup, test_gnc_price_finalize, teardown);
// GNC_TEST_ADD (suitename, "gnc price get property", Fixture, NULL, setup, test_gnc_price_get_property, teardown);
// GNC_TEST_ADD (suitename, "gnc price set property", Fixture, NULL, setup, test_gnc_price_set_property, teardown);
// GNC_TEST_ADD (suitename, "gnc price class init", Fixture, NULL, setup, test_gnc_price_class_init, teardown);
// GNC_TEST_ADD (suitename, "gnc price create", Fixture, NULL, setup, test_gnc_price_create, teardown);
// GNC_TEST_ADD (suitename, "gnc price destroy", Fixture, NULL, setup, test_gnc_price_destroy, teardown);
// GNC_TEST_ADD (suitename, "gnc price ref", Fixture, NULL, setup, test_gnc_price_ref, teardown);
// GNC_TEST_ADD (suitename, "gnc price unref", Fixture, NULL, setup, test_gnc_price_unref, teardown);
// GNC_TEST_ADD (suitename, "gnc price clone", Fixture, NULL, setup, test_gnc_price_clone, teardown);
// GNC_TEST_ADD (suitename, "gnc price begin edit", Fixture, NULL, setup, test_gnc_price_begin_edit, teardown);
// GNC_TEST_ADD (suitename, "commit err", Fixture, NULL, setup, test_commit_err, teardown);
// GNC_TEST_ADD (suitename, "gnc price commit edit", Fixture, NULL, setup, test_gnc_price_commit_edit, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb begin edit", Fixture, NULL, setup, test_gnc_pricedb_begin_edit, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb commit edit", Fixture, NULL, setup, test_gnc_pricedb_commit_edit, teardown);
// GNC_TEST_ADD (suitename, "gnc price set dirty", Fixture, NULL, setup, test_gnc_price_set_dirty, teardown);
// GNC_TEST_ADD (suitename, "gnc price set commodity", Fixture, NULL, setup, test_gnc_price_set_commodity, teardown);
// GNC_TEST_ADD (suitename, "gnc price set currency", Fixture, NULL, setup, test_gnc_price_set_currency, teardown);
// GNC_TEST_ADD (suitename, "gnc price set time", Fixture, NULL, setup, test_gnc_price_set_time64, teardown);
// GNC_TEST_ADD (suitename, "gnc price set source", Fixture, NULL, setup, test_gnc_price_set_source, teardown);
// GNC_TEST_ADD (suitename, "gnc price set source string", Fixture, NULL, setup, test_gnc_price_set_source_string, teardown);
// GNC_TEST_ADD (suitename, "gnc price set typestr", Fixture, NULL, setup, test_gnc_price_set_typestr, teardown);
// GNC_TEST_ADD (suitename, "gnc price set value", Fixture, NULL, setup, test_gnc_price_set_value, teardown);
// GNC_TEST_ADD (suitename, "gnc price lookup", Fixture, NULL, setup, test_gnc_price_lookup, teardown);
// GNC_TEST_ADD (suitename, "gnc price get commodity", Fixture, NULL, setup, test_gnc_price_get_commodity, teardown);
// GNC_TEST_ADD (suitename, "gnc price get time", Fixture, NULL, setup, test_gnc_price_get_time64, teardown);
// GNC_TEST_ADD (suitename, "gnc price get source", Fixture, NULL, setup, test_gnc_price_get_source, teardown);
// GNC_TEST_ADD (suitename, "gnc price get source string", Fixture, NULL, setup, test_gnc_price_get_source_string, teardown);
// GNC_TEST_ADD (suitename, "gnc price get typestr", Fixture, NULL, setup, test_gnc_price_get_typestr, teardown);
// GNC_TEST_ADD (suitename, "gnc price get value", Fixture, NULL, setup, test_gnc_price_get_value, teardown);
// GNC_TEST_ADD (suitename, "gnc price get currency", Fixture, NULL, setup, test_gnc_price_get_currency, teardown);
// GNC_TEST_ADD (suitename, "gnc price equal", Fixture, NULL, setup, test_gnc_price_equal, teardown);
// GNC_TEST_ADD (suitename, "compare prices by date", Fixture, NULL, setup, test_compare_prices_by_date, teardown);
// GNC_TEST_ADD (suitename, "price list is duplicate", Fixture, NULL, setup, test_price_list_is_duplicate, teardown);
GNC_TEST_ADD (suitename, "gnc price list insert", PriceDBFixture, NULL, setup, test_gnc_price_list_insert, teardown);
// GNC_TEST_ADD (suitename, "gnc price list remove", Fixture, NULL, setup, test_gnc_price_list_remove, teardown);
// GNC_TEST_ADD (suitename, "price list destroy helper", Fixture, NULL, setup, test_price_list_destroy_helper, teardown);
// GNC_TEST_ADD (suitename, "gnc price list destroy", Fixture, NULL, setup, test_gnc_price_list_destroy, teardown);
GNC_TEST_ADD (suitename, "gnc price list equal", PriceDBFixture, NULL, setup, test_gnc_price_list_equal, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb init", Fixture, NULL, setup, test_gnc_pricedb_init, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb create", Fixture, NULL, setup, test_gnc_pricedb_create, teardown);
// GNC_TEST_ADD (suitename, "destroy pricedb currency hash data", Fixture, NULL, setup, test_destroy_pricedb_currency_hash_data, teardown);
// GNC_TEST_ADD (suitename, "destroy pricedb commodity hash data", Fixture, NULL, setup, test_destroy_pricedb_commodity_hash_data, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb destroy", Fixture, NULL, setup, test_gnc_pricedb_destroy, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb set bulk update", Fixture, NULL, setup, test_gnc_pricedb_set_bulk_update, teardown);
// GNC_TEST_ADD (suitename, "gnc collection get pricedb", Fixture, NULL, setup, test_gnc_collection_get_pricedb, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb get db", Fixture, NULL, setup, test_gnc_pricedb_get_db, teardown);
// GNC_TEST_ADD (suitename, "num prices helper", Fixture, NULL, setup, test_num_prices_helper, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb get num prices", PriceDBFixture, NULL, setup, test_gnc_pricedb_get_num_prices, teardown);
// GNC_TEST_ADD (suitename, "pricedb equal foreach pricelist", Fixture, NULL, setup, test_pricedb_equal_foreach_pricelist, teardown);
// GNC_TEST_ADD (suitename, "pricedb equal foreach currencies hash", Fixture, NULL, setup, test_pricedb_equal_foreach_currencies_hash, teardown);
// GNC_TEST_ADD (suitename, "insert or replace price", Fixture, NULL, setup, test_insert_or_replace_price, teardown);
// GNC_TEST_ADD (suitename, "add price", Fixture, NULL, setup, test_add_price, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb add price", Fixture, NULL, setup, test_gnc_pricedb_add_price, teardown);
// GNC_TEST_ADD (suitename, "remove price", Fixture, NULL, setup, test_remove_price, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb remove price", Fixture, NULL, setup, test_gnc_pricedb_remove_price, teardown);
// GNC_TEST_ADD (suitename, "check one price date", Fixture, NULL, setup, test_check_one_price_date, teardown);
// GNC_TEST_ADD (suitename, "pricedb remove foreach pricelist", Fixture, NULL, setup, test_pricedb_remove_foreach_pricelist, teardown);
// GNC_TEST_ADD (suitename, "pricedb remove foreach currencies hash", Fixture, NULL, setup, test_pricedb_remove_foreach_currencies_hash, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb remove old prices", PriceDBFixture, NULL, setup, test_gnc_pricedb_remove_old_prices, teardown);
// GNC_TEST_ADD (suitename, "price list from hashtable", Fixture, NULL, setup, test_price_list_from_hashtable, teardown);
// GNC_TEST_ADD (suitename, "pricedb get prices internal", Fixture, NULL, setup, test_pricedb_get_prices_internal, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb lookup latest", PriceDBFixture, NULL, setup, test_gnc_pricedb_lookup_latest, teardown);
// GNC_TEST_ADD (suitename, "price uses commodity", Fixture, NULL, setup, test_price_uses_commodity, teardown);
// GNC_TEST_ADD (suitename, "is in list", Fixture, NULL, setup, test_is_in_list, teardown);
// GNC_TEST_ADD (suitename, "latest before", Fixture, NULL, setup, test_latest_before, teardown);
// GNC_TEST_ADD (suitename, "find comtime", Fixture, NULL, setup, test_find_comtime, teardown);
// GNC_TEST_ADD (suitename, "add nearest price", Fixture, NULL, setup, test_add_nearest_price, teardown);
// GNC_TEST_ADD (suitename, "nearest to", Fixture, NULL, setup, test_nearest_to, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb lookup latest any currency", PriceDBFixture, NULL, setup, test_gnc_pricedb_lookup_latest_any_currency, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb lookup nearest in time any currency", PriceDBFixture, NULL, setup, test_gnc_pricedb_lookup_nearest_in_time_any_currency_t64, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb lookup nearest before any currency", PriceDBFixture, NULL, setup, test_gnc_pricedb_lookup_nearest_before_any_currency_t64, teardown);
// GNC_TEST_ADD (suitename, "hash values helper", PriceDBFixture, NULL, setup, test_hash_values_helper, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb has prices", PriceDBFixture, NULL, setup, test_gnc_pricedb_has_prices, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb get prices", PriceDBFixture, NULL, setup, test_gnc_pricedb_get_prices, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb lookup day", PriceDBFixture, NULL, setup, test_gnc_pricedb_lookup_day_t64, teardown);
// GNC_TEST_ADD (suitename, "lookup nearest in time", Fixture, NULL, setup, test_lookup_nearest_in_time, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb lookup nearest in time", PriceDBFixture, NULL, setup, test_gnc_pricedb_lookup_nearest_in_time64, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb lookup nearest before in time", PriceDBFixture, NULL, setup, test_gnc_pricedb_lookup_nearest_before_t64, teardown);
// GNC_TEST_ADD (suitename, "direct balance conversion", Fixture, NULL, setup, test_direct_balance_conversion, teardown);
// GNC_TEST_ADD (suitename, "extract common prices", Fixture, NULL, setup, test_extract_common_prices, teardown);
// GNC_TEST_ADD (suitename, "convert balance", Fixture, NULL, setup, test_convert_balance, teardown);
// GNC_TEST_ADD (suitename, "indirect balance conversion", Fixture, NULL, setup, test_indirect_balance_conversion, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb convert balance latest price", PriceDBFixture, NULL, setup, test_gnc_pricedb_convert_balance_latest_price, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb convert balance nearest price", PriceDBFixture, NULL, setup, test_gnc_pricedb_convert_balance_nearest_price_t64, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb convert balance nearest before price", PriceDBFixture, NULL, setup, test_gnc_pricedb_convert_balance_nearest_before_price_t64, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb get latest price", PriceDBFixture, NULL, setup, test_gnc_pricedb_get_latest_price, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb get nearest price", PriceDBFixture, NULL, setup, test_gnc_pricedb_get_nearest_price, teardown);
    GNC_TEST_ADD (suitename, "gnc pricedb get nearest before price", PriceDBFixture, NULL, setup, test_gnc_pricedb_get_nearest_before_price, teardown);
// GNC_TEST_ADD (suitename, "pricedb foreach pricelist", Fixture, NULL, setup, test_pricedb_foreach_pricelist, teardown);
// GNC_TEST_ADD (suitename, "pricedb foreach currencies hash", Fixture, NULL, setup, test_pricedb_foreach_currencies_hash, teardown);
// GNC_TEST_ADD (suitename, "unstable price traversal", Fixture, NULL, setup, test_unstable_price_traversal, teardown);
// GNC_TEST_ADD (suitename, "compare kvpairs by commodity key", Fixture, NULL, setup, test_compare_kvpairs_by_commodity_key, teardown);
// GNC_TEST_ADD (suitename, "stable price traversal", Fixture, NULL, setup, test_stable_price_traversal, teardown);
GNC_TEST_ADD (suitename, "gnc pricedb foreach price", PriceDBFixture, NULL, setup, test_gnc_pricedb_foreach_price, teardown);
// GNC_TEST_ADD (suitename, "add price to list", Fixture, NULL, setup, test_add_price_to_list, teardown);
// GNC_TEST_ADD (suitename, "gnc price fixup legacy commods", Fixture, NULL, setup, test_gnc_price_fixup_legacy_commods, teardown);
// GNC_TEST_ADD (suitename, "gnc price print", Fixture, NULL, setup, test_gnc_price_print, teardown);
// GNC_TEST_ADD (suitename, "print pricedb adapter", Fixture, NULL, setup, test_print_pricedb_adapter, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb print contents", Fixture, NULL, setup, test_gnc_pricedb_print_contents, teardown);
// GNC_TEST_ADD (suitename, "pricedb book begin", Fixture, NULL, setup, test_pricedb_book_begin, teardown);
// GNC_TEST_ADD (suitename, "pricedb book end", Fixture, NULL, setup, test_pricedb_book_end, teardown);
// GNC_TEST_ADD (suitename, "price create", Fixture, NULL, setup, test_price_create, teardown);
// GNC_TEST_ADD (suitename, "void pricedb foreach pricelist", Fixture, NULL, setup, test_void_pricedb_foreach_pricelist, teardown);
// GNC_TEST_ADD (suitename, "void pricedb foreach currencies hash", Fixture, NULL, setup, test_void_pricedb_foreach_currencies_hash, teardown);
// GNC_TEST_ADD (suitename, "void unstable price traversal", Fixture, NULL, setup, test_void_unstable_price_traversal, teardown);
// GNC_TEST_ADD (suitename, "price foreach", Fixture, NULL, setup, test_price_foreach, teardown);
// GNC_TEST_ADD (suitename, "price printable", Fixture, NULL, setup, test_price_printable, teardown);
// GNC_TEST_ADD (suitename, "gnc pricedb register", Fixture, NULL, setup, test_gnc_pricedb_register, teardown);

    GNC_TEST_ADD (suitename, "stress insert order", PriceDBFixture, NULL, setup, test_stress_insert_order, teardown);
    GNC_TEST_ADD (suitename, "stress churn", PriceDBFixture, NULL, setup, test_stress_churn, teardown);
    GNC_TEST_ADD (suitename, "stress many commodities", PriceDBFixture, NULL, setup, test_stress_many_commodities, teardown);
    GNC_TEST_ADD (suitename, "stress snapshot", PriceDBFixture, NULL, setup, test_stress_snapshot, teardown);
    GNC_TEST_ADD (suitename, "stress nth after remove", PriceDBFixture, NULL, setup, test_stress_nth_after_remove, teardown);
}
