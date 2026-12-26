package ledger_test

import (
	"math/rand/v2"
	"strings"
	"testing"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	unit = 10_000 // one unit, in ten-thousandths

	marketStore = "Mercado Azul"
	cornerStore = "Mercado Verde"
)

func bought(t *testing.T, store, day string, items ...ledger.CouponItem) ledger.Coupon {
	t.Helper()
	return ledger.Coupon{Key: store + day, Store: store, Date: date(t, day), Total: 1, Items: items}
}

func item(description string, quantity ledger.Quantity, price money.Cents) ledger.CouponItem {
	return ledger.CouponItem{Description: description, Unit: "UN", Quantity: quantity, UnitPrice: price}
}

func TestComparePrices(t *testing.T) {
	prices := ledger.ComparePrices([]ledger.Coupon{
		bought(t, marketStore, "2026-04-10", item("CAFE  500G", 2*unit, 2600), item("Arroz", unit, 3000)),
		bought(t, marketStore, "2026-01-10", item("Café 500g", unit, 2000), item("Sacola", unit, 0)),
		bought(t, cornerStore, "2026-02-10", item("café 500g", unit, 2400)),
	})

	require.Len(t, prices.Products, 2, "what came for free has no price")
	coffee := prices.Products[0]
	require.Equal(t, "Café 500g", coffee.Description)
	require.Equal(t, 3, coffee.Days)
	require.Equal(t, ledger.Price{Amount: 2000, Store: marketStore, Date: date(t, "2026-01-10")}, coffee.First)
	require.Equal(t, ledger.Price{Amount: 2600, Store: marketStore, Date: date(t, "2026-04-10")}, coffee.Latest)
	require.Equal(t, ledger.Price{Amount: 2400, Store: cornerStore, Date: date(t, "2026-02-10")}, coffee.Cheapest,
		"an old price of the same store is gone")
	require.Equal(t, money.BasisPoints(3000), coffee.Change)
	require.Equal(t, ledger.Basket{Count: 1, Before: 4000, Now: 5200, Change: 3000}, prices.Basket)
}

func TestComparePricesAddsTheQuantitiesOfTheLastDay(t *testing.T) {
	prices := ledger.ComparePrices([]ledger.Coupon{
		bought(t, marketStore, "2026-01-10", item("Leite", 9*unit, 400)),
		bought(t, marketStore, "2026-02-10", item("Leite", unit, 500), item("Leite", 2*unit, 500)),
	})

	require.Equal(t, 2, prices.Products[0].Days)
	require.Equal(t, ledger.Basket{Count: 1, Before: 1200, Now: 1500, Change: 2500}, prices.Basket)
}

func TestComparePricesNeedsTwoDays(t *testing.T) {
	require.Equal(t, ledger.Prices{Products: []ledger.Product{}}, ledger.ComparePrices(nil))

	prices := ledger.ComparePrices([]ledger.Coupon{
		bought(t, marketStore, "2026-01-10", item("Leite", unit, 400), item("Leite", unit, 500)),
	})
	require.Len(t, prices.Products, 1)
	require.Zero(t, prices.Basket)
}

func TestCouponCheck(t *testing.T) {
	require.NoError(t, coupon(t).Check())

	for name, change := range map[string]func(*ledger.Coupon){
		"access_key":  func(c *ledger.Coupon) { c.Key = "123" },
		"store":       func(c *ledger.Coupon) { c.Store = " " },
		"date":        func(c *ledger.Coupon) { c.Date = calendar.Date{} },
		"total_cents": func(c *ledger.Coupon) { c.Total = 0 },
		"items":       func(c *ledger.Coupon) { c.Items = nil },
		"items[0]":    func(c *ledger.Coupon) { c.Items[0].Quantity = 0 },
	} {
		t.Run(name, func(t *testing.T) {
			invalid := coupon(t)
			change(invalid)
			require.Equal(t, []string{name}, ledger.InvalidFields(invalid.Check()))
		})
	}
}

// FuzzComparePrices proves that the order of the coupons changes nothing, and that a
// basket whose prices did not move costs the same.
func FuzzComparePrices(f *testing.F) {
	f.Add(uint64(1), uint32(2590), uint32(5580))
	f.Fuzz(func(t *testing.T, seed uint64, price, quantity uint32) {
		random := rand.New(rand.NewPCG(seed, seed))
		amount, size := money.Cents(price%100_000_000+1), ledger.Quantity(quantity%1_000_000_000+1)
		coupons := []ledger.Coupon{
			bought(t, marketStore, "2026-01-10", item("Arroz", size, amount), item("Leite", size, amount)),
			bought(t, cornerStore, "2026-02-10", item("Arroz", size, amount)),
			bought(t, marketStore, "2026-03-10", item("Arroz", size, amount), item("Leite", size, amount)),
		}
		prices := ledger.ComparePrices(coupons)
		require.Equal(t, prices.Basket.Before, prices.Basket.Now)
		require.Zero(t, prices.Products[0].Change)

		random.Shuffle(len(coupons), func(one, other int) {
			coupons[one], coupons[other] = coupons[other], coupons[one]
		})
		require.Equal(t, prices, ledger.ComparePrices(coupons))
	})
}

func coupon(t *testing.T) *ledger.Coupon {
	t.Helper()
	return &ledger.Coupon{
		Key: strings.Repeat("1", 44), Store: marketStore, Date: date(t, "2026-04-10"), Total: 2600,
		Items: []ledger.CouponItem{{Description: "Café", Unit: "UN", Quantity: unit, UnitPrice: 2600, Total: 2600}},
	}
}
