package ledger

import (
	"cmp"
	"slices"
	"strings"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/money"
)

const (
	// PriceMonths is how far back prices are compared.
	PriceMonths = 12
	// maxProducts keeps the answer readable. The basket counts every product.
	maxProducts = 300
)

// Prices tells how much what a person buys costs over time.
type Prices struct {
	Basket Basket `json:"basket"`
	// Products are the most bought ones, the most frequent first.
	Products []Product `json:"products"`
}

// Basket is one purchase of everything that was bought on two days or more, in the
// quantities of the last time.
type Basket struct {
	Count int `json:"count"`
	// Before is what it cost when each product was first bought.
	Before money.Cents `json:"before_cents"`
	Now    money.Cents `json:"now_cents"`
	// Change is negative when the basket is cheaper now.
	Change money.BasisPoints `json:"change_bp"`
}

// Product is something that a person buys, whatever the store.
type Product struct {
	Description string `json:"description"`
	Unit        string `json:"unit"`
	// Days is on how many days it was bought.
	Days   int   `json:"days"`
	First  Price `json:"first"`
	Latest Price `json:"latest"`
	// Cheapest is the lowest among the latest prices of each store.
	Cheapest Price `json:"cheapest"`
	// Change goes from the first price to the latest.
	Change money.BasisPoints `json:"change_bp"`
}

// Price is what a unit cost in a store.
type Price struct {
	Amount money.Cents   `json:"amount_cents"`
	Store  string        `json:"store"`
	Date   calendar.Date `json:"date"`
}

// ComparePrices follows the price of every product.
//
// Parameters:
//   - coupons: purchases, in any order
func ComparePrices(coupons []Coupon) Prices {
	histories := historiesOf(coupons)
	prices := Prices{Products: make([]Product, 0, len(histories))}
	for _, history := range histories {
		product := history.product()
		prices.Products = append(prices.Products, product)
		if product.Days > 1 {
			prices.Basket.add(&product, history.quantity)
		}
	}
	prices.Basket.Change = change(prices.Basket.Before, prices.Basket.Now)
	slices.SortFunc(prices.Products, func(one, other Product) int { //nolint:gocritic // signature of slices
		return cmp.Or(
			cmp.Compare(other.Days, one.Days),
			cmp.Compare(one.Description, other.Description),
			cmp.Compare(one.Unit, other.Unit),
		)
	})
	prices.Products = prices.Products[:min(len(prices.Products), maxProducts)]
	return prices
}

func (b *Basket) add(product *Product, quantity Quantity) {
	b.Count++
	b.Before += product.First.of(quantity)
	b.Now += product.Latest.of(quantity)
}

// of returns the price of a quantity, rounded half up.
func (p *Price) of(quantity Quantity) money.Cents {
	const half = quantityScale / 2
	return (p.Amount*money.Cents(quantity) + half) / quantityScale
}

// change returns how much more the second amount is, in relation to the first.
func change(before, now money.Cents) money.BasisPoints {
	if before == 0 {
		return 0
	}
	return money.Share(now, before) - money.Whole
}

// productKey tells products apart. The code does not help: each store has its own.
type productKey struct{ description, unit string }

// history is every price of a product, the oldest first.
type history struct {
	key      productKey
	prices   []Price
	quantity Quantity // of the last day
}

// historiesOf groups the items by product. What came for free has no price.
func historiesOf(coupons []Coupon) map[productKey]*history {
	ordered := slices.SortedFunc(slices.Values(coupons), func(one, other Coupon) int { //nolint:gocritic // signature of slices
		return cmp.Or(one.Date.Compare(other.Date), cmp.Compare(one.Key, other.Key))
	})
	histories := make(map[productKey]*history, len(coupons))
	for index := range ordered {
		coupon := &ordered[index]
		for place := range coupon.Items {
			item := &coupon.Items[place]
			if item.UnitPrice == 0 {
				continue
			}
			key := productKey{description: foldName(item.Description), unit: foldName(item.Unit)}
			known, exists := histories[key]
			if !exists {
				known = &history{key: productKey{description: item.Description, unit: item.Unit}}
				histories[key] = known
			}
			known.add(Price{Amount: item.UnitPrice, Store: coupon.Store, Date: coupon.Date}, item.Quantity)
		}
	}
	return histories
}

// foldName ignores case, accents and repeated spaces.
func foldName(text string) string {
	return foldText(strings.Join(strings.Fields(text), " "))
}

func (h *history) add(price Price, quantity Quantity) {
	if len(h.prices) > 0 && h.prices[len(h.prices)-1].Date == price.Date {
		quantity = min(h.quantity+quantity, maxQuantity)
	}
	h.prices = append(h.prices, price)
	h.quantity = quantity
}

func (h *history) product() Product {
	first, latest := h.prices[0], h.prices[len(h.prices)-1]
	return Product{
		Description: h.key.description,
		Unit:        h.key.unit,
		Days:        h.days(),
		First:       first,
		Latest:      latest,
		Cheapest:    h.cheapest(),
		Change:      change(first.Amount, latest.Amount),
	}
}

func (h *history) days() int {
	days := 1
	for index := range h.prices[1:] {
		if h.prices[index].Date != h.prices[index+1].Date {
			days++
		}
	}
	return days
}

// cheapest prefers the most recent price among equal ones.
func (h *history) cheapest() Price {
	cheapest := h.prices[len(h.prices)-1]
	seen := make(map[string]bool, 1)
	for _, price := range slices.Backward(h.prices) {
		store := foldName(price.Store)
		if seen[store] {
			continue
		}
		seen[store] = true
		if price.Amount < cheapest.Amount {
			cheapest = price
		}
	}
	return cheapest
}
