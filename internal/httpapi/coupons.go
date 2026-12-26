package httpapi

import (
	"context"
	"errors"
	"net/http"
	"strconv"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/money"

	"github.com/AF2B/fintrack-ledger/internal/ledger"
)

const (
	couponPath = " /transactions/{id}/coupon"

	keyQuery   = "key"
	totalQuery = "total_cents"
	dateQuery  = "date"
)

// CouponStore keeps what was bought with the entries.
type CouponStore interface {
	Coupon(ctx context.Context, owner ledger.OwnerID, transaction uuid.UUID) (*ledger.Coupon, error)
	CouponsSince(ctx context.Context, owner ledger.OwnerID, first calendar.Date) ([]ledger.Coupon, error)
	MatchCoupon(ctx context.Context, owner ledger.OwnerID, key string, total money.Cents, date calendar.Date) (*ledger.CouponMatch, error)
	SaveCoupon(ctx context.Context, owner ledger.OwnerID, coupon *ledger.EntryCoupon) error
	DeleteCoupon(ctx context.Context, owner ledger.OwnerID, transaction uuid.UUID) error
}

func (a *api) couponRoutes(mux *http.ServeMux) {
	mux.HandleFunc(http.MethodGet+couponPath, a.owned(a.handleCoupon))
	mux.HandleFunc(http.MethodPut+couponPath, a.owned(a.handleSaveCoupon))
	mux.HandleFunc(http.MethodDelete+couponPath, a.owned(a.handleDeleteCoupon))
	mux.HandleFunc("GET /transactions/coupon-matches", a.owned(a.handleCouponMatches))
	mux.HandleFunc("GET /transactions/prices", a.owned(a.handlePrices))
}

func (a *api) handleCoupon(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	coupon, err := a.store.Coupon(r.Context(), owner, id)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, coupon)
	return nil
}

func (a *api) handleSaveCoupon(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	coupon, err := decode[ledger.Coupon](r)
	if err != nil {
		return err
	}
	if err := coupon.Check(); err != nil {
		return err
	}
	if err := a.store.SaveCoupon(r.Context(), owner, &ledger.EntryCoupon{Coupon: coupon, TransactionID: id}); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleDeleteCoupon(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	id, err := pathID(r)
	if err != nil {
		return err
	}
	if err := a.store.DeleteCoupon(r.Context(), owner, id); err != nil {
		return err
	}
	w.WriteHeader(http.StatusNoContent)
	return nil
}

func (a *api) handleCouponMatches(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	key, keyErr := parseQuery(r, keyQuery, ledger.ParseAccessKey)
	total, totalErr := parseQuery(r, totalQuery, strconv.Atoi)
	date, dateErr := parseQuery(r, dateQuery, calendar.ParseDate)
	if err := errors.Join(keyErr, totalErr, dateErr); err != nil {
		return err
	}
	match, err := a.store.MatchCoupon(r.Context(), owner, key, money.Cents(total), date)
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, match)
	return nil
}

func (a *api) handlePrices(w http.ResponseWriter, r *http.Request, owner ledger.OwnerID) error {
	coupons, err := a.store.CouponsSince(r.Context(), owner, a.today().AddMonths(-ledger.PriceMonths))
	if err != nil {
		return err
	}
	a.writeJSON(w, r, http.StatusOK, ledger.ComparePrices(coupons))
	return nil
}
