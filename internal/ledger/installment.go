package ledger

import (
	"errors"
	"slices"
	"strings"

	"github.com/google/uuid"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/category"
	"github.com/AF2B/fintrack-domain/flow"
	"github.com/AF2B/fintrack-domain/money"
)

// Limits of an installment plan.
const (
	MinInstallments = 2
	MaxInstallments = 120
)

// commitmentHorizon is how many months ahead the short-term commitment looks.
const commitmentHorizon = 3

// Marks added to the description of an entry whose schedule changed.
const (
	settledMark     = " [QUITADO]"
	anticipatedMark = " [ANTECIPADA]"
)

// ErrNothingAhead reports a plan without installments to settle or anticipate.
var ErrNothingAhead = errors.New("no installment ahead")

// ErrPlanChanged reports a plan that no longer has the installments that a person
// was looking at.
var ErrPlanChanged = errors.New("plan changed since it was read")

// Installment tells the place of an entry in its plan.
type Installment struct {
	PlanID uuid.UUID `json:"plan_id"`
	Number int       `json:"number"`
	Count  int       `json:"count"`
}

// Plan is an installment plan that still has something to pay.
type Plan struct {
	ID             uuid.UUID      `json:"id"`
	Description    string         `json:"description"`
	Category       category.ID    `json:"category"`
	Total          money.Cents    `json:"total_cents"`
	Count          int            `json:"count"`
	PaidCount      int            `json:"paid_count"`
	RemainingCount int            `json:"remaining_count"`
	Remaining      money.Cents    `json:"remaining_cents"`
	Next           calendar.Month `json:"next_month"`
	NextAmount     money.Cents    `json:"next_amount_cents"`
	// Account is the one of the next installment.
	Account uuid.UUID `json:"account,omitzero"`
}

// Plans is every open plan and how much of the future their expenses already take.
type Plans struct {
	Plans         []Plan      `json:"plans"`
	Committed     money.Cents `json:"committed_cents"`
	CommittedSoon money.Cents `json:"committed_soon_cents"`
	SoonMonths    int         `json:"soon_months"`
}

// Installments divides an entry into monthly ones that add up to its amount.
//
// Parameters:
//   - count: number of installments, from [MinInstallments] to [MaxInstallments]
//
// The error is a [FieldError] when the count or the amount does not allow it, or
// when the last installment is past the years that the calendar accepts.
func (e *Entry) Installments(count int) ([]Entry, error) {
	if count < MinInstallments || count > MaxInstallments {
		return nil, &FieldError{Field: "installments"}
	}
	amounts, err := e.Amount.Split(count)
	if err != nil {
		return nil, &FieldError{Field: "amount_cents"}
	}
	if e.Date.AddMonths(count-1).Month().Year() > calendar.MaxYear {
		return nil, &FieldError{Field: "date"}
	}
	entries := make([]Entry, count)
	for index, amount := range amounts {
		entries[index] = *e
		entries[index].Amount = amount
		entries[index].Date = e.Date.AddMonths(index)
	}
	return entries, nil
}

// OpenPlans groups installments into the plans that still have a future one.
//
// Parameters:
//   - installments: every installment of the owner, in any order
//   - today: installments of later months are still to be paid
func OpenPlans(installments []Transaction, today calendar.Date) Plans {
	members := make(map[uuid.UUID][]Transaction, len(installments)/MinInstallments)
	for index := range installments {
		if installments[index].Installment != nil {
			id := installments[index].Installment.PlanID
			members[id] = append(members[id], installments[index])
		}
	}

	open := Plans{Plans: make([]Plan, 0, len(members)), SoonMonths: commitmentHorizon}
	for _, plan := range members {
		ahead := future(plan, today.Month())
		if len(ahead) == 0 {
			continue
		}
		open.Plans = append(open.Plans, newPlan(plan, ahead))
		if ahead[0].Direction != flow.Expense {
			continue // money to receive commits nothing
		}
		open.Committed += total(ahead)
		open.CommittedSoon += totalUntil(ahead, today.Month().AddMonths(commitmentHorizon))
	}
	slices.SortFunc(open.Plans, func(left, right Plan) int {
		if order := strings.Compare(left.Description, right.Description); order != 0 {
			return order
		}
		return strings.Compare(left.ID.String(), right.ID.String())
	})
	return open
}

func newPlan(members, ahead []Transaction) Plan {
	next := &ahead[0]
	return Plan{
		ID:             next.Installment.PlanID,
		Description:    next.Description,
		Category:       next.Category,
		Total:          total(members),
		Count:          next.Installment.Count,
		PaidCount:      max(0, next.Installment.Count-len(ahead)-deletedAfter(next.Installment, members)),
		RemainingCount: len(ahead),
		Remaining:      total(ahead),
		Next:           next.Date.Month(),
		NextAmount:     next.Amount,
		Account:        next.Account,
	}
}

// deletedAfter counts the installments past the next one that a person deleted: they
// were neither paid nor are they ahead.
func deletedAfter(next *Installment, members []Transaction) int {
	missing := next.Count - next.Number
	for index := range members {
		if members[index].Installment.Number > next.Number {
			missing--
		}
	}
	return max(0, missing)
}

// Settlement is the effect of paying the rest of a plan at once.
type Settlement struct {
	Paid    Transaction // replaces the installment with the same ID
	Removed []uuid.UUID // installments whose amount went into Paid
}

// Settle pays today everything that is left of a plan, in one entry: the
// installment of the current month, or else the next one.
//
// The error is [ErrNothingAhead] when there is nothing left to pay, or a [FieldError]
// when the sum is more than one entry can have: a person may have raised the
// installments one by one.
func Settle(plan []Transaction, today calendar.Date) (Settlement, error) {
	ahead := future(plan, today.Month())
	current := slices.IndexFunc(plan, func(member Transaction) bool { //nolint:gocritic // signature of slices
		return member.Date.Month() == today.Month()
	})

	var paid Transaction
	switch {
	case len(ahead) == 0:
		return Settlement{}, ErrNothingAhead
	case current >= 0:
		paid = plan[current]
	default:
		paid, ahead = ahead[0], ahead[1:]
	}

	paid.Amount += total(ahead)
	if err := checkAmount("amount_cents", paid.Amount); err != nil {
		return Settlement{}, err
	}
	paid.Date = today
	paid.Description = mark(paid.Description, settledMark)
	paid.Installment = nil
	removed := make([]uuid.UUID, len(ahead))
	for index := range ahead {
		removed[index] = ahead[index].ID
	}
	return Settlement{Paid: paid, Removed: removed}, nil
}

// Anticipate moves the next installment of a plan to today.
//
// Parameters:
//   - plan: installments of the plan, in order
//   - seenAhead: installments ahead that the person was looking at, so that a
//     repeated request does not move another one; zero when not told
//   - today: day the installment moves to
//
// The error is [ErrNothingAhead] when there is none, or [ErrPlanChanged] when
// the plan has another number of installments ahead.
func Anticipate(plan []Transaction, seenAhead int, today calendar.Date) (Transaction, error) {
	ahead := future(plan, today.Month())
	if len(ahead) == 0 {
		return Transaction{}, ErrNothingAhead
	}
	if seenAhead != 0 && seenAhead != len(ahead) {
		return Transaction{}, ErrPlanChanged
	}
	next := ahead[0]
	next.Date = today
	next.Description = mark(next.Description, anticipatedMark)
	return next, nil
}

// future returns the installments of later months, the nearest first. What is in a closed
// month no longer changes.
func future(plan []Transaction, current calendar.Month) []Transaction {
	ahead := make([]Transaction, 0, len(plan))
	for index := range plan {
		if !plan[index].Archived && plan[index].Date.Month().Compare(current) > 0 {
			ahead = append(ahead, plan[index])
		}
	}
	slices.SortFunc(ahead, func(left, right Transaction) int { //nolint:gocritic // signature of slices
		return left.Date.Compare(right.Date)
	})
	return ahead
}

func total(transactions []Transaction) money.Cents {
	var sum money.Cents
	for index := range transactions {
		sum += transactions[index].Amount
	}
	return sum
}

func totalUntil(transactions []Transaction, last calendar.Month) money.Cents {
	var sum money.Cents
	for index := range transactions {
		if transactions[index].Date.Month().Compare(last) <= 0 {
			sum += transactions[index].Amount
		}
	}
	return sum
}

// mark adds a mark that still fits in a description.
func mark(description, suffix string) string {
	if strings.HasSuffix(description, suffix) {
		return description
	}
	runes := []rune(description)
	limit := MaxDescriptionLength - len([]rune(suffix))
	return string(runes[:min(len(runes), limit)]) + suffix
}
