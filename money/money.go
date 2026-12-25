// Package money represents amounts in cents, so that no value is ever rounded
// by accident.
package money

import (
	"errors"
	"fmt"
	"math"
	"math/big"
	"math/bits"
	"strconv"
	"strings"
)

// MaxAmount is the largest amount one entry may carry: one billion reais. At
// this size, 92 million entries still fit in the sum of a [Cents].
const MaxAmount Cents = 100_000_000_000

const (
	centsPerReal    = 100
	currencyPrefix  = "R$ "
	thousandsGroup  = 3
	maxDecimalBytes = 64
	decimalBase     = 10
	// smallestDecimal is far below half a cent: anything smaller is zero.
	smallestDecimal = 1e-4
	half            = 2
)

// Errors reported by this package.
var (
	ErrOverflow       = errors.New("amount out of range")
	ErrInvalidDecimal = errors.New("invalid decimal amount")
	ErrInvalidSplit   = errors.New("amount cannot be split")
)

// Cents is an amount of money in cents of real.
type Cents int64

// Add sums two amounts. The error is [ErrOverflow] when the sum does not fit.
func (c Cents) Add(other Cents) (Cents, error) {
	sum := c + other
	if (other > 0 && sum < c) || (other < 0 && sum > c) {
		return 0, fmt.Errorf("%w: %d + %d", ErrOverflow, c, other)
	}
	return sum, nil
}

// Split divides an amount into parts whose sum is exactly the original. Every
// part is rounded down and the last one takes the difference.
//
// Parameters:
//   - parts: number of parts, at least 1 and at most one per cent
//
// The error is [ErrInvalidSplit] when some part would be zero.
func (c Cents) Split(parts int) ([]Cents, error) {
	if parts < 1 || c < Cents(parts) {
		return nil, fmt.Errorf("%w: %d cents in %d parts", ErrInvalidSplit, c, parts)
	}

	part := c / Cents(parts)
	split := make([]Cents, parts)
	for index := range split {
		split[index] = part
	}
	split[parts-1] = c - part*Cents(parts-1)
	return split, nil
}

// String formats the amount for a Brazilian reader: R$ 1.234,56.
func (c Cents) String() string {
	sign, magnitude := "", uint64(c) //nolint:gosec // a negative value is fixed below
	if c < 0 {
		sign, magnitude = "-", -magnitude
	}
	reais := strconv.FormatUint(magnitude/centsPerReal, decimalBase)

	var text strings.Builder
	text.Grow(len(sign) + len(currencyPrefix) + len(reais) + len(reais)/thousandsGroup + len(",00"))
	text.WriteString(sign)
	text.WriteString(currencyPrefix)
	for index, digit := range []byte(reais) {
		if index > 0 && (len(reais)-index)%thousandsGroup == 0 {
			text.WriteByte('.')
		}
		text.WriteByte(digit)
	}
	text.WriteByte(',')
	remainder := magnitude % centsPerReal
	text.WriteByte(byte('0' + remainder/decimalBase))
	text.WriteByte(byte('0' + remainder%decimalBase))
	return text.String()
}

// ParseDecimal converts a decimal number of reais, such as "33.335", rounding
// half a cent away from zero. It exists for files written with decimals.
//
// Parameters:
//   - text: number with "." as the decimal separator; an exponent is accepted
//
// The error is [ErrInvalidDecimal], or [ErrOverflow] above [MaxAmount].
func ParseDecimal(text string) (Cents, error) {
	if len(text) > maxDecimalBytes || strings.ContainsAny(text, "xXpP_/") {
		return 0, fmt.Errorf("%w: %.20q", ErrInvalidDecimal, text)
	}
	approximation, err := strconv.ParseFloat(text, 64)
	if errors.Is(err, strconv.ErrRange) {
		return 0, fmt.Errorf("%w: %q", ErrOverflow, text)
	}
	if err != nil || math.IsNaN(approximation) || math.IsInf(approximation, 0) {
		return 0, fmt.Errorf("%w: %q", ErrInvalidDecimal, text)
	}
	// Checked before the exact conversion: a huge exponent would exhaust the memory.
	magnitude := math.Abs(approximation)
	if magnitude < smallestDecimal {
		return 0, nil
	}
	if magnitude > float64(MaxAmount/centsPerReal) {
		return 0, fmt.Errorf("%w: %q", ErrOverflow, text)
	}

	exact, valid := new(big.Rat).SetString(text)
	if !valid {
		return 0, fmt.Errorf("%w: %q", ErrInvalidDecimal, text)
	}
	return roundToCents(exact), nil
}

// roundToCents rounds half away from zero.
func roundToCents(reais *big.Rat) Cents {
	doubled := new(big.Rat).Mul(reais, big.NewRat(centsPerReal*half, 1))
	halves := new(big.Int).Quo(doubled.Num(), doubled.Denom()).Int64()
	if halves < 0 {
		return Cents((halves - 1) / half)
	}
	return Cents((halves + 1) / half)
}

// BasisPoints is a proportion: 10,000 is 100%.
type BasisPoints int64

// Whole is the proportion of the total: 100%.
const Whole BasisPoints = 10_000

// Share returns how much of the whole the part is, rounded to the nearest
// basis point. It is zero when either value is not positive.
//
// Parameters:
//   - part: amount being measured; it may exceed the whole
//   - whole: amount that means 100%
func Share(part, whole Cents) BasisPoints {
	if part <= 0 || whole <= 0 {
		return 0
	}
	divisor := uint64(whole)
	high, low := bits.Mul64(uint64(part), uint64(Whole))
	low, carry := bits.Add64(low, divisor/half, 0)
	high += carry
	if high >= divisor {
		return math.MaxInt64
	}
	share, _ := bits.Div64(high, low, divisor)
	if share > math.MaxInt64 {
		return math.MaxInt64
	}
	return BasisPoints(share)
}
