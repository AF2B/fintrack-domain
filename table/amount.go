package table

import (
	"math"
	"strconv"
	"strings"

	"github.com/AF2B/fintrack-domain/money"
)

const (
	centsPerReal = 100
	// centTolerance accepts the noise a float64 adds to a decimal amount.
	centTolerance = 1e-3

	groupSize     = 3
	decimalBase   = 10
	decimalPlaces = 2
	// maxAmountDigits is far above any accepted amount, and fits in an int64.
	maxAmountDigits = 16
)

// amountMarks are written around an amount and do not change it, except for the
// sign that some banks put in parentheses.
var amountMarks = strings.NewReplacer("(-)", "-", "(+)", "", "r$", "", "brl", "", "+", "", " ", "", "\u00a0", "", "\u202f", "")

// printedMinus changes what a text editor writes for the minus: its own sign, an en
// dash or an em dash.
var printedMinus = strings.NewReplacer("\u2212", "-", "\u2013", "-", "\u2014", "-")

// directionMarks are written after an amount to tell a debit from a credit. The
// longest ones come first.
var directionMarks = [...]struct {
	suffix  string
	isDebit bool
}{{"db", true}, {"dr", true}, {"cr", false}, {"d", true}, {"-", true}, {"c", false}}

// Amounts reads the amounts of some columns. The zero value reads them as a
// Brazilian writes: "1.234" is a thousand.
type Amounts struct {
	// commaGroups tells that the comma separates thousands, as in English.
	commaGroups bool
}

// AmountsOf learns from the columns how their amounts are written. Most amounts
// speak for themselves, such as "1,234.56"; they decide for the few that do not,
// such as "1,234".
func (s *Sheet) AmountsOf(columns ...int) Amounts {
	commaDecimals, dotDecimals := 0, 0
	for index := range s.Rows {
		for _, column := range columns {
			cell := s.Rows[index].Cell(column)
			if cell.IsNumber {
				continue
			}
			digits, _ := unsigned(cell.Text)
			switch decimalSeparator(digits) {
			case ',':
				commaDecimals++
			case '.':
				dotDecimals++
			}
		}
	}
	return Amounts{commaGroups: dotDecimals > 0 && commaDecimals == 0}
}

// Parse returns the amount of a cell, negative when it is written "-1,00",
// "(1,00)" or "1,00 D", as banks do for a debit. False means that the cell has
// no amount, or one that is not a whole number of cents: nothing is rounded.
func (a Amounts) Parse(cell Cell) (money.Cents, bool) {
	if cell.IsNumber {
		return parseNumber(cell.Text)
	}
	digits, isNegative := unsigned(cell.Text)
	whole, fraction, valid := a.split(digits)
	if !valid {
		return 0, false
	}
	cents, err := strconv.ParseInt(whole+fraction, decimalBase, 64)
	if err != nil || cents > int64(money.MaxAmount) {
		return 0, false
	}
	if isNegative {
		cents = -cents
	}
	return money.Cents(cents), true
}

// parseNumber reads a number that the file already holds as one.
func parseNumber(text string) (money.Cents, bool) {
	reais, err := strconv.ParseFloat(text, 64)
	if err != nil {
		return 0, false
	}
	cents := math.Round(reais * centsPerReal)
	if math.IsNaN(cents) || math.Abs(cents) > float64(money.MaxAmount) ||
		math.Abs(reais*centsPerReal-cents) > centTolerance {
		return 0, false
	}
	return money.Cents(cents), true
}

// unsigned takes out everything that is not a digit or a separator, and tells
// whether the amount is negative.
func unsigned(text string) (digits string, isNegative bool) {
	digits = strings.ToLower(strings.TrimSpace(text))
	digits = printedMinus.Replace(digits)
	digits = amountMarks.Replace(digits) // before the parentheses: "R$ (1,00)"
	if inner, found := strings.CutPrefix(digits, "("); found && strings.HasSuffix(inner, ")") {
		digits, isNegative = strings.TrimSuffix(inner, ")"), true
	}
	for _, mark := range directionMarks {
		if rest, found := strings.CutSuffix(digits, mark.suffix); found {
			digits, isNegative = rest, isNegative || mark.isDebit
			break
		}
	}
	if rest, found := strings.CutPrefix(digits, "-"); found {
		digits, isNegative = rest, true
	}
	return digits, isNegative
}

// split divides an amount into reais and exactly two digits of cents.
func (a Amounts) split(digits string) (whole, fraction string, valid bool) {
	separator := decimalSeparator(digits)
	if separator == 0 && looksGrouped(digits) {
		// One separator and three digits: only the convention tells what it is.
		groups := byte('.')
		if a.commaGroups {
			groups = ','
		}
		if strings.IndexByte(digits, groups) < 0 {
			return "", "", false
		}
	}
	whole = digits
	if separator != 0 {
		position := strings.LastIndexByte(digits, separator)
		whole, fraction = digits[:position], digits[position+1:]
		if whole == "" && fraction != "" {
			whole = "0" // ",50"
		}
	}
	whole, valid = joinGroups(whole)
	if !valid || !areDigits(fraction) {
		return "", "", false
	}
	// More places are fine as long as they add nothing: "10,5000".
	if len(fraction) > decimalPlaces {
		if strings.Trim(fraction[decimalPlaces:], "0") != "" {
			return "", "", false
		}
		fraction = fraction[:decimalPlaces]
	}
	fraction += "00"[len(fraction):]
	return whole, fraction, len(whole) <= maxAmountDigits
}

// decimalSeparator returns the separator of the cents, or zero when there is
// none or it cannot be told from a separator of thousands.
func decimalSeparator(digits string) byte {
	last := strings.LastIndexAny(digits, ".,")
	if last < 0 {
		return 0
	}
	separator := digits[last]
	hasBoth := strings.Contains(digits, ".") && strings.Contains(digits, ",")
	isRepeated := strings.IndexByte(digits, separator) != last
	if isRepeated || (!hasBoth && looksGrouped(digits)) {
		return 0
	}
	return separator
}

// looksGrouped tells an amount with one separator and three digits after it,
// such as "1.234". It may be a thousand, or one with three decimal places.
func looksGrouped(digits string) bool {
	digits = strings.TrimPrefix(digits, "-")
	position := strings.IndexAny(digits, ".,")
	return position > 0 && position <= groupSize && digits[0] != '0' &&
		len(digits) == position+1+groupSize &&
		areDigits(digits[:position]) && areDigits(digits[position+1:])
}

// joinGroups takes out the separators of thousands, which must be in the right
// places and all the same.
func joinGroups(whole string) (string, bool) {
	position := strings.IndexAny(whole, ".,")
	if position < 0 {
		return whole, whole != "" && areDigits(whole)
	}
	groups := strings.Split(whole, whole[position:position+1])
	if len(groups[0]) == 0 || len(groups[0]) > groupSize {
		return "", false
	}
	for index, group := range groups {
		if !areDigits(group) || (index > 0 && len(group) != groupSize) {
			return "", false
		}
	}
	return strings.Join(groups, ""), true
}

func areDigits(text string) bool {
	for index := range len(text) {
		if text[index] < '0' || text[index] > '9' {
			return false
		}
	}
	return true
}
