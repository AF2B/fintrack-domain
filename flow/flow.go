// Package flow tells money that comes in from money that goes out.
package flow

import (
	"errors"
	"fmt"
)

// Stored codes and the labels a person reads.
const (
	codeIncome   = "entrada"
	codeExpense  = "saida"
	labelIncome  = "Entrada"
	labelExpense = "Saída"
	invalid      = "invalid"
)

// ErrUnknownDirection reports a text that names no direction.
var ErrUnknownDirection = errors.New("unknown direction")

// Direction is the closed set of directions money can take.
type Direction uint8

// Every direction. The zero value is invalid on purpose.
const (
	Income Direction = iota + 1
	Expense
)

// Parse reads a stored code.
func Parse(code string) (Direction, error) {
	switch code {
	case codeIncome:
		return Income, nil
	case codeExpense:
		return Expense, nil
	default:
		return 0, fmt.Errorf("%w: %.20q", ErrUnknownDirection, code)
	}
}

// ParseLabel reads the label of a spreadsheet cell.
func ParseLabel(label string) (Direction, error) {
	switch label {
	case labelIncome:
		return Income, nil
	case labelExpense:
		return Expense, nil
	default:
		return 0, fmt.Errorf("%w: %.20q", ErrUnknownDirection, label)
	}
}

// String returns the stored code.
func (d Direction) String() string {
	switch d {
	case Income:
		return codeIncome
	case Expense:
		return codeExpense
	}
	return invalid
}

// Label returns the text a person reads.
func (d Direction) Label() string {
	switch d {
	case Income:
		return labelIncome
	case Expense:
		return labelExpense
	}
	return invalid
}

// MarshalText writes the stored code.
func (d Direction) MarshalText() ([]byte, error) {
	if _, err := Parse(d.String()); err != nil {
		return nil, err
	}
	return []byte(d.String()), nil
}

// UnmarshalText reads the stored code.
func (d *Direction) UnmarshalText(code []byte) error {
	parsed, err := Parse(string(code))
	if err != nil {
		return err
	}
	*d = parsed
	return nil
}
