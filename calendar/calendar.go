// Package calendar represents days and months without a time zone, as a
// financial record needs them.
package calendar

import (
	"cmp"
	"errors"
	"fmt"
	"time"
)

// Years accepted from the outside. They leave room for any plan in months.
const (
	MinYear = 1900
	MaxYear = 2200
)

const (
	monthLayout   = "2006-01"
	monthsPerYear = 12
)

// Errors reported by this package.
var (
	ErrInvalidDate  = errors.New("invalid date")
	ErrInvalidMonth = errors.New("invalid month")
)

// Month is a month of a year. The zero value is invalid.
type Month struct {
	year  int
	month time.Month
}

// ParseMonth reads a month such as "2026-04".
func ParseMonth(text string) (Month, error) {
	parsed, err := time.Parse(monthLayout, text)
	if err != nil || !acceptedYear(parsed) {
		return Month{}, fmt.Errorf("%w: %.20q", ErrInvalidMonth, text)
	}
	return MonthOf(parsed), nil
}

// MonthOf returns the month an instant falls in, in its own time zone.
func MonthOf(instant time.Time) Month {
	return Month{year: instant.Year(), month: instant.Month()}
}

// AddMonths moves the month forward, or backward when the count is negative.
func (m Month) AddMonths(count int) Month {
	return MonthOf(time.Date(m.year, m.month+time.Month(count), 1, 0, 0, 0, 0, time.UTC))
}

// Until counts the months up to another one. It is negative for a past month.
func (m Month) Until(other Month) int {
	return (other.year-m.year)*monthsPerYear + int(other.month-m.month)
}

// Day returns a day of this month, or its last day when the month is shorter.
func (m Month) Day(day int) Date {
	last := time.Date(m.year, m.month+1, 0, 0, 0, 0, 0, time.UTC).Day()
	return Date{year: m.year, month: m.month, day: max(1, min(day, last))}
}

// Year returns the year of the month.
func (m Month) Year() int { return m.year }

// Month returns the month within its year.
func (m Month) Month() time.Month { return m.month }

// Compare orders two months, as [cmp.Compare] does.
func (m Month) Compare(other Month) int {
	return cmp.Or(cmp.Compare(m.year, other.year), cmp.Compare(m.month, other.month))
}

// IsZero tells whether the month was never set.
func (m Month) IsZero() bool { return m == Month{} }

// String returns the month as "2026-04".
func (m Month) String() string {
	return fmt.Sprintf("%04d-%02d", m.year, int(m.month))
}

// MarshalText writes the month as [Month.String] does.
func (m Month) MarshalText() ([]byte, error) { return []byte(m.String()), nil }

// UnmarshalText reads the month as [ParseMonth] does.
func (m *Month) UnmarshalText(text []byte) error {
	parsed, err := ParseMonth(string(text))
	if err != nil {
		return err
	}
	*m = parsed
	return nil
}

// Date is a day of the calendar. The zero value is invalid.
type Date struct {
	year  int
	month time.Month
	day   int
}

// ParseDate reads a day such as "2026-04-15", which must exist.
func ParseDate(text string) (Date, error) {
	parsed, err := time.Parse(time.DateOnly, text)
	if err != nil || !acceptedYear(parsed) {
		return Date{}, fmt.Errorf("%w: %.20q", ErrInvalidDate, text)
	}
	return DateOf(parsed), nil
}

// DateOf returns the day an instant falls in, in its own time zone.
func DateOf(instant time.Time) Date {
	year, month, day := instant.Date()
	return Date{year: year, month: month, day: day}
}

// AddMonths keeps the day of the month, or takes the last one when the target
// month is shorter: January 31 plus one month is the last day of February.
func (d Date) AddMonths(count int) Date {
	return d.Month().AddMonths(count).Day(d.day)
}

// Month returns the month the day belongs to.
func (d Date) Month() Month { return Month{year: d.year, month: d.month} }

// Time returns the start of the day in UTC, the form databases exchange.
func (d Date) Time() time.Time {
	return time.Date(d.year, d.month, d.day, 0, 0, 0, 0, time.UTC)
}

// Compare orders two days, as [cmp.Compare] does.
func (d Date) Compare(other Date) int {
	return cmp.Or(d.Month().Compare(other.Month()), cmp.Compare(d.day, other.day))
}

// IsZero tells whether the day was never set.
func (d Date) IsZero() bool { return d == Date{} }

// String returns the day as "2026-04-15".
func (d Date) String() string {
	return fmt.Sprintf("%04d-%02d-%02d", d.year, int(d.month), d.day)
}

// MarshalText writes the day as [Date.String] does.
func (d Date) MarshalText() ([]byte, error) { return []byte(d.String()), nil }

// UnmarshalText reads the day as [ParseDate] does.
func (d *Date) UnmarshalText(text []byte) error {
	parsed, err := ParseDate(string(text))
	if err != nil {
		return err
	}
	*d = parsed
	return nil
}

func acceptedYear(instant time.Time) bool {
	return instant.Year() >= MinYear && instant.Year() <= MaxYear
}
