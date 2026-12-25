package calendar_test

import (
	"encoding/json"
	"testing"
	"time"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
)

func TestDateAddMonthsClampsToTheEndOfTheMonth(t *testing.T) {
	tests := []struct {
		start  string
		months int
		want   string
	}{
		{"2026-04-15", 1, "2026-05-15"},
		{"2026-01-31", 1, "2026-02-28"},
		{"2028-01-31", 1, "2028-02-29"},
		{"2026-01-31", 2, "2026-03-31"},
		{"2026-12-31", 1, "2027-01-31"},
		{"2026-03-31", -1, "2026-02-28"},
	}
	for _, test := range tests {
		t.Run(test.start, func(t *testing.T) {
			require.Equal(t, test.want, date(t, test.start).AddMonths(test.months).String())
		})
	}
}

func TestMonthArithmetic(t *testing.T) {
	april := month(t, "2026-04")

	require.Equal(t, "2027-01", april.AddMonths(9).String())
	require.Equal(t, "2025-12", april.AddMonths(-4).String())
	require.Equal(t, 8, april.Until(month(t, "2026-12")))
	require.Equal(t, -4, april.Until(month(t, "2025-12")))
	require.Equal(t, "2026-04-30", april.Day(31).String())
	require.Negative(t, april.Compare(month(t, "2026-05")))
	require.Zero(t, april.Compare(month(t, "2026-04")))
}

func TestParseRefusesWhatDoesNotExist(t *testing.T) {
	for _, text := range []string{"", "2026-02-30", "2026-4-1", "0001-01-01", "2026-01-01T00:00:00Z"} {
		_, err := calendar.ParseDate(text)
		require.ErrorIs(t, err, calendar.ErrInvalidDate, text)
	}
	for _, text := range []string{"", "2026-13", "2026-04-01", "9999-01"} {
		_, err := calendar.ParseMonth(text)
		require.ErrorIs(t, err, calendar.ErrInvalidMonth, text)
	}
}

func TestJSONRoundTrip(t *testing.T) {
	type record struct {
		Day   calendar.Date  `json:"day"`
		Month calendar.Month `json:"month"`
	}
	want := record{Day: date(t, "2026-04-15"), Month: month(t, "2026-04")}

	encoded, err := json.Marshal(want)
	require.NoError(t, err)
	require.JSONEq(t, `{"day":"2026-04-15","month":"2026-04"}`, string(encoded))

	var got record
	require.NoError(t, json.Unmarshal(encoded, &got))
	require.Equal(t, want, got)
	require.Error(t, json.Unmarshal([]byte(`{"day":"2026-02-30"}`), &got))
}

func TestDateOfUsesTheZoneOfTheInstant(t *testing.T) {
	saoPaulo := time.FixedZone("-03", -3*60*60)
	instant := time.Date(2026, time.May, 1, 1, 0, 0, 0, time.UTC)

	require.Equal(t, "2026-05-01", calendar.DateOf(instant).String())
	require.Equal(t, "2026-04-30", calendar.DateOf(instant.In(saoPaulo)).String())
}

func FuzzAddMonthsKeepsTheDayWhenItExists(f *testing.F) {
	f.Add("2026-01-31", 1)
	f.Add("2028-02-29", 12)
	f.Fuzz(func(t *testing.T, text string, months int) {
		start, err := calendar.ParseDate(text)
		if err != nil || months < -1200 || months > 1200 {
			return
		}
		moved := start.AddMonths(months)

		require.Equal(t, months, start.Month().Until(moved.Month()))
		require.LessOrEqual(t, moved.Time().Day(), start.Time().Day())
		if moved.Time().Day() < start.Time().Day() {
			require.Equal(t, 1, moved.Time().AddDate(0, 0, 1).Day())
		}
	})
}

func FuzzParseDateRoundTrip(f *testing.F) {
	f.Add("2026-04-15")
	f.Fuzz(func(t *testing.T, text string) {
		parsed, err := calendar.ParseDate(text)
		if err == nil {
			require.Equal(t, text, parsed.String())
		}
	})
}

func date(t *testing.T, text string) calendar.Date {
	t.Helper()
	parsed, err := calendar.ParseDate(text)
	require.NoError(t, err)
	return parsed
}

func month(t *testing.T, text string) calendar.Month {
	t.Helper()
	parsed, err := calendar.ParseMonth(text)
	require.NoError(t, err)
	return parsed
}
