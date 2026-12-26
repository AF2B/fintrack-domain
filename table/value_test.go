package table_test

import (
	"fmt"
	"strings"
	"testing"
	"time"

	"github.com/stretchr/testify/require"

	"github.com/AF2B/fintrack-domain/calendar"
	"github.com/AF2B/fintrack-domain/money"
	"github.com/AF2B/fintrack-domain/table"
)

func TestAmounts(t *testing.T) {
	accepted := map[string]money.Cents{
		"10": 1000, "10,5": 1050, "10,50": 1050, "10.50": 1050, "0,01": 1, "0.5": 50,
		"1.234": 123400, "1.234,56": 123456, "1,234.56": 123456, "1.234.567": 123456700,
		"1.234.567,89": 123456789, "R$ 1.234,56": 123456, "R$\u00a010,50": 1050, "10,5000": 1050,
		"-10,50": -1050, "- R$ 10,50": -1050, "R$ -10,50": -1050, "(10,50)": -1050, "10,50-": -1050,
		"(R$ 10,50)": -1050, "R$ (10,50)": -1050, "BRL (1.234,56)": -123456,
		"\u221210,50": -1050, "\u201310,50": -1050, "\u2014 10,50": -1050, "10,50\u2013": -1050, "10,50 D": -1050, "10,50 C": 1050, "+10,50": 1050,
		",50": 50, ".5": 50, "-,50": -50, "R$ ,05": 5,
		"10,50 (-)": -1050, "10,50 (+)": 1050,
		"10,50 DB": -1050, "10,50DR": -1050, "10,50 CR": 1050,
	}
	for text, want := range accepted {
		got, valid := table.Amounts{}.Parse(table.Cell{Text: text})
		require.True(t, valid, text)
		require.Equal(t, want, got, text)
	}
	for _, text := range []string{
		"", "-", "R$", "abc", "10,505", "1,234", "1.23.456", "12.34,56", "1.234,567", "1,2,3", ".", ",", "-,", ",505",
		"1e3", "10,50x", "99999999999999999999", "1000000000,01", "D", "()",
	} {
		_, valid := table.Amounts{}.Parse(table.Cell{Text: text})
		require.False(t, valid, text)
	}
}

func TestNumbersAreNeverRounded(t *testing.T) {
	for text, want := range map[string]money.Cents{"1234.56": 123456, "0.30000000000000004": 30, "-1.5E+3": -150000} {
		got, valid := table.Amounts{}.Parse(table.Cell{Text: text, IsNumber: true})
		require.True(t, valid, text)
		require.Equal(t, want, got, text)
	}
	for _, text := range []string{"1.234", "1.005", "1e30", "NaN"} {
		_, valid := table.Amounts{}.Parse(table.Cell{Text: text, IsNumber: true})
		require.False(t, valid, text)
	}
}

// "1,234" is a thousand only in a column that writes cents after a dot.
func TestAmountsFollowTheColumn(t *testing.T) {
	english := column("1,234", "10.50")
	got, valid := english.AmountsOf(0).Parse(table.Cell{Text: "1,234"})
	require.True(t, valid)
	require.Equal(t, money.Cents(123400), got)
	_, valid = english.AmountsOf(0).Parse(table.Cell{Text: "1.234"})
	require.False(t, valid)

	mixed := column("1,234", "10.50", "10,50")
	_, valid = mixed.AmountsOf(0).Parse(table.Cell{Text: "1,234"})
	require.False(t, valid)
}

func TestDates(t *testing.T) {
	const want = "2026-04-05"
	for _, text := range []string{
		"2026-04-05", "2026/04/05", "2026-04-05T10:30:00Z", "2026-04-05 10:30", "20260405", "05/04/2026",
		"5/4/2026", "05/04/26", "05-04-2026", "05.04.2026", "05/04/2026 10:30:15", "05/abr/2026", "5 abr 2026",
		"5 de abril de 2026", "Apr 5, 2026", "5 April 2026",
		"domingo, 5 de abril de 2026", "Dom 05/04/2026", "05/04/2026 (dom)", "Sunday, April 5, 2026",
		"05/04/2026 às 10:30", "5 de abril de 2026 às 10:30", "05/04/2026 10h30", "05/04/2026 às 10h",
	} {
		got, valid := table.Dates{}.Parse(table.Cell{Text: text})
		require.True(t, valid, text)
		require.Equal(t, want, got.String(), text)
	}
	for _, text := range []string{"1º/04/2026", "1º de abril de 2026", "1° de abril de 2026"} {
		got, valid := table.Dates{}.Parse(table.Cell{Text: text})
		require.True(t, valid, text)
		require.Equal(t, "2026-04-01", got.String(), text)
	}
	serial, valid := table.Dates{}.Parse(table.Cell{Text: "46117", IsNumber: true})
	require.True(t, valid)
	require.Equal(t, want, serial.String())

	for _, text := range []string{
		"", "Total", "31/02/2026", "2026-13-01", "04/15/2026", "05/04", "1/1/1", "10:30", "5 xyz 2026", "46117",
		"Sexto 05/04/2026",
	} {
		_, valid := table.Dates{}.Parse(table.Cell{Text: text})
		require.False(t, valid, text)
	}
	_, valid = table.Dates{}.Parse(table.Cell{Text: "3000000", IsNumber: true})
	require.False(t, valid)
}

func TestDatesFollowTheColumn(t *testing.T) {
	tests := map[string]struct {
		column []string
		want   string
	}{
		"nothing tells":       {[]string{"04/05/2026"}, "2026-05-04"},
		"some day is a month": {[]string{"04/05/2026", "04/15/2026"}, "2026-04-05"},
		"both ways":           {[]string{"04/05/2026", "04/15/2026", "15/04/2026"}, "2026-05-04"},
	}
	for name, test := range tests {
		t.Run(name, func(t *testing.T) {
			got, valid := column(test.column...).DatesOf(0).Parse(table.Cell{Text: test.column[0]})
			require.True(t, valid)
			require.Equal(t, test.want, got.String())
		})
	}
}

func TestMonths(t *testing.T) {
	for _, text := range []string{"2026-04", "04/2026", "4/26", "abr/2026", "Abril de 2026", "2026-04-15", "15/04/2026"} {
		got, valid := table.Dates{}.ParseMonth(table.Cell{Text: text})
		require.True(t, valid, text)
		require.Equal(t, "2026-04", got.String(), text)
	}
	for _, text := range []string{"", "2026", "13/2026", "2026-13", "abril"} {
		_, valid := table.Dates{}.ParseMonth(table.Cell{Text: text})
		require.False(t, valid, text)
	}
}

func TestFold(t *testing.T) {
	for name, want := range map[string]string{
		"Valor (R$)": "valor", " VALOR: ": "valor", "Descrição": "descricao", "Data_Mov.": "data mov", "(": "",
	} {
		require.Equal(t, want, table.Fold(name), name)
	}
}

// Every way of writing an amount gives back the same cents.
func FuzzWrittenAmountReadsBack(f *testing.F) {
	f.Add(int64(123456), false)
	f.Add(int64(100_000), true)
	f.Add(int64(money.MaxAmount), false)
	f.Fuzz(func(t *testing.T, cents int64, isNegative bool) {
		if cents < 0 || cents > int64(money.MaxAmount) {
			return
		}
		amount := money.Cents(cents)
		if isNegative {
			amount = -amount
		}
		brazilian := amount.String()
		english := strings.NewReplacer(".", ",", ",", ".").Replace(brazilian)
		plain := strings.ReplaceAll(brazilian, ".", "")
		for _, text := range []string{brazilian, english, plain} {
			got, valid := table.Amounts{}.Parse(table.Cell{Text: text})
			require.True(t, valid, text)
			require.Equal(t, amount, got, text)
		}
	})
}

func FuzzAmountStaysInRange(f *testing.F) {
	for _, text := range []string{"1.234,56", "1,234", "(1)", "1e9", "-.5"} {
		f.Add(text, true)
		f.Add(text, false)
	}
	f.Fuzz(func(t *testing.T, text string, isNumber bool) {
		amount, valid := table.Amounts{}.Parse(table.Cell{Text: text, IsNumber: isNumber})
		if valid {
			require.LessOrEqual(t, max(amount, -amount), money.MaxAmount)
		}
	})
}

// The long date of Excel starts with the day of the week.
func TestDatesWithTheDayOfTheWeek(t *testing.T) {
	for index, name := range []string{
		"segunda-feira", "terça-feira", "quarta-feira", "quinta-feira", "SEXTA-FEIRA", "sábado", "domingo",
		"seg", "ter", "qua", "qui", "sex", "sáb", "dom", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun",
	} {
		day := index%7 + 6
		got, valid := table.Dates{}.Parse(table.Cell{Text: fmt.Sprintf("%s, %d de abril de 2026", name, day)})
		require.True(t, valid, name)
		require.Equal(t, fmt.Sprintf("2026-04-%02d", day), got.String())
	}
}

// Every day of the accepted years reads back, in each order.
func TestEveryDayReadsBack(t *testing.T) {
	for _, order := range []struct{ layout, evidence string }{
		{"02/01/2006", "31/01/2026"}, {"01/02/2006", "01/31/2026"}, {"2006-01-02", ""}, {"2/Jan/2006", ""},
	} {
		dates := column(order.evidence).DatesOf(0)
		for day := time.Date(calendar.MinYear, 1, 1, 0, 0, 0, 0, time.UTC); day.Year() <= calendar.MaxYear; day = day.AddDate(0, 0, 1) {
			got, valid := dates.Parse(table.Cell{Text: day.Format(order.layout)})
			if !valid || got.String() != day.Format(time.DateOnly) {
				t.Fatalf("%s as %s: %v", day.Format(time.DateOnly), order.layout, got)
			}
		}
	}
}

func FuzzDate(f *testing.F) {
	for _, text := range []string{"15/04/2026", "2026-04-15T10:00", "15 de abril de 2026", ":", "46127", "1::"} {
		f.Add(text, true)
		f.Add(text, false)
	}
	f.Fuzz(func(t *testing.T, text string, isNumber bool) {
		cell := table.Cell{Text: text, IsNumber: isNumber}
		date, valid := table.Dates{}.Parse(cell)
		if !valid {
			return
		}
		again, err := calendar.ParseDate(date.String())
		require.NoError(t, err)
		require.Equal(t, date, again)
		month, valid := table.Dates{}.ParseMonth(cell)
		require.True(t, valid, fmt.Sprint(cell))
		require.Equal(t, date.Month(), month)
	})
}

func column(values ...string) *table.Sheet {
	sheet := &table.Sheet{Rows: make([]table.Row, len(values))}
	for index, value := range values {
		sheet.Rows[index] = table.Row{Number: index + 1, Cells: []table.Cell{{Text: value}}}
	}
	return sheet
}
