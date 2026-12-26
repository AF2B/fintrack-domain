package table

import (
	"fmt"
	"strconv"
	"strings"
	"time"
	"unicode"
	"unicode/utf8"

	"github.com/xuri/excelize/v2"

	"github.com/AF2B/fintrack-domain/calendar"
)

const (
	dateParts    = 3
	monthParts   = 2
	yearDigits   = 4
	shortYear    = 2
	monthLetters = 3
	lastMonth    = 12
	// ordinal is in "1º de abril", and counts as a letter.
	ordinal = 'º'
	// compactLayout is a date without separators, as some banks write it.
	compactLayout = "20060102"
	// lastSerial is the last day that Excel knows: 31/12/9999.
	lastSerial = 2_958_465

	// A year of two digits is of this century up to centuryTurn.
	centuryTurn     = 70
	thisCentury     = 2000
	previousCentury = 1900
)

// monthNames gives the month by the start of its name, in Portuguese and in
// English.
var monthNames = map[string]time.Month{
	"jan": time.January, "fev": time.February, "feb": time.February, "mar": time.March,
	"abr": time.April, "apr": time.April, "mai": time.May, "may": time.May,
	"jun": time.June, "jul": time.July, "ago": time.August, "aug": time.August,
	"set": time.September, "sep": time.September, "out": time.October, "oct": time.October,
	"nov": time.November, "dez": time.December, "dec": time.December,
}

// weekdays may come around a date, and say nothing that the date does not.
var weekdays = map[string]bool{
	"feira": true, "domingo": true, "segunda": true, "terça": true, "quarta": true, "quinta": true,
	"sexta": true, "sábado": true, "sabado": true,
	"dom": true, "seg": true, "ter": true, "qua": true, "qui": true, "sex": true, "sáb": true, "sab": true,
	"sunday": true, "monday": true, "tuesday": true, "wednesday": true, "thursday": true, "friday": true,
	"saturday": true, "sun": true, "mon": true, "tue": true, "wed": true, "thu": true, "fri": true, "sat": true,
}

// Dates reads the dates of a column. The zero value reads "04/05/2026" as a
// Brazilian does: the fourth of May.
type Dates struct {
	from1904   bool
	monthFirst bool
}

// DatesOf learns from a column how its dates are written. The month only comes
// first when some date cannot be read otherwise, such as "04/15/2026", and none
// denies it.
func (s *Sheet) DatesOf(column int) Dates {
	dayFirst, monthFirst := false, false
	for index := range s.Rows {
		cell := s.Rows[index].Cell(column)
		parts := split(cell.Text)
		if cell.IsNumber || len(parts) != dateParts || len(parts[0]) == yearDigits {
			continue
		}
		first, firstErr := strconv.Atoi(parts[0])
		second, secondErr := strconv.Atoi(parts[1])
		if firstErr != nil || secondErr != nil {
			continue
		}
		dayFirst = dayFirst || first > lastMonth
		monthFirst = monthFirst || second > lastMonth
	}
	return Dates{from1904: s.from1904, monthFirst: monthFirst && !dayFirst}
}

// Parse returns the day of a cell: a date of Excel, "2026-04-15", "15/04/2026",
// "15/04/26", "15 de abril de 2026" and the like, with or without the time.
// False means that the cell has no date.
func (d Dates) Parse(cell Cell) (calendar.Date, bool) {
	if instant, err := time.Parse(compactLayout, cell.Text); err == nil {
		return checked(instant.Year(), int(instant.Month()), instant.Day())
	}
	if cell.IsNumber {
		return d.parseSerial(cell.Text)
	}
	parts := split(cell.Text)
	if len(parts) != dateParts {
		return calendar.Date{}, false
	}
	if len(parts[0]) == yearDigits {
		return assemble(parts[0], parts[1], parts[2])
	}
	day, month := parts[0], parts[1]
	if first, _ := utf8.DecodeRuneInString(day); d.monthFirst || unicode.IsLetter(first) {
		day, month = month, day
	}
	return assemble(parts[2], month, day)
}

// ParseMonth returns the month of a cell: "2026-04", "04/2026", "abril de 2026",
// or the month of a date. False means that the cell has none.
func (d Dates) ParseMonth(cell Cell) (calendar.Month, bool) {
	parts := split(cell.Text)
	if cell.IsNumber || len(parts) != monthParts {
		date, valid := d.Parse(cell)
		return date.Month(), valid
	}
	year, month := parts[1], parts[0]
	if len(parts[0]) == yearDigits {
		year, month = parts[0], parts[1]
	}
	date, valid := assemble(year, month, "1")
	return date.Month(), valid
}

// parseSerial reads the number of days that Excel keeps for a date.
func (d Dates) parseSerial(text string) (calendar.Date, bool) {
	serial, err := strconv.ParseFloat(text, 64)
	if err != nil || serial > lastSerial {
		return calendar.Date{}, false
	}
	instant, err := excelize.ExcelDateToTime(serial, d.from1904)
	if err != nil {
		return calendar.Date{}, false
	}
	return checked(instant.Year(), int(instant.Month()), instant.Day())
}

// split returns the parts of a date, without the time, the day of the week and the
// words that join them.
func split(text string) []string {
	if clock := strings.IndexByte(text, ':'); clock >= 0 {
		start := strings.LastIndexAny(text[:clock], " T,")
		if start < 0 {
			return nil
		}
		text = text[:start]
	}
	parts := strings.FieldsFunc(text, func(letter rune) bool {
		return letter == ordinal || (!unicode.IsLetter(letter) && !unicode.IsDigit(letter))
	})
	kept := parts[:0]
	for _, part := range parts {
		if !isJoining(part) && !isHour(part) && !weekdays[strings.ToLower(part)] {
			kept = append(kept, part)
		}
	}
	return kept
}

// isJoining tells the words of "15 de abril de 2026 às 10:30" that say nothing.
func isJoining(part string) bool {
	return strings.EqualFold(part, "de") || strings.EqualFold(part, "às") || strings.EqualFold(part, "as")
}

// isHour tells a time such as "10h30" or "10h", which has no colon.
func isHour(part string) bool {
	hours, minutes, found := strings.Cut(strings.ToLower(part), "h")
	return found && hours != "" && areDigits(hours) && areDigits(minutes)
}

func assemble(yearText, monthText, dayText string) (calendar.Date, bool) {
	year, yearErr := strconv.Atoi(yearText)
	month, isMonth := monthOf(monthText)
	day, dayErr := strconv.Atoi(dayText)
	if yearErr != nil || !isMonth || dayErr != nil {
		return calendar.Date{}, false
	}
	switch {
	case len(yearText) == shortYear && year < centuryTurn:
		year += thisCentury
	case len(yearText) == shortYear:
		year += previousCentury
	case len(yearText) != yearDigits:
		return calendar.Date{}, false
	}
	return checked(year, int(month), day)
}

// monthOf reads a month by its number or by its name.
func monthOf(text string) (time.Month, bool) {
	if number, err := strconv.Atoi(text); err == nil {
		return time.Month(number), true
	}
	if len(text) < monthLetters {
		return 0, false
	}
	month, exists := monthNames[strings.ToLower(text[:monthLetters])]
	return month, exists
}

// checked refuses a day that does not exist, and applies the limits of
// [calendar.ParseDate].
func checked(year, month, day int) (calendar.Date, bool) {
	date, err := calendar.ParseDate(fmt.Sprintf("%04d-%02d-%02d", year, month, day))
	return date, err == nil
}
