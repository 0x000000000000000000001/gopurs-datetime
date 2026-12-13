package datetime

import (
	"math"
	"time"
)

const maxTimeClipMs = 8640000000000000.0

type DateTimeRecord struct {
	Year        int64
	Month       int64
	Day         int64
	Hour        int64
	Minute      int64
	Second      int64
	Millisecond int64
}

func createUTC(rec DateTimeRecord) time.Time {
	return time.Date(
		int(rec.Year),
		time.Month(rec.Month),
		int(rec.Day),
		int(rec.Hour),
		int(rec.Minute),
		int(rec.Second),
		int(rec.Millisecond)*1_000_000,
		time.UTC,
	)
}

func CalcDiff(rec1, rec2 DateTimeRecord) float64 {
	return float64(createUTC(rec1).UnixMilli() - createUTC(rec2).UnixMilli())
}

func AdjustImpl(just func(DateTimeRecord) any, nothing any, offset float64, rec DateTimeRecord) any {
	if math.IsNaN(offset) || math.IsInf(offset, 0) {
		return nothing
	}
	sum := float64(createUTC(rec).UnixMilli()) + offset
	if math.IsNaN(sum) || math.IsInf(sum, 0) || math.Abs(sum) > maxTimeClipMs {
		return nothing
	}
	dt := time.UnixMilli(int64(math.Trunc(sum))).UTC()
	return just(DateTimeRecord{
		Year:        int64(dt.Year()),
		Month:       int64(dt.Month()),
		Day:         int64(dt.Day()),
		Hour:        int64(dt.Hour()),
		Minute:      int64(dt.Minute()),
		Second:      int64(dt.Second()),
		Millisecond: int64(dt.Nanosecond() / 1_000_000),
	})
}
