package instant

import (
	"math"
	"time"
)

func FromDateTimeImpl(y, mo, d, h, mi, s, ms int64) float64 {
	dt := time.Date(int(y), time.Month(mo), int(d), int(h), int(mi), int(s), int(ms)*1_000_000, time.UTC)
	return float64(dt.UnixMilli())
}

func ToDateTimeImpl(ctor func(int64) func(int64) func(int64) func(int64) func(int64) func(int64) func(int64) any, instant float64) any {
	dt := time.UnixMilli(int64(math.Trunc(instant))).UTC()
	return ctor(int64(dt.Year()))(int64(dt.Month()))(int64(dt.Day()))(int64(dt.Hour()))(int64(dt.Minute()))(int64(dt.Second()))(int64(dt.Nanosecond() / 1_000_000))
}
