package date

import "time"

func createDate(y, m, d int64) time.Time {
	return time.Date(int(y), time.Month(m), int(d), 0, 0, 0, 0, time.UTC)
}

func CanonicalDateImpl(ctor func(int64) func(int64) func(int64) any, y, m, d int64) any {
	date := createDate(y, m, d)
	return ctor(int64(date.Year()))(int64(date.Month()))(int64(date.Day()))
}

func CalcWeekday(y, m, d int64) int64 {
	return int64(createDate(y, m, d).Weekday())
}

func CalcDiff(y1, m1, d1, y2, m2, d2 int64) float64 {
	dt1 := createDate(y1, m1, d1)
	dt2 := createDate(y2, m2, d2)
	return float64(dt1.UnixMilli() - dt2.UnixMilli())
}
