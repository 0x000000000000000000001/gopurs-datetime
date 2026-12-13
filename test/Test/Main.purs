module Test.Main where

import Prelude

import Effect (Effect)
import Effect.Console (log)
import Data.Array as Array
import Data.Date as Date
import Data.DateTime as DateTime
import Data.DateTime.Instant as Instant
import Data.Either (Either(..), isRight)
import Data.Enum (class BoundedEnum, Cardinality, toEnum, enumFromTo, cardinality, succ, fromEnum, pred)
import Data.Interval as Interval
import Data.Interval.Duration.Iso as IsoDuration
import Data.Maybe (Maybe(..), fromJust)
import Data.Newtype (over, unwrap)
import Data.Number (floor, infinity, nan)
import Data.Time as Time
import Data.Time.Duration as Duration
import Data.Tuple (Tuple(..), snd)
import Partial.Unsafe (unsafePartial)
import Test.Assert (assert)
import Type.Proxy (Proxy(..))

main :: Effect Unit
main = do
  log "check Duration monoid"
  assert $ Interval.year 1.0 == mempty <> Interval.year 2.0 <> Interval.year 1.0 <> Interval.year (-2.0)
  assert $ Interval.second 0.5 == Interval.millisecond 500.0
  assert $ IsoDuration.mkIsoDuration (Interval.week 1.2 <> Interval.week 1.2)
    == IsoDuration.mkIsoDuration (Interval.week 2.4)
  assert $ isRight $ IsoDuration.mkIsoDuration (Interval.day 1.2 <> mempty)
  assert $ isRight $ IsoDuration.mkIsoDuration (Interval.day 1.2 <> Interval.second 0.0)
  assert $ isRight $ IsoDuration.mkIsoDuration (Interval.year 2.0 <> Interval.day 1.0)
  assert $ IsoDuration.mkIsoDuration (Interval.year 2.5 <> Interval.day 1.0)
    == Left (pure (IsoDuration.InvalidFractionalUse Interval.Year))
  log $ show $ IsoDuration.mkIsoDuration (Interval.year 2.5 <> Interval.week 1.0)
    == Left (pure IsoDuration.InvalidWeekComponentUsage <> pure (IsoDuration.InvalidFractionalUse Interval.Year))
  assert $ IsoDuration.mkIsoDuration (Interval.year 2.0 <> Interval.day (-1.0))
    == Left (pure (IsoDuration.ContainsNegativeValue Interval.Day))
  assert $ IsoDuration.mkIsoDuration (mempty)
    == Left (pure IsoDuration.IsEmpty)

  let epochDate = unsafePartial fromJust $ Date.canonicalDate
                  <$> toEnum 1
                  <*> pure bottom
                  <*> pure bottom
  let epochDateTime = DateTime.DateTime epochDate bottom
  let epochMillis = -62135596800000.0
  -- time --------------------------------------------------------------------

  log "Check that Hour is a good BoundedEnum"
  checkBoundedEnum (Proxy :: Proxy Time.Hour)

  log "Check that Minute is a good BoundedEnum"
  checkBoundedEnum (Proxy :: Proxy Time.Minute)

  log "Check that Second is a good BoundedEnum"
  checkBoundedEnum (Proxy :: Proxy Time.Second)

  log "Check that Millisecond is a good BoundedEnum"
  checkBoundedEnum (Proxy :: Proxy Time.Millisecond)

  log "Check that Time is a good Bounded"
  checkBounded (Proxy :: Proxy Time.Time)

  let t1 = unsafePartial $ fromJust $ Time.Time <$> toEnum 17 <*> toEnum 42 <*> toEnum 16 <*> toEnum 362
  let t2 = unsafePartial $ fromJust $ Time.Time <$> toEnum 18 <*> toEnum 22 <*> toEnum 16 <*> toEnum 362
  let t3 = unsafePartial $ fromJust $ Time.Time <$> toEnum 17 <*> toEnum 2 <*> toEnum 16 <*> toEnum 362
  let t4 = unsafePartial $ fromJust $ Time.Time <$> toEnum 23 <*> toEnum 0 <*> toEnum 0 <*> toEnum 0
  let t5 = unsafePartial $ fromJust $ Time.Time <$> toEnum 1 <*> toEnum 0 <*> toEnum 0 <*> toEnum 0

  log "Check that adjust behaves as expected"
  assert $ Time.adjust (Duration.Milliseconds 1.0) top == Tuple (Duration.Days 1.0) bottom
  assert $ Time.adjust (Duration.Milliseconds (-1.0)) bottom == Tuple (Duration.Days (-1.0)) top
  assert $ Time.adjust (Duration.Minutes 40.0) t1 == Tuple (Duration.Days 0.0) t2
  assert $ Time.adjust (Duration.Days 40.0) t1 == Tuple (Duration.Days 40.0) t1
  assert $ Time.adjust (Duration.fromDuration (Duration.Days 2.0) <> Duration.fromDuration (Duration.Minutes 40.0)) t1 == Tuple (Duration.Days 2.0) t2
  assert $ Time.adjust (Duration.fromDuration (Duration.Days 2.0) <> Duration.fromDuration (Duration.Minutes (-40.0))) t1 == Tuple (Duration.Days 2.0) t3
  assert $ snd (Time.adjust (Duration.fromDuration (Duration.Days 3.872)) t1) == snd (Time.adjust (Duration.fromDuration (Duration.Days 0.872)) t1)
  assert $ Time.adjust (Duration.Hours 2.0) t4 == Tuple (Duration.Days 1.0) t5

  log "Check that diff behaves as expected"
  assert $ Time.diff t2 t1 == Duration.Minutes 40.0
  assert $ Time.diff t1 t2 == Duration.Minutes (-40.0)
  assert $ Time.diff t4 t5 == Duration.Hours 22.0

  -- date --------------------------------------------------------------------

  log "Check that Year is a good BoundedEnum"
  checkBoundedEnum (Proxy :: Proxy Date.Year)

  log "Check that Month is a good BoundedEnum"
  checkBoundedEnum (Proxy :: Proxy Date.Month)

  log "Check that Day is a good BoundedEnum"
  checkBoundedEnum (Proxy :: Proxy Date.Day)

  log "Check that Date is a good Bounded"
  checkBounded (Proxy :: Proxy Date.Date)

  log "Check that the earliest date is a valid date"
  assert $ Just bottom == Date.exactDate bottom bottom bottom

  log "Check that the latest date is a valid date"
  assert $ Just top == Date.exactDate top top top

  log "Check that weekday behaves as expected"
  assert $ Date.weekday (unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.June <*> toEnum 6) == Date.Monday
  assert $ Date.weekday (unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.June <*> toEnum 7) == Date.Tuesday
  assert $ Date.weekday (unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.June <*> toEnum 8) == Date.Wednesday
  assert $ Date.weekday (unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.June <*> toEnum 9) == Date.Thursday
  assert $ Date.weekday (unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.June <*> toEnum 10) == Date.Friday
  assert $ Date.weekday (unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.June <*> toEnum 11) == Date.Saturday
  assert $ Date.weekday (unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.June <*> toEnum 12) == Date.Sunday

  let d1 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.January <*> toEnum 1
  let d2 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.February <*> toEnum 1
  let d3 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.March <*> toEnum 1
  let d4 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2018 <*> pure Date.September <*> toEnum 26
  let d5 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 1988 <*> pure Date.August <*> toEnum 15

  log "Check that diff behaves as expected"
  assert $ Date.diff d2 d1 == Duration.Days 31.0
  assert $ Date.diff d3 d2 == Duration.Days 29.0

  let unsafeYear = unsafePartial fromJust <<< toEnum
  log "Check that isLeapYear behaves as expected"
  assert $ not $ Date.isLeapYear (unsafeYear 2017)
  assert $ Date.isLeapYear (unsafeYear 2016)

  log "Check that epoch is correctly constructed"
  assert $ Just (Date.year epochDate) == toEnum 1
  assert $ Date.month epochDate == bottom
  assert $ Date.day epochDate == bottom

  log "Check that adjust behaves as expected"
  assert $ Date.adjust (Duration.Days 31.0) d1 == Just d2
  assert $ Date.adjust (Duration.Days 999.0) d1 == Just d4
  assert $ Date.adjust (Duration.Days 10000.0) d5 == Just d1
  assert $ Date.adjust (Duration.Days (-31.0)) d2 == Just d1
  assert $ Date.adjust (Duration.Days (- 999.0)) d4 == Just d1
  assert $ Date.adjust (Duration.Days (-10000.0)) d1 == Just d5

  -- datetime ----------------------------------------------------------------

  let dt1 = DateTime.DateTime d1 t1
  let dt2 = DateTime.DateTime d1 t2
  let dt3 = DateTime.DateTime d2 t1
  let dt4 = DateTime.DateTime d2 t2
  let dt5 = DateTime.DateTime d3 t1

  log "Check that adjust behaves as expected"
  assert $ DateTime.adjust (Duration.fromDuration (Duration.Days 31.0) <> Duration.fromDuration (Duration.Minutes 40.0)) dt1 == Just dt4
  assert $ (Date.year <<< DateTime.date <$>
           (DateTime.adjust (Duration.Days 735963.0) epochDateTime))
           == toEnum 2016

  log "Check that diff behaves as expected"
  assert $ DateTime.diff dt2 dt1 == Duration.Minutes 40.0
  assert $ DateTime.diff dt1 dt2 == Duration.Minutes (-40.0)
  assert $ DateTime.diff dt3 dt1 == Duration.Days 31.0
  assert $ DateTime.diff dt5 dt3 == Duration.Days 29.0
  assert $ DateTime.diff dt1 dt3 == Duration.Days (-31.0)
  assert $ DateTime.diff dt4 dt1 == Duration.fromDuration (Duration.Days 31.0) <> Duration.fromDuration (Duration.Minutes 40.0)
  assert $ over Duration.Days floor (DateTime.diff dt1 epochDateTime) == Duration.Days 735963.0

  -- instant -----------------------------------------------------------------

  let i1 = Instant.fromDateTime dt1
  let i2 = Instant.fromDateTime dt2
  let i3 = Instant.fromDateTime dt3
  let i4 = Instant.fromDateTime dt4
  let i5 = Instant.fromDateTime dt5

  log "Check that the earliest date is a valid Instant"
  let bottomInstant = Instant.fromDateTime bottom
  assert $ Just bottomInstant == Instant.instant (Instant.unInstant bottomInstant)

  log "Check that the latest date is a valid Instant"
  let topInstant = Instant.fromDateTime top
  assert $ Just topInstant == Instant.instant (Instant.unInstant topInstant)

  log "Check that an Instant can be constructed from epoch"
  assert $ (Instant.unInstant $ Instant.fromDateTime epochDateTime) == Duration.Milliseconds epochMillis

  log "Check that instant/datetime conversion is bijective"
  assert $ Instant.toDateTime (Instant.fromDateTime bottom) == bottom
  assert $ Instant.toDateTime (Instant.fromDateTime top) == top
  assert $ Instant.toDateTime i1 == dt1
  assert $ Instant.toDateTime i2 == dt2
  assert $ Instant.toDateTime i3 == dt3
  assert $ Instant.toDateTime i4 == dt4
  assert $ Instant.toDateTime i5 == dt5

  log "Check that diff behaves as expected"
  assert $ Instant.diff i2 i1 == Duration.Minutes 40.0
  assert $ Instant.diff i1 i2 == Duration.Minutes (-40.0)
  assert $ Instant.diff i3 i1 == Duration.Days 31.0
  assert $ Instant.diff i5 i3 == Duration.Days 29.0
  assert $ Instant.diff i1 i3 == Duration.Days (-31.0)
  assert $ Instant.diff i4 i1 == Duration.fromDuration (Duration.Days 31.0) <> Duration.fromDuration (Duration.Minutes 40.0)

  log "Check canonicalDate normalization, exactDate, and low/negative years"
  do
    let d2016Feb31 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.February <*> toEnum 31
    let d2016Mar02 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.March <*> toEnum 2
    assert $ d2016Feb31 == d2016Mar02
    assert $ (join $ Date.exactDate <$> toEnum 2016 <*> pure Date.February <*> toEnum 31) == Nothing

    let d2015Feb29 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2015 <*> pure Date.February <*> toEnum 29
    let d2015Mar01 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2015 <*> pure Date.March <*> toEnum 1
    assert $ d2015Feb29 == d2015Mar01
    assert $ (join $ Date.exactDate <$> toEnum 2015 <*> pure Date.February <*> toEnum 29) == Nothing

    let dYear50 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 50 <*> pure Date.May <*> toEnum 15
    assert $ Just (Date.year dYear50) == toEnum 50
    assert $ Date.month dYear50 == Date.May
    assert $ Just (Date.day dYear50) == toEnum 15

    let dYear0 = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 0 <*> pure Date.January <*> toEnum 1
    assert $ Just (Date.year dYear0) == toEnum 0

    let dYearNeg = unsafePartial fromJust $ Date.canonicalDate <$> toEnum (-100) <*> pure Date.March <*> toEnum 15
    assert $ Just (Date.year dYearNeg) == toEnum (-100)

    let dLeapDay = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.February <*> toEnum 29
    assert $ Date.weekday dLeapDay == Date.Monday

    let dUnixEpoch = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 1970 <*> pure Date.January <*> toEnum 1
    assert $ Date.weekday dUnixEpoch == Date.Thursday
    assert $ Date.diff d1 d1 == Duration.Days 0.0
    assert $ Date.diff d1 d2 == Duration.Days (-31.0)

  log "Check DateTime.adjust boundaries, leap years, negative and non-finite offsets"
  do
    let dLeapBefore = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.February <*> toEnum 28
    let dLeapOn = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.February <*> toEnum 29
    let dLeapAfter = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2016 <*> pure Date.March <*> toEnum 1
    let dtLeapBefore = DateTime.DateTime dLeapBefore bottom
    assert $ DateTime.adjust (Duration.Hours 24.0) dtLeapBefore == Just (DateTime.DateTime dLeapOn bottom)
    assert $ DateTime.adjust (Duration.Hours 48.0) dtLeapBefore == Just (DateTime.DateTime dLeapAfter bottom)
    assert $ DateTime.adjust (Duration.Hours (-24.0)) (DateTime.DateTime dLeapAfter bottom) == Just (DateTime.DateTime dLeapOn bottom)
    let dPrevYearEnd = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 2015 <*> pure Date.December <*> toEnum 31
    assert $ DateTime.adjust (Duration.Milliseconds (-1.0)) (DateTime.DateTime d1 bottom) == Just (DateTime.DateTime dPrevYearEnd top)
    assert $ DateTime.adjust (Duration.Milliseconds 0.0) dt1 == Just dt1
    assert $ DateTime.adjust (Duration.Milliseconds 1.0) top == Nothing
    assert $ DateTime.adjust (Duration.Milliseconds (-1.0)) bottom == Nothing
    assert $ DateTime.adjust (Duration.Milliseconds nan) dt1 == Nothing
    assert $ DateTime.adjust (Duration.Milliseconds infinity) dt1 == Nothing
    assert $ DateTime.adjust (Duration.Milliseconds (-infinity)) dt1 == Nothing
    assert $ DateTime.adjust (Duration.Milliseconds 1.0e20) dt1 == Nothing
    assert $ DateTime.adjust (Duration.Milliseconds (-1.0e20)) dt1 == Nothing

  log "Check Instant bounds, fromDate, negative Unix timestamps, and year 50"
  do
    let dPreEpoch = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 1969 <*> pure Date.December <*> toEnum 31
    let tLastMs = unsafePartial fromJust $ Time.Time <$> toEnum 23 <*> toEnum 59 <*> toEnum 59 <*> toEnum 999
    let dtPreEpoch = DateTime.DateTime dPreEpoch tLastMs
    let instPreEpoch = Instant.fromDateTime dtPreEpoch
    assert $ Instant.unInstant instPreEpoch == Duration.Milliseconds (-1.0)
    assert $ Instant.toDateTime instPreEpoch == dtPreEpoch

    let dUnixEpoch = unsafePartial fromJust $ Date.canonicalDate <$> toEnum 1970 <*> pure Date.January <*> toEnum 1
    assert $ Instant.unInstant (Instant.fromDate dUnixEpoch) == Duration.Milliseconds 0.0

    let dtYear50 = DateTime.DateTime (unsafePartial fromJust $ Date.canonicalDate <$> toEnum 50 <*> pure Date.May <*> toEnum 15) t1
    assert $ Instant.toDateTime (Instant.fromDateTime dtYear50) == dtYear50

    assert $ Instant.instant (Duration.Milliseconds (-8639977881600000.0)) == Just bottom
    assert $ Instant.instant (Duration.Milliseconds (-8639977881600001.0)) == Nothing
    assert $ Instant.instant (Duration.Milliseconds 8639977881599999.0) == Just top
    assert $ Instant.instant (Duration.Milliseconds 8639977881600000.0) == Nothing
    assert $ Instant.instant (Duration.Milliseconds nan) == Nothing

  log "All tests done"

checkBounded :: forall e. Bounded e => Proxy e -> Effect Unit
checkBounded _ = do
  assert $ Just (bottom :: Time.Hour) == toEnum (fromEnum (bottom :: Time.Hour))
  assert $ pred (bottom :: Time.Hour) == Nothing
  assert $ Just (top :: Time.Hour) == toEnum (fromEnum (top :: Time.Hour))
  assert $ succ (top :: Time.Hour) == Nothing

checkBoundedEnum :: forall e. BoundedEnum e => Proxy e -> Effect Unit
checkBoundedEnum p = do
  checkBounded p
  let card = unwrap (cardinality :: Cardinality e)
  assert $ Array.length (enumFromTo bottom (top :: e)) == card
