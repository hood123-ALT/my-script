//@version=6
// Robi - Fixed Range Value Area Test
// HOW TO USE: put on a 1H chart (BTC, ETH, NQ...), open Strategy Tester / Strategy Report.
// Profile: rebuilt at the start of every day from the last X hours of price (default 72h = ~3 days range).
// Setup "Reclaim"  = a 1H candle closes below VAL, then a LATER 1H candle closes back above VAL within N candles -> long.
//                    (A single candle that only wicks below VAL and closes back above does not count.)
//                    Stop below the sweep low, target VAH. (Mirror for shorts at VAH, target VAL.)
// Setup "Breakout" = 1H candle closes above VAH -> long (below VAL -> short).
//                    Stop below/above the breakout candle, target = R:R input.
// Orders fill at the close of the signal candle, so the R:R filter is checked against the real entry price.
// A pending Reclaim setup survives the daily profile rebuild: it keeps the VAL/VAH and target from the day it broke.
// Session filter uses candle CLOSE time (= entry time), London time.
strategy("Robi FRVP Value Area Test", overlay=true, initial_capital=10000,
     default_qty_type=strategy.percent_of_equity, default_qty_value=10,
     commission_type=strategy.commission.percent, commission_value=0.05,
     max_bars_back=5000, process_orders_on_close=true)

// ---------- Inputs ----------
model       = input.string("Reclaim", "Setup", options=["Reclaim", "Breakout"])
lookbackHrs = input.int(72, "Profile range (hours back)", minval=12)
rows        = input.int(40, "Profile rows", minval=10, maxval=100)
vaPct       = input.float(70, "Value area %", minval=50, maxval=90) / 100
reclaimBars = input.int(4, "Reclaim: must close back inside within N candles", minval=1)
minRR       = input.float(2.0, "Reclaim: minimum R:R to take trade", minval=0.5)
bkRR        = input.float(2.0, "Breakout: R:R target", minval=0.5)
useAbsorb   = input.bool(true, "Reclaim: require absorption in the fake-out")
volMult     = input.float(1.5, "Absorption: volume vs 20-candle average", minval=1.0)
wickPct     = input.float(50, "Absorption: rejection wick % of candle", minval=0, maxval=100) / 100
useSession  = input.bool(true, "Only trade London session")
sess        = input.session("0800-1200", "London session (London time)")

// Session check by candle CLOSE time (orders fill at the close). Session string is "HHMM-HHMM" (London time).
sStartMin = int(str.tonumber(str.substring(sess, 0, 2))) * 60 + int(str.tonumber(str.substring(sess, 2, 4)))
sEndMin   = int(str.tonumber(str.substring(sess, 5, 7))) * 60 + int(str.tonumber(str.substring(sess, 7, 9)))
closeMin  = hour(time_close, "Europe/London") * 60 + minute(time_close, "Europe/London")
inWindow  = sStartMin <= sEndMin ? (closeMin >= sStartMin and closeMin < sEndMin) : (closeMin >= sStartMin or closeMin < sEndMin)
inSession = not useSession or inWindow
// Clamp to the history buffer so low timeframes (e.g. 72h on 1m = 4320 bars) can't exceed max_bars_back
barsBack  = math.min(4999, math.max(2, math.round(lookbackHrs * 3600 / timeframe.in_seconds())))
newDay    = timeframe.change("D")

// ---------- Fixed range volume profile (rebuilt daily) ----------
var float vah = na
var float val = na
var float poc = na

if newDay and bar_index > barsBack
    float top = high[1]
    float bot = low[1]
    for i = 1 to barsBack
        top := math.max(top, high[i])
        bot := math.min(bot, low[i])
    float step = (top - bot) / rows
    if step > 0
        vols = array.new_float(rows, 0.0)
        for i = 1 to barsBack
            int r0 = math.max(0, math.min(rows - 1, int(math.floor((low[i] - bot) / step))))
            int r1 = math.max(0, math.min(rows - 1, int(math.floor((high[i] - bot) / step))))
            float share = nz(volume[i]) / (r1 - r0 + 1)
            for r = r0 to r1
                vols.set(r, vols.get(r) + share)
        float total = vols.sum()
        if total > 0
            int pocRow = vols.indexof(vols.max())
            float acc = vols.get(pocRow)
            int up = pocRow
            int dn = pocRow
            while acc < total * vaPct and (up < rows - 1 or dn > 0)
                float upV = up < rows - 1 ? vols.get(up + 1) : -1.0
                float dnV = dn > 0 ? vols.get(dn - 1) : -1.0
                if upV >= dnV
                    up += 1
                    acc += upV
                else
                    dn -= 1
                    acc += dnV
            poc := bot + step * (pocRow + 0.5)
            vah := bot + step * (up + 1)
            val := bot + step * dn

// ---------- Setup logic ----------
var int   lStart = na
var float lLow   = na
var int   sStart = na
var float sHigh  = na
var float lLvl   = na   // VAL the long setup broke (kept across the daily rebuild)
var float lTgt   = na   // VAH at the time of the break
var float sLvl   = na   // VAH the short setup broke
var float sTgt   = na   // VAL at the time of the break
var bool  lAbs   = false
var bool  sAbs   = false

// Absorption candle = big volume pushes outside the value area but gets rejected
// (long wick back toward the value area). Proxy for order flow absorption.
avgVol  = ta.sma(nz(volume), 20)
rng     = high - low
bigVol  = nz(volume) >= avgVol * volMult
absLong  = not na(val) and low < (na(lLvl) ? val : lLvl) and bigVol and rng > 0 and (close - low) / rng >= wickPct
absShort = not na(vah) and high > (na(sLvl) ? vah : sLvl) and bigVol and rng > 0 and (high - close) / rng >= wickPct

bool  longSig   = false
bool  shortSig  = false
float longStop  = na
float shortStop = na
float longTgt   = na
float shortTgt  = na

if model == "Reclaim" and not na(val)
    // Long: candle closes below VAL, a later candle closes back above VAL
    if na(lStart) and close < val and close[1] >= val
        lStart := bar_index
        lLow := low
        lAbs := absLong
        lLvl := val
        lTgt := vah
    else if not na(lStart)
        lLow := math.min(lLow, low)
        lAbs := lAbs or absLong
    if not na(lStart)
        if bar_index > lStart and close > lLvl and bar_index - lStart <= reclaimBars
            longSig := lAbs or not useAbsorb
            longStop := lLow
            longTgt := lTgt
            lStart := na
            lLow := na
            lLvl := na
            lTgt := na
            lAbs := false
        else if bar_index - lStart >= reclaimBars
            lStart := na
            lLow := na
            lLvl := na
            lTgt := na
            lAbs := false
    // Short: candle closes above VAH, a later candle closes back below VAH
    if na(sStart) and close > vah and close[1] <= vah
        sStart := bar_index
        sHigh := high
        sAbs := absShort
        sLvl := vah
        sTgt := val
    else if not na(sStart)
        sHigh := math.max(sHigh, high)
        sAbs := sAbs or absShort
    if not na(sStart)
        if bar_index > sStart and close < sLvl and bar_index - sStart <= reclaimBars
            shortSig := sAbs or not useAbsorb
            shortStop := sHigh
            shortTgt := sTgt
            sStart := na
            sHigh := na
            sLvl := na
            sTgt := na
            sAbs := false
        else if bar_index - sStart >= reclaimBars
            sStart := na
            sHigh := na
            sLvl := na
            sTgt := na
            sAbs := false

if model == "Breakout" and not na(vah)
    if close > vah and close[1] <= vah
        longSig := true
        longStop := low
        longTgt := close + (close - low) * bkRR
    if close < val and close[1] >= val
        shortSig := true
        shortStop := high
        shortTgt := close - (high - close) * bkRR

// ---------- Orders ----------
if longSig and inSession and strategy.position_size == 0
    float risk = close - longStop
    if risk > 0 and (longTgt - close) / risk >= (model == "Reclaim" ? minRR : 0)
        strategy.entry("Long", strategy.long)
        strategy.exit("Long X", "Long", stop=longStop, limit=longTgt)

if shortSig and inSession and strategy.position_size == 0
    float risk = shortStop - close
    if risk > 0 and (close - shortTgt) / risk >= (model == "Reclaim" ? minRR : 0)
        strategy.entry("Short", strategy.short)
        strategy.exit("Short X", "Short", stop=shortStop, limit=shortTgt)

// ---------- Visuals ----------
plot(vah, "VAH", color.new(color.red, 0), 2, plot.style_stepline)
plot(poc, "POC", color.new(color.yellow, 0), 1, plot.style_stepline)
plot(val, "VAL", color.new(color.teal, 0), 2, plot.style_stepline)
bgcolor(useSession and inSession ? color.new(color.blue, 92) : na, title="Entry window (candle closes in session)")
plotshape(absLong, "Absorption (long side)", shape.triangleup, location.belowbar, color.new(color.lime, 0), size=size.tiny)
plotshape(absShort, "Absorption (short side)", shape.triangledown, location.abovebar, color.new(color.fuchsia, 0), size=size.tiny)

// ---------- No-volume warning ----------
var float cumVol = 0.0
cumVol += nz(volume)
var table warn = table.new(position.top_right, 1, 1)
if barstate.islast and cumVol == 0
    table.cell(warn, 0, 0, "No volume data on this symbol:\nthe volume profile can't be built,\nso this strategy will take no trades.",
         text_color=color.white, bgcolor=color.new(color.red, 10), text_size=size.normal)
