//@version=6
// Robi - Fixed Range Value Area Test
// HOW TO USE: put on a 1H chart (BTC, ETH, NQ...), open Strategy Tester / Strategy Report.
// Profile: rebuilt at the start of every day from the last X hours of price (default 72h = ~3 days range).
// Setup "Reclaim"  = a 1H candle closes below VAL, then a LATER 1H candle closes back above VAL within N candles -> long.
//                    (A single candle that only wicks below VAL and closes back above does not count.)
//                    Stop below the sweep low, target VAH. (Mirror for shorts at VAH, target VAL.)
// Setup "Breakout" = 1H candle closes above VAH -> long (below VAL -> short).
//                    Stop below/above the breakout candle, target = R:R input.
strategy("Robi FRVP Value Area Test", overlay=true, initial_capital=10000,
     default_qty_type=strategy.percent_of_equity, default_qty_value=10,
     commission_type=strategy.commission.percent, commission_value=0.05,
     max_bars_back=5000)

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

inSession = not useSession or not na(time(timeframe.period, sess, "Europe/London"))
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
var bool  lAbs   = false
var bool  sAbs   = false

// Absorption candle = big volume pushes outside the value area but gets rejected
// (long wick back toward the value area). Proxy for order flow absorption.
avgVol  = ta.sma(nz(volume), 20)
rng     = high - low
bigVol  = nz(volume) >= avgVol * volMult
absLong  = not na(val) and low < val and bigVol and rng > 0 and (close - low) / rng >= wickPct
absShort = not na(vah) and high > vah and bigVol and rng > 0 and (high - close) / rng >= wickPct

if newDay
    lStart := na
    lLow := na
    sStart := na
    sHigh := na
    lAbs := false
    sAbs := false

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
    else if not na(lStart)
        lLow := math.min(lLow, low)
        lAbs := lAbs or absLong
    if not na(lStart)
        if bar_index > lStart and close > val and bar_index - lStart <= reclaimBars
            longSig := lAbs or not useAbsorb
            longStop := lLow
            longTgt := vah
            lStart := na
            lLow := na
            lAbs := false
        else if bar_index - lStart >= reclaimBars
            lStart := na
            lLow := na
            lAbs := false
    // Short: candle closes above VAH, a later candle closes back below VAH
    if na(sStart) and close > vah and close[1] <= vah
        sStart := bar_index
        sHigh := high
        sAbs := absShort
    else if not na(sStart)
        sHigh := math.max(sHigh, high)
        sAbs := sAbs or absShort
    if not na(sStart)
        if bar_index > sStart and close < vah and bar_index - sStart <= reclaimBars
            shortSig := sAbs or not useAbsorb
            shortStop := sHigh
            shortTgt := val
            sStart := na
            sHigh := na
            sAbs := false
        else if bar_index - sStart >= reclaimBars
            sStart := na
            sHigh := na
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
bgcolor(useSession and inSession ? color.new(color.blue, 92) : na, title="London session")
plotshape(absLong, "Absorption (long side)", shape.triangleup, location.belowbar, color.new(color.lime, 0), size=size.tiny)
plotshape(absShort, "Absorption (short side)", shape.triangledown, location.abovebar, color.new(color.fuchsia, 0), size=size.tiny)
