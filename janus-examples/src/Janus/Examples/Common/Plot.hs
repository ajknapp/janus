module Janus.Examples.Common.Plot
  ( PlotConfig (..),
    defaultPlotConfig,
    escapeXML,
    writeCSV,
    writeStringCSV,
    writeScatterSVG,
    writeLineSVG,
    writeScatterSVGWith,
    writeLineSVGWith,
    asciiPlot,
  )
where

import Data.List (intercalate)
import qualified Data.Set as Set
import Numeric (showEFloat, showFFloat)

-- | Configuration for SVG scatter and line plots.
data PlotConfig = PlotConfig
  { plotTitle :: String,
    plotXLabel :: String,
    plotYLabel :: String,
    plotWidth :: Int,
    plotHeight :: Int,
    plotStroke :: String,
    plotPointRadius :: Double
  }
  deriving (Eq, Show)

-- | Sensible default plot configuration (640x400, steel blue stroke).
defaultPlotConfig :: PlotConfig
defaultPlotConfig =
  PlotConfig
    { plotTitle = "",
      plotXLabel = "x",
      plotYLabel = "y",
      plotWidth = 640,
      plotHeight = 400,
      plotStroke = "#1f77b4",
      plotPointRadius = 2.5
    }

-- | Escape XML special characters (@&@, @<@, @>@, @"@, @'@).
escapeXML :: String -> String
escapeXML = concatMap escChar
  where
    escChar '&' = "&amp;"
    escChar '<' = "&lt;"
    escChar '>' = "&gt;"
    escChar '"' = "&quot;"
    escChar '\'' = "&apos;"
    escChar c = [c]

-- | Quote a single CSV cell according to RFC 4180.
escapeCSVCell :: String -> String
escapeCSVCell s
  | any (`elem` [',', '"', '\n', '\r']) s =
      "\"" ++ concatMap (\c -> if c == '"' then "\"\"" else [c]) s ++ "\""
  | otherwise = s

-- | Write a CSV file with string headers and string rows (RFC 4180 quoting).
writeStringCSV :: FilePath -> [String] -> [[String]] -> IO ()
writeStringCSV path headers rows =
  let headerLine = intercalate "," (map escapeCSVCell headers)
      rowLines = map (intercalate "," . map escapeCSVCell) rows
      content = unlines (headerLine : rowLines)
   in writeFile path content

-- | Write a CSV file with string headers and numeric rows.
writeCSV :: FilePath -> [String] -> [[Double]] -> IO ()
writeCSV path headers rows =
  writeStringCSV path headers (map (map show) rows)

isFinite :: Double -> Bool
isFinite x = not (isNaN x || isInfinite x)

filterFinite :: [(Double, Double)] -> [(Double, Double)]
filterFinite = filter (\(x, y) -> isFinite x && isFinite y)

fmtCoord :: Double -> String
fmtCoord x = showFFloat (Just 2) x ""

fmtTick :: Double -> String
fmtTick x
  | not (isFinite x) = show x
  | x == 0.0 = "0.000"
  | abs x >= 1.0e6 || abs x < 1.0e-4 = showEFloat (Just 2) x ""
  | otherwise = showFFloat (Just 3) x ""

maxFiniteDouble :: Double
maxFiniteDouble =
  let b = floatRadix (0 :: Double)
      d = floatDigits (0 :: Double)
      (_, eMax) = floatRange (0 :: Double)
   in encodeFloat (b ^ d - 1) (eMax - d)

clampFrac :: Double -> Double
clampFrac f
  | isNaN f = 0.5
  | f <= 0.0 = 0.0
  | f >= 1.0 = 1.0
  | otherwise = f

-- | Overflow-safe normalization of @v@ from @[lo, hi]@ to @[0, 1]@.
normFrac :: Double -> Double -> Double -> Double
normFrac lo hi v
  | not (isFinite lo && isFinite hi && isFinite v) = 0.5
  | lo >= hi = 0.5
  | not (isInfinite fullSpan) && not (isInfinite (v - lo)) =
      if fullSpan == 0.0 then 0.5 else clampFrac ((v - lo) / fullSpan)
  | half <= 0.0 || not (isFinite half) || not (isFinite mid) = 0.5
  | otherwise =
      let vc = min hi (max lo v)
       in clampFrac (0.5 + 0.5 * ((vc - mid) / half))
  where
    fullSpan = hi - lo
    mid = 0.5 * lo + 0.5 * hi
    half = 0.5 * hi - 0.5 * lo

computeBounds :: [(Double, Double)] -> (Double, Double, Double, Double)
computeBounds [] = (-1.0, 1.0, -1.0, 1.0)
computeBounds ((x0, y0) : rest) =
  let (xMin0, xMax0, yMin0, yMax0) =
        foldl'
          ( \(ax0, ax1, ay0, ay1) (x, y) ->
              (min ax0 x, max ax1 x, min ay0 y, max ay1 y)
          )
          (x0, x0, y0, y0)
          rest
      (xMin, xMax) = padZeroSpan xMin0 xMax0
      (yMin, yMax) = padZeroSpan yMin0 yMax0
   in (xMin, xMax, yMin, yMax)
  where
    padZeroSpan lo hi
      | lo == hi =
          let pad = max 1.0 (0.1 * abs lo)
              lo' = if isInfinite (lo - pad) then -maxFiniteDouble else lo - pad
              hi' = if isInfinite (hi + pad) then maxFiniteDouble else hi + pad
           in (lo', hi')
      | otherwise = (lo, hi)

-- | Write a scatter plot SVG with a title and default configuration.
writeScatterSVG :: FilePath -> String -> [(Double, Double)] -> IO ()
writeScatterSVG path title pts =
  writeScatterSVGWith path (defaultPlotConfig { plotTitle = title }) pts

-- | Write a multi-series line plot SVG with a title and default palette.
writeLineSVG :: FilePath -> String -> [(String, [(Double, Double)])] -> IO ()
writeLineSVG path title series =
  let palette =
        cycle
          [ "#1f77b4",
            "#ff7f0e",
            "#2ca02c",
            "#d62728",
            "#9467bd",
            "#8c564b",
            "#e377c2",
            "#7f7f7f",
            "#bcbd22",
            "#17becf"
          ]
      colored = zipWith (\color (name, pts) -> (name, color, pts)) palette series
   in writeLineSVGWith path (defaultPlotConfig { plotTitle = title }) colored

-- | Write a scatter plot SVG using an explicit 'PlotConfig'.
writeScatterSVGWith :: FilePath -> PlotConfig -> [(Double, Double)] -> IO ()
writeScatterSVGWith path cfg rawPts =
  let pts = filterFinite rawPts
      renderBody toX toY =
        map
          ( \(x, y) ->
              "  <circle cx=\""
                ++ fmtCoord (toX x)
                ++ "\" cy=\""
                ++ fmtCoord (toY y)
                ++ "\" r=\""
                ++ rStr
                ++ "\" fill=\""
                ++ strokeColor
                ++ "\" fill-opacity=\"0.85\" />"
          )
          pts
   in writeFile path (renderSVG cfg pts renderBody)
  where
    rStr = fmtCoord (max 0.5 (plotPointRadius cfg))
    strokeColor = escapeXML (plotStroke cfg)

-- | Write a multi-series line plot SVG using an explicit 'PlotConfig'.
-- Each entry is @(label, strokeColor, points)@.
writeLineSVGWith :: FilePath -> PlotConfig -> [(String, String, [(Double, Double)])] -> IO ()
writeLineSVGWith path cfg rawSeries =
  let cleanSeries =
        [ (lbl, col, filterFinite pts)
          | (lbl, col, pts) <- rawSeries
        ]
      allPts = concatMap (\(_, _, pts) -> pts) cleanSeries
   in writeFile path (renderSVG cfg allPts (renderBody cleanSeries))
  where
    rStr = fmtCoord (max 1.0 (plotPointRadius cfg))
    renderBody cleanSeries toX toY =
      let seriesElems = concatMap (renderOneSeries toX toY) cleanSeries
          legendElems = renderLegend [ (lbl, col) | (lbl, col, pts) <- cleanSeries, not (null lbl || null pts) ]
       in seriesElems ++ legendElems
    renderOneSeries _ _ (_, _, []) = []
    renderOneSeries toX toY (_, col, [(x0, y0)]) =
      let px = fmtCoord (toX x0)
          py = fmtCoord (toY y0)
          escCol = escapeXML col
          ptStr = px ++ "," ++ py
       in [ "  <polyline fill=\"none\" stroke=\"" ++ escCol ++ "\" stroke-width=\"2\" points=\"" ++ ptStr ++ "\" />",
            "  <circle cx=\"" ++ px ++ "\" cy=\"" ++ py ++ "\" r=\"" ++ rStr ++ "\" fill=\"" ++ escCol ++ "\" />"
          ]
    renderOneSeries toX toY (_, col, pts) =
      let escCol = escapeXML col
          ptsAttr = unwords [ fmtCoord (toX x) ++ "," ++ fmtCoord (toY y) | (x, y) <- pts ]
       in [ "  <polyline fill=\"none\" stroke=\"" ++ escCol ++ "\" stroke-width=\"2\" points=\"" ++ ptsAttr ++ "\" />" ]
    renderLegend [] = []
    renderLegend items =
      let w = max 200 (plotWidth cfg)
          maxLblLen = maximum (map (length . fst) items)
          estWidth = max 120 (22 + 7 * maxLblLen)
          lx = max 68.0 (fromIntegral w - 32.0 - fromIntegral estWidth :: Double)
       in concat
            [ let ly = 48.0 + fromIntegral idx * 18.0
                  escCol = escapeXML col
                  escLbl = escapeXML lbl
               in [ "  <line x1=\"" ++ fmtCoord lx ++ "\" y1=\"" ++ fmtCoord ly ++ "\" x2=\"" ++ fmtCoord (lx + 16.0) ++ "\" y2=\"" ++ fmtCoord ly ++ "\" stroke=\"" ++ escCol ++ "\" stroke-width=\"2.5\" />",
                    "  <text x=\"" ++ fmtCoord (lx + 22.0) ++ "\" y=\"" ++ fmtCoord (ly + 4.0) ++ "\" font-family=\"sans-serif\" font-size=\"11\" fill=\"#222222\">" ++ escLbl ++ "</text>"
                  ]
              | (idx, (lbl, col)) <- zip [0 :: Int ..] items
            ]

renderSVG ::
  PlotConfig ->
  [(Double, Double)] ->
  ((Double -> Double) -> (Double -> Double) -> [String]) ->
  String
renderSVG cfg allPts mkBody =
  let w = max 200 (plotWidth cfg)
      h = max 140 (plotHeight cfg)
      padL = 60.0 :: Double
      padR = 24.0 :: Double
      padT = 40.0 :: Double
      padB = 46.0 :: Double
      plotW = fromIntegral w - padL - padR
      plotH = fromIntegral h - padT - padB
      headerLines =
        [ "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\""
            ++ show w
            ++ "\" height=\""
            ++ show h
            ++ "\" viewBox=\"0 0 "
            ++ show w
            ++ " "
            ++ show h
            ++ "\">",
          "  <rect width=\""
            ++ show w
            ++ "\" height=\""
            ++ show h
            ++ "\" fill=\"#ffffff\" />",
          "  <rect x=\""
            ++ fmtCoord padL
            ++ "\" y=\""
            ++ fmtCoord padT
            ++ "\" width=\""
            ++ fmtCoord plotW
            ++ "\" height=\""
            ++ fmtCoord plotH
            ++ "\" fill=\"#fafafa\" stroke=\"#cccccc\" stroke-width=\"1\" />",
          "  <text x=\""
            ++ fmtCoord (fromIntegral w / 2.0)
            ++ "\" y=\"24.00\" text-anchor=\"middle\" font-family=\"sans-serif\" font-size=\"15\" font-weight=\"bold\" fill=\"#111111\">"
            ++ escapeXML (plotTitle cfg)
            ++ "</text>",
          "  <text x=\""
            ++ fmtCoord (padL + plotW / 2.0)
            ++ "\" y=\""
            ++ fmtCoord (fromIntegral h - 8.0)
            ++ "\" text-anchor=\"middle\" font-family=\"sans-serif\" font-size=\"12\" fill=\"#333333\">"
            ++ escapeXML (plotXLabel cfg)
            ++ "</text>",
          "  <text x=\"16.00\" y=\""
            ++ fmtCoord (padT + plotH / 2.0)
            ++ "\" text-anchor=\"middle\" font-family=\"sans-serif\" font-size=\"12\" fill=\"#333333\" transform=\"rotate(-90 16.00 "
            ++ fmtCoord (padT + plotH / 2.0)
            ++ ")\">"
            ++ escapeXML (plotYLabel cfg)
            ++ "</text>"
        ]
      bodyLines =
        case allPts of
          [] ->
            [ "  <text x=\""
                ++ fmtCoord (padL + plotW / 2.0)
                ++ "\" y=\""
                ++ fmtCoord (padT + plotH / 2.0)
                ++ "\" text-anchor=\"middle\" font-family=\"sans-serif\" font-size=\"13\" fill=\"#666666\">No data</text>"
            ]
          _ ->
            let (xMin, xMax, yMin, yMax) = computeBounds allPts
                toX x = padL + normFrac xMin xMax x * plotW
                toY y = padT + (1.0 - normFrac yMin yMax y) * plotH
                tickElems =
                  [ "  <text x=\"" ++ fmtCoord padL ++ "\" y=\"" ++ fmtCoord (padT + plotH + 15.0) ++ "\" text-anchor=\"start\" font-family=\"monospace\" font-size=\"10\" fill=\"#555555\">" ++ fmtTick xMin ++ "</text>",
                    "  <text x=\"" ++ fmtCoord (padL + plotW) ++ "\" y=\"" ++ fmtCoord (padT + plotH + 15.0) ++ "\" text-anchor=\"end\" font-family=\"monospace\" font-size=\"10\" fill=\"#555555\">" ++ fmtTick xMax ++ "</text>",
                    "  <text x=\"" ++ fmtCoord (padL - 6.0) ++ "\" y=\"" ++ fmtCoord (padT + plotH) ++ "\" text-anchor=\"end\" font-family=\"monospace\" font-size=\"10\" fill=\"#555555\">" ++ fmtTick yMin ++ "</text>",
                    "  <text x=\"" ++ fmtCoord (padL - 6.0) ++ "\" y=\"" ++ fmtCoord (padT + 8.0) ++ "\" text-anchor=\"end\" font-family=\"monospace\" font-size=\"10\" fill=\"#555555\">" ++ fmtTick yMax ++ "</text>"
                  ]
             in tickElems ++ mkBody toX toY
      footerLines = ["</svg>"]
   in unlines (headerLines ++ bodyLines ++ footerLines)

-- | Render a compact ASCII scatter plot of @(x, y)@ points into a @w x h@ grid.
asciiPlot :: Int -> Int -> [(Double, Double)] -> String
asciiPlot w h rawPts
  | w <= 0 || h <= 0 = "(no data)"
  | otherwise =
      case filterFinite rawPts of
        [] -> "(no data)"
        pts ->
          let (xMin, xMax, yMin, yMax) = computeBounds pts
              toCol x =
                let frac = normFrac xMin xMax x
                 in max 0 (min (w - 1) (round (frac * fromIntegral (max 0 (w - 1)))))
              toRow y =
                let frac = normFrac yMin yMax y
                 in max 0 (min (h - 1) (round ((1.0 - frac) * fromIntegral (max 0 (h - 1)))))
              coords = Set.fromList [ (toRow y, toCol x) | (x, y) <- pts ]
              renderRow r =
                [ if Set.member (r, c) coords then '*' else '.'
                  | c <- [0 .. w - 1]
                ]
              border = '+' : replicate w '-' ++ "+"
           in unlines
                ( [border]
                    ++ [ '|' : renderRow r ++ "|" | r <- [0 .. h - 1] ]
                    ++ [border]
                )
