## ==============================================================================
## RAKU-TABI • JAPAN OVERTOURISM INTELLIGENCE PLATFORM (TRILINGUAL EDITION)
## Full ID <-> EN <-> JA (日本語) Translation + Dynamic Visual Illustrations
## Dataset: japan_overtourism_dataset.xlsx
## ==============================================================================

# ------------------------------------------------------------------------------
# 1. LIBRARIES & KONFIGURASI WARNA / TEMA EDITORIAL JEPANG
# ------------------------------------------------------------------------------
library(shiny)
library(bslib)
library(plotly)
library(dplyr)
library(readxl)
library(tidyr)
library(DT)
library(scales)
library(htmltools)

pal <- list(
  navy      = "#14181F", # Sumi Charcoal
  sumi      = "#14181F",
  indigo    = "#1E3A5F", # Ai-iro Indigo
  vermilion = "#C84B31", # Shu-iro Torii Red
  matcha    = "#2D6A4F", # Matcha Green
  gold      = "#C59B27", # Kinpaku Gold
  slate     = "#57534E", # Warm Stone
  muted     = "#8C857B",
  bg        = "#F8F4EC", # Washi Cream
  sand      = "#E6DFD3"
)

app_theme <- bs_theme(
  version = 5,
  bg = "#F8F4EC",
  fg = "#14181F",
  primary = "#C84B31",
  secondary = "#57534E",
  success = "#2D6A4F",
  danger = "#C84B31",
  warning = "#C59B27",
  base_font = font_google("Plus Jakarta Sans"),
  heading_font = font_google("Cormorant Garamond"),
  code_font = font_google("JetBrains Mono"),
  "border-radius" = "0.75rem",
  "card-border-color" = "#E2D9C8"
)

# Bendera ID, UK, dan Jepang (Hinomaru)
flag_id_svg <- "<svg width='24' height='16' viewBox='0 0 26 18' style='border-radius:3px; display:block; box-shadow:0 1px 3px rgba(0,0,0,0.3);'><rect width='26' height='9' fill='#CE1126'/><rect y='9' width='26' height='9' fill='#FFFFFF'/></svg>"
flag_uk_svg <- "<svg width='24' height='16' viewBox='0 0 60 30' style='border-radius:3px; display:block; box-shadow:0 1px 3px rgba(0,0,0,0.3);'><rect width='60' height='30' fill='#012169'/><path d='M0,0 L60,30 M60,0 L0,30' stroke='#FFFFFF' stroke-width='6'/><path d='M30,0 v30 M0,15 h60' stroke='#FFFFFF' stroke-width='10'/><path d='M30,0 v30 M0,15 h60' stroke='#C8102E' stroke-width='6'/></svg>"
flag_jp_svg <- "<svg width='24' height='16' viewBox='0 0 26 18' style='border-radius:3px; display:block; box-shadow:0 1px 3px rgba(0,0,0,0.3);'><rect width='26' height='18' fill='#FFFFFF'/><circle cx='13' cy='9' r='5' fill='#BC002D'/></svg>"

# Emblem Logo RAKU-TABI (Hanko Kanji '楽' & Gelombang Seigaiha)
crest_logo_svg <- "<svg width='38' height='38' viewBox='0 0 44 44' fill='none' xmlns='http://www.w3.org/2000/svg'>
  <circle cx='22' cy='22' r='20' fill='#C84B31'/>
  <circle cx='22' cy='22' r='17.5' stroke='#F8F4EC' stroke-width='0.8' stroke-opacity='0.55'/>
  <text x='22' y='21' text-anchor='middle' fill='#F8F4EC' font-size='13' font-weight='800' font-family='serif'>楽</text>
  <path d='M9 28C12.5 24.5 16.5 24.5 20 28C23.5 31.5 27.5 31.5 31 28C33 26 34.5 26 35.5 27' stroke='#F8F4EC' stroke-width='1.9' stroke-linecap='round'/>
  <path d='M11 33C14 30 17.5 30 20.5 33C23.5 36 27 36 30 33' stroke='#F8F4EC' stroke-width='1.6' stroke-linecap='round'/>
</svg>"

# Motif Gelombang Seigaiha SVG
seigaiha_corner_svg <- "<svg width='160' height='95' viewBox='0 0 160 95' fill='none' xmlns='http://www.w3.org/2000/svg' style='opacity:0.22; pointer-events:none;'>
  <g stroke='#C84B31' stroke-width='1.4'>
    <circle cx='40' cy='95' r='36'/><circle cx='40' cy='95' r='27'/><circle cx='40' cy='95' r='18'/><circle cx='40' cy='95' r='9'/>
    <circle cx='112' cy='95' r='36'/><circle cx='112' cy='95' r='27'/><circle cx='112' cy='95' r='18'/><circle cx='112' cy='95' r='9'/>
    <circle cx='76' cy='62' r='36'/><circle cx='76' cy='62' r='27'/><circle cx='76' cy='62' r='18'/><circle cx='76' cy='62' r='9'/>
    <circle cx='148' cy='62' r='36'/><circle cx='148' cy='62' r='27'/><circle cx='148' cy='62' r='18'/><circle cx='148' cy='62' r='9'/>
  </g>
</svg>"

# ------------------------------------------------------------------------------
# 2. GENERATOR ILUSTRASI VISUAL DINAMIS SESUAI BAHASA (ID / EN / JA)
# ------------------------------------------------------------------------------
get_hero_art_svg <- function(lang) {
  pill_txt <- if (lang == "ja") "ピーク密度: 60,025人/km²" else if (lang == "id") "PUNCAK: 60.025 / km²" else "PEAK: 60,025 / km²"
  paste0("<svg viewBox='0 0 440 320' fill='none' xmlns='http://www.w3.org/2000/svg' style='width:100%; height:100%;'>
    <defs>
      <radialGradient id='lanternGlow' cx='50%' cy='50%' r='50%'>
        <stop offset='0%' stop-color='#F59E0B' stop-opacity='0.55'/>
        <stop offset='65%' stop-color='#C84B31' stop-opacity='0.18'/>
        <stop offset='100%' stop-color='#14181F' stop-opacity='0'/>
      </radialGradient>
      <radialGradient id='crowdHeat' cx='50%' cy='50%' r='50%'>
        <stop offset='0%' stop-color='#C84B31' stop-opacity='0.48'/>
        <stop offset='100%' stop-color='#14181F' stop-opacity='0'/>
      </radialGradient>
    </defs>
    <circle cx='305' cy='98' r='42' fill='#F8F4EC' fill-opacity='0.12' stroke='#F8F4EC' stroke-opacity='0.25' stroke-width='1'/>
    <g fill='#0A0D12' stroke='#334155' stroke-width='0.7'>
      <rect x='302' y='20' width='6' height='22' fill='#C84B31'/>
      <path d='M272 52 Q305 40 338 52 L330 58 Q305 49 280 58 Z'/>
      <rect x='287' y='58' width='36' height='15'/>
      <path d='M264 79 Q305 66 346 79 L336 86 Q305 76 274 86 Z'/>
      <rect x='283' y='86' width='44' height='17'/>
      <path d='M256 109 Q305 94 354 109 L342 117 Q305 105 268 117 Z'/>
      <rect x='279' y='117' width='52' height='19'/>
      <path d='M248 142 Q305 125 362 142 L349 151 Q305 137 261 151 Z'/>
      <rect x='275' y='151' width='60' height='22'/>
      <path d='M238 179 Q305 160 372 179 L357 189 Q305 173 253 189 Z'/>
      <rect x='270' y='189' width='70' height='45'/>
    </g>
    <circle cx='110' cy='125' r='75' fill='url(#lanternGlow)'/>
    <line x1='110' y1='0' x2='110' y2='72' stroke='#64748B' stroke-width='2'/>
    <rect x='96' y='72' width='28' height='7' rx='3' fill='#0F172A'/>
    <rect x='86' y='79' width='48' height='70' rx='22' fill='#D97706' stroke='#FBBF24' stroke-width='1.5'/>
    <text x='110' y='110' text-anchor='middle' fill='#14181F' font-size='14' font-weight='800' font-family='serif'>京</text>
    <text x='110' y='130' text-anchor='middle' fill='#14181F' font-size='14' font-weight='800' font-family='serif'>都</text>
    <rect x='96' y='149' width='28' height='7' rx='3' fill='#0F172A'/>
    <ellipse cx='220' cy='276' rx='195' ry='36' fill='url(#crowdHeat)'/>
    <path d='M25 292 L165 230 H275 L415 292 Z' fill='#1E2530' stroke='#334155' stroke-width='1'/>
    <g fill='#F8F4EC' fill-opacity='0.88'>
      <circle cx='185' cy='228' r='5'/><path d='M178 234 h14 l2 16 h-18 z'/>
      <circle cx='205' cy='226' r='5'/><path d='M198 232 h14 l2 17 h-18 z'/>
      <circle cx='224' cy='229' r='5'/><path d='M217 235 h14 l2 15 h-18 z'/>
      <circle cx='244' cy='227' r='5'/><path d='M237 233 h14 l2 16 h-18 z'/>
      <circle cx='262' cy='230' r='5'/><path d='M255 236 h14 l2 15 h-18 z'/>
    </g>
    <g fill='#E2B857'>
      <circle cx='152' cy='244' r='6.5'/><rect x='143' y='252' width='18' height='22' rx='5'/>
      <circle cx='178' cy='241' r='6.5'/><rect x='169' y='249' width='18' height='24' rx='5'/>
      <circle cx='212' cy='243' r='6.5'/><rect x='203' y='251' width='18' height='23' rx='5'/>
      <circle cx='238' cy='240' r='6.5'/><rect x='229' y='248' width='18' height='25' rx='5'/>
      <circle cx='270' cy='244' r='6.5'/><rect x='261' y='252' width='18' height='22' rx='5'/>
      <circle cx='295' cy='246' r='6.5'/><rect x='286' y='254' width='18' height='21' rx='5'/>
    </g>
    <g fill='#C84B31'>
      <circle cx='122' cy='260' r='8'/><rect x='110' y='270' width='24' height='28' rx='7'/>
      <rect x='137' y='278' width='13' height='19' rx='3' fill='#F8F4EC'/><line x1='143' y1='270' x2='143' y2='278' stroke='#F8F4EC' stroke-width='2'/>
      <circle cx='192' cy='262' r='8'/><rect x='180' y='272' width='24' height='27' rx='7'/>
      <circle cx='252' cy='261' r='8'/><rect x='240' y='271' width='24' height='28' rx='7'/>
      <rect x='267' y='279' width='13' height='19' rx='3' fill='#F8F4EC'/><line x1='273' y1='271' x2='273' y2='279' stroke='#F8F4EC' stroke-width='2'/>
      <circle cx='318' cy='263' r='8'/><rect x='306' y='273' width='24' height='26' rx='7'/>
    </g>
    <rect x='232' y='16' width='192' height='28' rx='14' fill='#C84B31' fill-opacity='0.94'/>
    <text x='328' y='34' text-anchor='middle' fill='#FFFFFF' font-size='10.5' font-weight='700' font-family='sans-serif'>", pill_txt, "</text>
  </svg>")
}

get_crowd_dense_svg <- function(lang) {
  lbl <- if (lang == "ja") "混雑負荷: 80% (東部・中心部)" else if (lang == "id") "BEBAN: 80% (TIMUR + PUSAT)" else "LOAD: 80% (EAST + CENTRAL)"
  paste0("<svg viewBox='0 0 380 155' fill='none' xmlns='http://www.w3.org/2000/svg' style='width:100%; border-radius:10px; display:block;'>
    <rect width='380' height='155' fill='#261718'/>
    <circle cx='190' cy='95' r='115' fill='#C84B31' fill-opacity='0.28'/>
    <rect x='12' y='28' width='78' height='95' fill='#14181F' stroke='#57534E' stroke-width='1'/>
    <path d='M6 28 L51 10 L96 28 Z' fill='#C84B31'/>
    <rect x='290' y='28' width='78' height='95' fill='#14181F' stroke='#57534E' stroke-width='1'/>
    <path d='M284 28 L329 10 L374 28 Z' fill='#C84B31'/>
    <rect x='0' y='118' width='380' height='37' fill='#1C1917'/>
    <g fill='#FCA5A5'>
      <circle cx='115' cy='78' r='5.5'/><rect x='108' y='85' width='14' height='18' rx='4'/>
      <circle cx='135' cy='76' r='5.5'/><rect x='128' y='83' width='14' height='20' rx='4'/>
      <circle cx='155' cy='79' r='5.5'/><rect x='148' y='86' width='14' height='17' rx='4'/>
      <circle cx='175' cy='75' r='5.5'/><rect x='168' y='82' width='14' height='21' rx='4'/>
      <circle cx='195' cy='78' r='5.5'/><rect x='188' y='85' width='14' height='18' rx='4'/>
      <circle cx='215' cy='76' r='5.5'/><rect x='208' y='83' width='14' height='20' rx='4'/>
      <circle cx='235' cy='79' r='5.5'/><rect x='228' y='86' width='14' height='17' rx='4'/>
      <circle cx='255' cy='77' r='5.5'/><rect x='248' y='84' width='14' height='19' rx='4'/>
    </g>
    <g fill='#F8F4EC'>
      <circle cx='105' cy='98' r='7'/><rect x='95' y='107' width='20' height='25' rx='5'/>
      <circle cx='132' cy='96' r='7'/><rect x='122' y='105' width='20' height='27' rx='5'/>
      <circle cx='160' cy='99' r='7'/><rect x='150' y='108' width='20' height='24' rx='5'/>
      <circle cx='188' cy='96' r='7'/><rect x='178' y='105' width='20' height='27' rx='5'/>
      <circle cx='216' cy='98' r='7'/><rect x='206' y='107' width='20' height='25' rx='5'/>
      <circle cx='244' cy='97' r='7'/><rect x='234' y='106' width='20' height='26' rx='5'/>
      <circle cx='270' cy='99' r='7'/><rect x='260' y='108' width='20' height='24' rx='5'/>
    </g>
    <rect x='144' y='118' width='11' height='16' rx='2' fill='#F59E0B'/>
    <rect x='227' y='118' width='11' height='16' rx='2' fill='#F59E0B'/>
    <rect x='98' y='16' width='184' height='22' rx='11' fill='#C84B31'/>
    <text x='190' y='31' text-anchor='middle' fill='#FFFFFF' font-size='10' font-weight='800' font-family='sans-serif'>", lbl, "</text>
  </svg>")
}

get_crowd_calm_svg <- function(lang) {
  lbl <- if (lang == "ja") "分散受入枠: 20% → 32%" else if (lang == "id") "ZONA ALTERNATIF: 20% → 32%" else "DISPERSAL ZONE: 20% → 32%"
  paste0("<svg viewBox='0 0 380 155' fill='none' xmlns='http://www.w3.org/2000/svg' style='width:100%; border-radius:10px; display:block;'>
    <rect width='380' height='155' fill='#132620'/>
    <circle cx='190' cy='85' r='110' fill='#2D6A4F' fill-opacity='0.35'/>
    <path d='M0 118 Q95 72 190 105 Q285 75 380 112 L380 155 L0 155 Z' fill='#1B3B30'/>
    <g stroke='#C84B31' stroke-width='4' stroke-linecap='round'>
      <line x1='85' y1='46' x2='85' y2='118'/><line x1='135' y1='46' x2='135' y2='118'/>
      <path d='M72 46 Q110 38 148 46' stroke-width='5'/><line x1='78' y1='60' x2='142' y2='60' stroke-width='3.5'/>
    </g>
    <g fill='#A7F3D0'>
      <circle cx='110' cy='94' r='6.5'/><rect x='101' y='102' width='18' height='24' rx='5'/>
      <circle cx='215' cy='96' r='6.5'/><rect x='206' y='104' width='18' height='23' rx='5'/>
      <circle cx='242' cy='98' r='6'/><rect x='234' y='106' width='16' height='21' rx='5'/>
      <circle cx='305' cy='93' r='6.5'/><rect x='296' y='101' width='18' height='24' rx='5'/>
    </g>
    <rect x='98' y='16' width='184' height='22' rx='11' fill='#2D6A4F'/>
    <text x='190' y='31' text-anchor='middle' fill='#FFFFFF' font-size='10' font-weight='800' font-family='sans-serif'>", lbl, "</text>
  </svg>")
}

get_biz_img_1 <- function(lang) {
  t1 <- if (lang == "ja") "祇園 (混雑92%)" else if (lang == "id") "GION (PADAT 92%)" else "GION (92% FULL)"
  t2 <- if (lang == "ja") "伏見 (28%)" else if (lang == "id") "FUSHIMI (28%)" else "FUSHIMI (28%)"
  t3 <- if (lang == "ja") "割引クーポン 20%OFF" else if (lang == "id") "KUPON DISKON 20%" else "VOUCHER -20% OFF"
  paste0("<svg viewBox='0 0 360 120' fill='none' xmlns='http://www.w3.org/2000/svg' style='width:100%; border-radius:9px; margin-bottom:10px; display:block;'>
    <rect width='360' height='120' fill='#FDF2EE'/>
    <path d='M0 35 H360 M0 85 H360 M90 0 V120 M270 0 V120' stroke='#E2D9C8' stroke-width='1.5'/>
    <path d='M75 78 Q175 20 265 48' stroke='#C84B31' stroke-width='3' stroke-dasharray='6 4'/>
    <circle cx='75' cy='78' r='16' fill='#C84B31' fill-opacity='0.2'/><circle cx='75' cy='78' r='7' fill='#C84B31'/>
    <text x='75' y='106' text-anchor='middle' fill='#991B1B' font-size='9.5' font-weight='700' font-family='sans-serif'>", t1, "</text>
    <circle cx='265' cy='48' r='18' fill='#2D6A4F' fill-opacity='0.2'/><circle cx='265' cy='48' r='8' fill='#2D6A4F'/>
    <text x='265' y='78' text-anchor='middle' fill='#166534' font-size='9.5' font-weight='700' font-family='sans-serif'>", t2, "</text>
    <rect x='214' y='86' width='134' height='24' rx='6' fill='#14181F'/>
    <text x='281' y='102' text-anchor='middle' fill='#E2B857' font-size='9' font-weight='700' font-family='sans-serif'>", t3, "</text>
  </svg>")
}

get_biz_img_2 <- function(lang) {
  t1 <- if (lang == "ja") "京都駅" else if (lang == "id") "STASIUN" else "STATION"
  t2 <- if (lang == "ja") "手荷物直送便" else if (lang == "id") "KURIR KOPER" else "LUGGAGE PASS"
  t3 <- if (lang == "ja") "ホテル・旅館" else if (lang == "id") "HOTEL / RYOKAN" else "HOTEL / RYOKAN"
  paste0("<svg viewBox='0 0 360 120' fill='none' xmlns='http://www.w3.org/2000/svg' style='width:100%; border-radius:9px; margin-bottom:10px; display:block;'>
    <rect width='360' height='120' fill='#EEF2FF'/>
    <line x1='20' y1='96' x2='340' y2='96' stroke='#94A3B8' stroke-width='2'/>
    <rect x='26' y='34' width='64' height='62' rx='5' fill='#1E3A5F'/>
    <rect x='36' y='44' width='44' height='14' rx='2' fill='#93C5FD'/>
    <text x='58' y='78' text-anchor='middle' fill='#FFFFFF' font-size='9' font-weight='700' font-family='sans-serif'>", t1, "</text>
    <rect x='132' y='46' width='92' height='42' rx='8' fill='#C84B31'/>
    <rect x='194' y='53' width='22' height='16' rx='3' fill='#F8F4EC'/>
    <circle cx='152' cy='90' r='9' fill='#14181F'/><circle cx='206' cy='90' r='9' fill='#14181F'/>
    <text x='163' y='72' text-anchor='middle' fill='#FFFFFF' font-size='8.5' font-weight='800' font-family='sans-serif'>", t2, "</text>
    <rect x='268' y='30' width='66' height='66' rx='5' fill='#2D6A4F'/>
    <path d='M262 30 L301 14 L340 30 Z' fill='#14181F'/>
    <text x='301' y='68' text-anchor='middle' fill='#FFFFFF' font-size='8.5' font-weight='700' font-family='sans-serif'>", t3, "</text>
  </svg>")
}

get_biz_img_3 <- function(lang) {
  t1 <- if (lang == "ja") "太陽光発電" else if (lang == "id") "TENAGA SURYA" else "SOLAR POWERED"
  t2 <- if (lang == "ja") "混雑センサー" else if (lang == "id") "Sensor Antrean" else "Live Queue Sensor"
  t3 <- if (lang == "ja") "マナー啓発AI" else if (lang == "id") "PANDUAN ETIKA" else "ETIQUETTE AI"
  t4 <- if (lang == "ja") "4言語リアルタイム" else if (lang == "id") "Layar 4 Bahasa" else "4-Language Display"
  paste0("<svg viewBox='0 0 360 120' fill='none' xmlns='http://www.w3.org/2000/svg' style='width:100%; border-radius:9px; margin-bottom:10px; display:block;'>
    <rect width='360' height='120' fill='#ECFDF5'/>
    <polygon points='145,14 215,14 205,24 155,24' fill='#1E3A5F'/>
    <rect x='148' y='24' width='64' height='84' rx='6' fill='#14181F' stroke='#C59B27' stroke-width='2'/>
    <rect x='155' y='32' width='50' height='46' rx='3' fill='#0F172A'/>
    <rect x='161' y='40' width='38' height='6' rx='3' fill='#C84B31'/>
    <rect x='161' y='50' width='22' height='6' rx='3' fill='#2D6A4F'/>
    <text x='180' y='69' text-anchor='middle' fill='#E2B857' font-size='7.5' font-weight='700' font-family='sans-serif'>EN • 中 • 한 • 日</text>
    <rect x='30' y='42' width='98' height='36' rx='8' fill='#FFFFFF' stroke='#A7F3D0'/>
    <text x='79' y='58' text-anchor='middle' fill='#065F46' font-size='8.5' font-weight='700' font-family='sans-serif'>", t1, "</text>
    <text x='79' y='70' text-anchor='middle' fill='#047857' font-size='8' font-family='sans-serif'>", t2, "</text>
    <rect x='232' y='42' width='98' height='36' rx='8' fill='#FFFFFF' stroke='#A7F3D0'/>
    <text x='281' y='58' text-anchor='middle' fill='#065F46' font-size='8.5' font-weight='700' font-family='sans-serif'>", t3, "</text>
    <text x='281' y='70' text-anchor='middle' fill='#047857' font-size='8' font-family='sans-serif'>", t4, "</text>
  </svg>")
}

get_biz_img_4 <- function(lang) {
  t1 <- if (lang == "ja") "京都の伝統工芸" else if (lang == "id") "KERAJINAN KYOTO" else "KYOTO ARTISAN"
  t2 <- if (lang == "ja") "地域店舗・体験ハブ" else if (lang == "id") "HUB UMKM LOKAL" else "LOCAL MSME HUB"
  paste0("<svg viewBox='0 0 360 120' fill='none' xmlns='http://www.w3.org/2000/svg' style='width:100%; border-radius:9px; margin-bottom:10px; display:block;'>
    <rect width='360' height='120' fill='#FEFCE8'/>
    <rect x='55' y='26' width='130' height='78' rx='4' fill='#FFFDF9' stroke='#D97706' stroke-width='1.5'/>
    <path d='M48 26 L120 12 L192 26 Z' fill='#14181F'/>
    <rect x='68' y='32' width='22' height='26' fill='#1E3A5F'/>
    <rect x='95' y='32' width='22' height='26' fill='#C84B31'/>
    <rect x='122' y='32' width='22' height='26' fill='#1E3A5F'/>
    <rect x='149' y='32' width='22' height='26' fill='#C84B31'/>
    <text x='120' y='82' text-anchor='middle' fill='#14181F' font-size='9' font-weight='800' font-family='sans-serif'>", t1, "</text>
    <circle cx='268' cy='58' r='34' fill='#2D6A4F' fill-opacity='0.14'/>
    <path d='M244 56 Q268 82 292 56 Z' fill='#2D6A4F'/>
    <ellipse cx='268' cy='56' rx='24' ry='5' fill='#6EE7B7'/>
    <text x='268' y='96' text-anchor='middle' fill='#92400E' font-size='9' font-weight='700' font-family='sans-serif'>", t2, "</text>
  </svg>")
}

# ------------------------------------------------------------------------------
# 3. PEMUATAN & VALIDASI DATASET OTOMATIS
# ------------------------------------------------------------------------------
dataset_path <- "japan_overtourism_dataset.xlsx"
if (!file.exists(dataset_path)) {
  alt_paths <- c(
    file.path(Sys.getenv("USERPROFILE"), "Downloads", "japan_overtourism_dataset.xlsx"),
    file.path(path.expand("~"), "Downloads", "japan_overtourism_dataset.xlsx")
  )
  found <- alt_paths[file.exists(alt_paths)]
  if (length(found) > 0) {
    dataset_path <- found[1]
  } else {
    stop("File 'japan_overtourism_dataset.xlsx' tidak ditemukan di folder kerja maupun Downloads.")
  }
}

poi_data           <- read_excel(dataset_path, sheet = "POI_Counts")
message_data       <- read_excel(dataset_path, sheet = "Message_Orientation")
artifact_data      <- read_excel(dataset_path, sheet = "Artifact_Types")
spatial_data       <- read_excel(dataset_path, sheet = "Spatial_Scope")
japan_facts        <- read_excel(dataset_path, sheet = "Japan_Facts")
message_artifact   <- read_excel(dataset_path, sheet = "Message_x_Artifact")
source_env         <- read_excel(dataset_path, sheet = "Source_Environment")
article_map        <- read_excel(dataset_path, sheet = "Article_Map")
data_limits        <- read_excel(dataset_path, sheet = "Data_Limits")
spatial_notes      <- read_excel(dataset_path, sheet = "Spatial_Notes")
thematic_synthesis <- read_excel(dataset_path, sheet = "Thematic_Synthesis")

article_map$year_num <- as.numeric(article_map$year)
min_yr <- min(article_map$year_num, na.rm = TRUE)
max_yr <- max(article_map$year_num, na.rm = TRUE)

total_pois     <- sum(poi_data$quantity, na.rm = TRUE)
total_docs     <- sum(artifact_data$count, na.rm = TRUE)
total_articles <- nrow(article_map)
pct_dispersal  <- message_data$percent[grep("Dispersal", message_data$message_orientation)][1]

# ------------------------------------------------------------------------------
# 4. FUNGSI HELPER TERJEMAHAN LENGKAP (DATASET, TABEL & ANTARMUKA ID/EN/JA)
# ------------------------------------------------------------------------------
dt_lang_opt <- function(lang) {
  if (lang == "ja") {
    list(
      search = "検索:",
      lengthMenu = "_MENU_ 件表示",
      info = "_TOTAL_ 件中 _START_〜_END_ 件を表示",
      infoEmpty = "0 件中 0〜0 件を表示",
      zeroRecords = "該当するデータが見つかりません",
      paginate = list(previous = "前へ", `next` = "次へ")
    )
  } else if (lang == "id") {
    list(
      search = "Cari:",
      lengthMenu = "Tampilkan _MENU_ baris",
      info = "Menampilkan _START_ s.d. _END_ dari _TOTAL_ entri",
      infoEmpty = "Menampilkan 0 entri",
      zeroRecords = "Tidak ada data yang cocok",
      paginate = list(previous = "Sebelumnya", `next` = "Berikutnya")
    )
  } else {
    list()
  }
}

tr_sheet_names <- function(sheets, lang) {
  if (lang == "en") return(sheets)
  if (lang == "ja") {
    return(case_when(
      sheets == "POI_Counts"          ~ "POI施設数データ (POI_Counts)",
      sheets == "Message_Orientation" ~ "メッセージ戦略分類 (Message_Orientation)",
      sheets == "Artifact_Types"      ~ "広報媒体タイプ (Artifact_Types)",
      sheets == "Spatial_Scope"       ~ "空間エリア別集計 (Spatial_Scope)",
      sheets == "Japan_Facts"         ~ "日本観光実証指標 (Japan_Facts)",
      sheets == "Message_x_Artifact"  ~ "媒体×戦略クロス表 (Message_x_Artifact)",
      sheets == "Source_Environment"  ~ "発信源環境分類 (Source_Environment)",
      sheets == "Article_Map"         ~ "学術文献マップ (Article_Map)",
      sheets == "Data_Limits"         ~ "データ限界・留意点 (Data_Limits)",
      sheets == "Spatial_Notes"       ~ "空間分析ノート (Spatial_Notes)",
      sheets == "Thematic_Synthesis"  ~ "テーマ別統合分析 (Thematic_Synthesis)",
      TRUE ~ sheets
    ))
  }
  case_when(
    sheets == "POI_Counts"          ~ "Jumlah Fasilitas POI (POI_Counts)",
    sheets == "Message_Orientation" ~ "Orientasi Pesan Kebijakan (Message_Orientation)",
    sheets == "Artifact_Types"      ~ "Jenis Media Komunikasi (Artifact_Types)",
    sheets == "Spatial_Scope"       ~ "Cakupan Wilayah Spasial (Spatial_Scope)",
    sheets == "Japan_Facts"         ~ "Fakta Empiris Jepang (Japan_Facts)",
    sheets == "Message_x_Artifact"  ~ "Matriks Media x Pesan (Message_x_Artifact)",
    sheets == "Source_Environment"  ~ "Lingkungan Sumber (Source_Environment)",
    sheets == "Article_Map"         ~ "Peta Literatur Ilmiah (Article_Map)",
    sheets == "Data_Limits"         ~ "Batasan Data (Data_Limits)",
    sheets == "Spatial_Notes"       ~ "Catatan Spasial (Spatial_Notes)",
    sheets == "Thematic_Synthesis"  ~ "Sintesis Tematik (Thematic_Synthesis)",
    TRUE ~ sheets
  )
}

tr_poi_cat <- function(x, lang) {
  if (lang == "en") return(x)
  if (lang == "ja") {
    return(case_when(
      grepl("Food|Dining|Restaurant|Beverage", x, ignore.case = TRUE) ~ "飲食・レストラン",
      grepl("Shopping|Retail|Store", x, ignore.case = TRUE) ~ "ショッピング・小売",
      grepl("Hotel|Accommodat|Lodging", x, ignore.case = TRUE) ~ "宿泊施設・ホテル",
      grepl("Transport|Station|Transit", x, ignore.case = TRUE) ~ "交通機関・駅",
      grepl("Scenic|Attract|Sight|Leisure", x, ignore.case = TRUE) ~ "観光スポット・名所",
      grepl("Culture|Temple|Shrine|Heritage", x, ignore.case = TRUE) ~ "文化施設・社寺・遺産",
      TRUE ~ x
    ))
  }
  case_when(
    grepl("Food|Dining|Restaurant|Beverage", x, ignore.case = TRUE) ~ "Kuliner & Restoran",
    grepl("Shopping|Retail|Store", x, ignore.case = TRUE) ~ "Belanja & Ritel",
    grepl("Hotel|Accommodat|Lodging", x, ignore.case = TRUE) ~ "Akomodasi & Hotel",
    grepl("Transport|Station|Transit", x, ignore.case = TRUE) ~ "Transportasi & Stasiun",
    grepl("Scenic|Attract|Sight|Leisure", x, ignore.case = TRUE) ~ "Destinasi & Daya Tarik Wisata",
    grepl("Culture|Temple|Shrine|Heritage", x, ignore.case = TRUE) ~ "Budaya, Kuil & Warisan",
    TRUE ~ x
  )
}

tr_poi_examples <- function(cat_raw, ex_raw, lang) {
  if (lang == "en") return(ex_raw)
  if (lang == "ja") {
    return(case_when(
      grepl("Food|Dining|Restaurant|Beverage", cat_raw, ignore.case = TRUE) ~ "飲食店、カフェ、居酒屋、和菓子・抹茶専門店",
      grepl("Shopping|Retail|Store", cat_raw, ignore.case = TRUE) ~ "土産物店、百貨店、商店街、伝統工芸品店",
      grepl("Hotel|Accommodat|Lodging", cat_raw, ignore.case = TRUE) ~ "ホテル、伝統旅館、ゲストハウス、町家宿",
      grepl("Transport|Station|Transit", cat_raw, ignore.case = TRUE) ~ "鉄道駅、市バス停留所、バスターミナル、案内所",
      grepl("Scenic|Attract|Sight|Leisure", cat_raw, ignore.case = TRUE) ~ "展望スポット、庭園、歴史的街並み、観光名所",
      grepl("Culture|Temple|Shrine|Heritage", cat_raw, ignore.case = TRUE) ~ "寺院、神社、美術館、博物館、世界文化遺産",
      TRUE ~ ex_raw
    ))
  }
  case_when(
    grepl("Food|Dining|Restaurant|Beverage", cat_raw, ignore.case = TRUE) ~ "Restoran, kafe, izakaya, kedai matcha & kuliner lokal",
    grepl("Shopping|Retail|Store", cat_raw, ignore.case = TRUE) ~ "Toko suvenir, pusat perbelanjaan, distrik ritel & kerajinan",
    grepl("Hotel|Accommodat|Lodging", cat_raw, ignore.case = TRUE) ~ "Hotel, ryokan tradisional, guesthouse & penginapan machiya",
    grepl("Transport|Station|Transit", cat_raw, ignore.case = TRUE) ~ "Stasiun kereta, halte bus kota, terminal & pusat transit",
    grepl("Scenic|Attract|Sight|Leisure", cat_raw, ignore.case = TRUE) ~ "Titik panorama, taman bersejarah & kawasan wisata utama",
    grepl("Culture|Temple|Shrine|Heritage", cat_raw, ignore.case = TRUE) ~ "Kuil Buddha, kuil Shinto, museum & situs warisan budaya",
    TRUE ~ ex_raw
  )
}

tr_msg_orient <- function(x, lang) {
  if (lang == "en") return(x)
  if (lang == "ja") {
    return(case_when(
      grepl("Dispersal", x, ignore.case = TRUE) ~ "分散誘導・マナー啓発",
      grepl("Restrict", x, ignore.case = TRUE) ~ "規制・立ち入り制限",
      grepl("Invitational", x, ignore.case = TRUE) ~ "代替エリアへの誘客",
      TRUE ~ x
    ))
  }
  case_when(
    grepl("Dispersal", x, ignore.case = TRUE) ~ "Penyebaran Arus & Panduan Perilaku",
    grepl("Restrict", x, ignore.case = TRUE) ~ "Pembatasan & Larangan",
    grepl("Invitational", x, ignore.case = TRUE) ~ "Undangan ke Lokasi Alternatif",
    TRUE ~ x
  )
}

tr_artifact <- function(x, lang) {
  if (lang == "en") return(x)
  if (lang == "ja") {
    return(case_when(
      grepl("Signage|Sign", x, ignore.case = TRUE) ~ "案内板・物理サイン",
      grepl("Web|Portal|Online", x, ignore.case = TRUE) ~ "公式Web・ポータル",
      grepl("Map|Brochure|Guide", x, ignore.case = TRUE) ~ "観光マップ・パンフレット",
      grepl("Social", x, ignore.case = TRUE) ~ "SNSキャンペーン",
      grepl("App|Mobile|Digital", x, ignore.case = TRUE) ~ "モバイルアプリ・デジタル",
      TRUE ~ x
    ))
  }
  case_when(
    grepl("Signage|Sign", x, ignore.case = TRUE) ~ "Papan Penunjuk & Rambu Fisik",
    grepl("Web|Portal|Online", x, ignore.case = TRUE) ~ "Portal Web & Situs Resmi",
    grepl("Map|Brochure|Guide", x, ignore.case = TRUE) ~ "Peta & Brosur Wisata",
    grepl("Social", x, ignore.case = TRUE) ~ "Kampanye Media Sosial",
    grepl("App|Mobile|Digital", x, ignore.case = TRUE) ~ "Aplikasi Mobile & Digital",
    TRUE ~ x
  )
}

tr_spatial <- function(x, lang) {
  if (lang == "en") return(x)
  if (lang == "ja") {
    return(case_when(
      grepl("City-wide|All Kyoto|Municipal", x, ignore.case = TRUE) ~ "京都市全域",
      grepl("Higashiyama|Gion|Eastern", x, ignore.case = TRUE) ~ "東山・祇園エリア",
      grepl("Arashiyama|Western", x, ignore.case = TRUE) ~ "嵐山・西部エリア",
      grepl("Central|Nakagyo|Station", x, ignore.case = TRUE) ~ "中京区・京都駅周辺",
      grepl("Fushimi|Southern", x, ignore.case = TRUE) ~ "伏見・南部エリア",
      grepl("Suburb|Outskirt|Northern", x, ignore.case = TRUE) ~ "郊外・洛北エリア",
      grepl("Transit|Bus|Train", x, ignore.case = TRUE) ~ "市バス・公共交通網",
      TRUE ~ x
    ))
  }
  case_when(
    grepl("City-wide|All Kyoto|Municipal", x, ignore.case = TRUE) ~ "Seluruh Kota Kyoto",
    grepl("Higashiyama|Gion|Eastern", x, ignore.case = TRUE) ~ "Koridor Higashiyama & Gion",
    grepl("Arashiyama|Western", x, ignore.case = TRUE) ~ "Kawasan Arashiyama",
    grepl("Central|Nakagyo|Station", x, ignore.case = TRUE) ~ "Kyoto Pusat & Stasiun",
    grepl("Fushimi|Southern", x, ignore.case = TRUE) ~ "Kawasan Fushimi",
    grepl("Suburb|Outskirt|Northern", x, ignore.case = TRUE) ~ "Wilayah Pinggiran & Utara",
    grepl("Transit|Bus|Train", x, ignore.case = TRUE) ~ "Jaringan Transportasi & Bus",
    TRUE ~ x
  )
}

tr_thematic <- function(x, lang) {
  if (lang == "en") return(x)
  if (lang == "ja") {
    return(case_when(
      grepl("Tourist|Experience|Crowding", x, ignore.case = TRUE) ~ "観光客の快適性と満足度",
      grepl("Resident|Community|Quality", x, ignore.case = TRUE) ~ "地域住民の生活環境と意識",
      grepl("Governance|Policy|Communication", x, ignore.case = TRUE) ~ "観光ガバナンスと政策介入",
      grepl("Spatial|Capacity|Hotspot", x, ignore.case = TRUE) ~ "空間的混雑と環境収容力",
      grepl("Media|Technology|Smart|Digital", x, ignore.case = TRUE) ~ "SNSとスマートツーリズム",
      TRUE ~ x
    ))
  }
  case_when(
    grepl("Tourist|Experience|Crowding", x, ignore.case = TRUE) ~ "Kenyamanan & Pengalaman Wisatawan",
    grepl("Resident|Community|Quality", x, ignore.case = TRUE) ~ "Kualitas Hidup & Sentimen Warga Lokal",
    grepl("Governance|Policy|Communication", x, ignore.case = TRUE) ~ "Tata Kelola & Intervensi Kebijakan",
    grepl("Spatial|Capacity|Hotspot", x, ignore.case = TRUE) ~ "Titik Padat Spasial & Daya Dukung",
    grepl("Media|Technology|Smart|Digital", x, ignore.case = TRUE) ~ "Media Sosial & Pariwisata Cerdas",
    TRUE ~ x
  )
}

tr_reg_term <- function(raw_names, lang) {
  clean <- gsub("_", " ", gsub("artifact_type|message_orientation", "", raw_names))
  if (lang == "en") return(clean)
  if (lang == "ja") {
    return(case_when(
      grepl("Intercept", clean, ignore.case = TRUE) ~ "切片（定数項）",
      grepl("dispersal", clean, ignore.case = TRUE) ~ "分散誘導・マナー啓発",
      grepl("restrict", clean, ignore.case = TRUE) ~ "規制・立ち入り制限",
      grepl("invitational", clean, ignore.case = TRUE) ~ "代替エリアへの誘客",
      grepl("Signage|Sign", clean, ignore.case = TRUE) ~ "案内板・物理サイン",
      grepl("Web|Portal|Online", clean, ignore.case = TRUE) ~ "公式Web・ポータル",
      grepl("Map|Brochure|Guide", clean, ignore.case = TRUE) ~ "観光マップ・パンフレット",
      grepl("Social", clean, ignore.case = TRUE) ~ "SNSキャンペーン",
      grepl("App|Mobile|Digital", clean, ignore.case = TRUE) ~ "モバイルアプリ・デジタル",
      TRUE ~ clean
    ))
  }
  case_when(
    grepl("Intercept", clean, ignore.case = TRUE) ~ "Intersep (Konstanta)",
    grepl("dispersal", clean, ignore.case = TRUE) ~ "Penyebaran & Panduan Perilaku",
    grepl("restrict", clean, ignore.case = TRUE) ~ "Pembatasan & Larangan",
    grepl("invitational", clean, ignore.case = TRUE) ~ "Undangan ke Lokasi Alternatif",
    grepl("Signage|Sign", clean, ignore.case = TRUE) ~ "Papan Penunjuk & Rambu Fisik",
    grepl("Web|Portal|Online", clean, ignore.case = TRUE) ~ "Portal Web & Situs Resmi",
    grepl("Map|Brochure|Guide", clean, ignore.case = TRUE) ~ "Peta & Brosur Wisata",
    grepl("Social", clean, ignore.case = TRUE) ~ "Kampanye Media Sosial",
    grepl("App|Mobile|Digital", clean, ignore.case = TRUE) ~ "Aplikasi Mobile & Digital",
    TRUE ~ clean
  )
}

tr_loc_ja <- function(x, lang) {
  if (lang != "ja") return(x)
  x <- gsub("Kyoto", "京都", x, ignore.case = TRUE)
  x <- gsub("Mt\\. Fuji|Mount Fuji|Fuji", "富士山", x, ignore.case = TRUE)
  x <- gsub("Tokyo", "東京", x, ignore.case = TRUE)
  x <- gsub("Japan", "日本", x, ignore.case = TRUE)
  x <- gsub("Kamakura", "鎌倉", x, ignore.case = TRUE)
  x <- gsub("Nara", "奈良", x, ignore.case = TRUE)
  x <- gsub("Osaka", "大阪", x, ignore.case = TRUE)
  x
}

tr <- function(key, lang = "id") {
  db <- list(
    id = list(
      brand_sub        = "STUDIO ANALITIK PARIWISATA JEPANG",
      nav_exec         = "Ringkasan",
      nav_spatial      = "Spasial & POI",
      nav_policy       = "Tata Kelola",
      nav_models       = "Model Regresi",
      nav_biz          = "Peluang Bisnis",
      nav_repo         = "Repositori Data",
      
      hero_kicker      = "WISATA NYAMAN TANPA BERDESAKAN • INTELIJEN PARIWISATA JEPANG",
      hero_title       = "Menjaga Harmoni Kyoto di Era Overtourism",
      hero_desc        = "Sintesis empiris berbasis literatur ilmiah dan dataset spasial terpublikasi (Kyoto, Gunung Fuji, Tokyo) untuk memetakan titik jenuh destinasi, kenyamanan wisatawan, serta solusi kebijakan berkelanjutan.",
      hero_btn1        = "Simulasi Pengalihan Arus →",
      hero_btn2        = "Peta Spasial 10.636 POI",
      
      kpi1_lbl         = "Fasilitas Wisata (POI)",
      kpi1_sub         = "6 sektor utama Kota Kyoto",
      kpi2_lbl         = "Korpus Literatur Ilmiah",
      kpi2_sub         = "Kajian wisatawan, warga & kebijakan",
      kpi3_lbl         = "Strategi Dispersal",
      kpi3_sub         = "42 dari 64 dokumen tata kelola",
      kpi4_lbl         = "Densitas Kritis Puncak",
      kpi4_sub         = ">50 juta kunjungan/tahun di Kyoto",
      
      crowd_sec_kicker = "VISUALISASI KEPADATAN SPASIAL",
      crowd_sec_title  = "Potret Kontras Kepadatan Wisatawan di Kyoto",
      crowd_sec_sub    = "Ilustrasi ketimpangan distribusi 80% beban kunjungan yang menumpuk di koridor Timur & Pusat dibandingkan zona alternatif.",
      crowd_left_title = "Koridor Padat: Higashiyama, Gion & Pusat (80% Beban)",
      crowd_left_desc  = "Penumpukan pelancong, antrean bus kota, dan kebisingan koper di gang sempit memicu stres warga lokal serta menurunkan kenyamanan wisatawan.",
      crowd_right_title= "Zona Alternatif: Fushimi, Sakyo & Utara (20% → 32%)",
      crowd_right_desc = "Kapasitas ruang budaya dan kuliner lokal masih sangat terbuka untuk menyerap pengalihan arus wisatawan secara berkelanjutan.",
      
      sec_impact_kicker= "SINTESIS EMPIRIS",
      sec_impact       = "Empat Dimensi Dampak Overtourism",
      sec_impact_sub   = "Pemetaan sistematis dampak kepadatan terhadap pengalaman pelancong dan ruang hidup warga lokal.",
      sec_donut_kicker = "PILAR KAJIAN",
      sec_donut        = "Distribusi Tema Literatur",
      donut_hint       = "Arahkan kursor ke segmen cincin untuk melihat rincian jumlah dan kode ID studi.",
      method_note      = "Catatan Integritas Data: Seluruh metrik pada platform ini merupakan hasil kodifikasi data sekunder terpublikasi dan sintesis literatur ilmiah internasional (Hao et al. 2025, Boukamba 2026, Zhu 2025, Sakamoto 2025).",
      
      poi_filter_hdr   = "Filter Eksplorasi Fasilitas Pariwisata (POI Kyoto) & Zona Kebijakan",
      poi_thresh_lbl   = "Ambang Minimal Jumlah Fasilitas (POI):",
      spa_thresh_lbl   = "Minimal Dokumen Kebijakan per Zona:",
      poi_order_lbl    = "Urutan Tampilan POI:",
      order_desc       = "Terbanyak",
      order_alpha      = "Abjad (A-Z)",
      poi_card_hdr     = "Distribusi Titik Fasilitas Wisata (10.133 POI Terkategori)",
      poi_src_note     = "Sumber: Hao et al. (2025) [A27] — Dataset GPS & POI Kota Kyoto.",
      poi_axis_x       = "Jumlah Fasilitas (POI)",
      spa_card_hdr     = "Intervensi Komunikasi per Wilayah Spasial",
      spa_src_note     = "Sumber: Boukamba (2026) [A03] — Pemetaan 64 Dokumen Tata Kelola.",
      spa_axis_x       = "Jumlah Dokumen Kebijakan",
      poi_tbl_hdr      = "Inventaris Kategori POI & Contoh Fasilitas Nyata",
      col_cat          = "Kategori POI",
      col_qty          = "Jumlah",
      col_share        = "Proporsi",
      col_ex           = "Contoh Fasilitas Nyata",
      col_src          = "Sumber Referensi",
      
      msg_card_hdr     = "Orientasi Pesan Kebijakan Publik (n = 64)",
      art_card_hdr     = "Saluran Media Komunikasi Publik",
      cross_card_hdr   = "Matriks Silang: Saluran Media vs Strategi Pesan",
      mode_stack       = "Bertumpuk (Stacked)",
      mode_group       = "Berdampingan (Grouped)",
      sim_card_hdr     = "Simulator Kebijakan Pengalihan Arus Wisatawan (Dispersal)",
      sim_slider_lbl   = "Target Pengalihan Arus Wisatawan dari Zona Padat (%):",
      sim_int_lbl      = "Intensitas Kebijakan",
      sim_s0           = "Kondisi Awal (Tanpa Pengalihan)",
      sim_s1           = "Intervensi Moderat (Target Realistis)",
      sim_s2           = "Intervensi Agresif (Multi-Rute Terpadu)",
      sim_z1           = "Timur (Higashiyama / Gion)",
      sim_z2           = "Pusat (Nakagyo / Stasiun)",
      sim_z3           = "Alternatif (Fushimi / Sakyo)",
      sim_base_lbl     = "Kondisi Awal:",
      sim_scen_base    = "Kondisi Awal",
      sim_scen_proj    = "Proyeksi Pengalihan",
      sim_axis_y       = "Proporsi Beban Wisatawan (%)",
      
      reg_card_hdr     = "Pemodelan Regresi: Pola Komunikasi & Intervensi Spasial Mitigasi Overtourism",
      reg_intro        = "Eksplorasi hubungan kuantitatif pada korpus tata kelola Kyoto (n = 64 artefak komunikasi) untuk menguji pengaruh jenis media dan orientasi pesan terhadap intensitas kebijakan.",
      reg_radio_lbl    = "Pilih Spesifikasi Model Regresi:",
      reg_m1_lbl       = "Model 1: GLM Poisson (Media & Orientasi Pesan -> Jumlah Dokumen)",
      reg_m2_lbl       = "Model 2: Regresi Linear OLS (Komposisi Strategi -> Total Dokumen per Zona)",
      reg_coef_hdr     = "Estimasi Koefisien & Interval Kepercayaan 95%",
      reg_fit_hdr      = "Metrik Kelayakan Model",
      reg_diag_hdr     = "Diagnostik: Nilai Aktual vs Prediksi Model",
      reg_heat_hdr     = "Peta Panas (Heatmap): Intensitas Saluran Media x Strategi Pesan",
      reg_tbl_hdr      = "Tabel Ringkasan Parameter Regresi Lengkap",
      reg_axis_coef    = "Estimasi Koefisien (Interval Kepercayaan 95%)",
      reg_axis_act     = "Nilai Aktual (y)",
      reg_axis_pred    = "Nilai Prediksi (ŷ)",
      reg_note         = "Catatan Metodologis: Model regresi diestimasi menggunakan data agregat sekunder terpublikasi (N = 15 sel matriks media-pesan dan N = 7 zona spasial) sebagai analisis pola kebijakan eksploratif.",
      
      biz_hero_kicker  = "STRATEGI KOMERSIAL & INOVASI BERKELANJUTAN • SOLUSI BERBASIS DATA",
      biz_hero_title   = "Peluang Bisnis Strategis dari Analisis Overtourism Jepang",
      biz_hero_desc    = "Menerjemahkan celah infrastruktur digital, kepadatan spasial 10.636 titik POI, dan dominasi strategi dispersal (65,6%) menjadi empat model bisnis bernilai tambah tinggi.",
      biz_cards_hdr    = "Empat Pilar Peluang Bisnis Berbasis Bukti Empiris & Visualisasi Konsep",
      biz_matrix_hdr   = "Matriks Prioritas: Dampak Mitigasi Kepadatan vs Kelayakan Komersial",
      biz_tbl_hdr      = "Rincian Model Bisnis, Bukti Data & Skema Monetisasi",
      biz_axis_x       = "Kelayakan Implementasi & Komersial (Skor 1–10)",
      biz_axis_y       = "Dampak Pengurangan Kepadatan (Skor 1–10)",
      biz_note         = "Rekomendasi Strategis: Sinergi antara aplikasi insentif rute (B2C) dan penyediaan smart signage multibahasa (B2G) menawarkan potensi adopsi tercepat karena selaras langsung dengan prioritas kebijakan pemerintah kota Kyoto.",
      
      repo_tab1        = "Katalog Literatur Riset",
      repo_tab2        = "Indikator Empiris Jepang",
      repo_tab3        = "Eksplorasi Lembar Data Excel",
      repo_tab4        = "Batasan Metodologi",
      yr_slider_lbl    = "Saring Rentang Tahun Publikasi:",
      sheet_pick_lbl   = "Pilih Lembar Data (Sheet) Excel:"
    ),
    en = list(
      brand_sub        = "JAPAN TOURISM ANALYTICS STUDIO",
      nav_exec         = "Overview",
      nav_spatial      = "Spatial & POIs",
      nav_policy       = "Governance",
      nav_models       = "Regression",
      nav_biz          = "Ventures",
      nav_repo         = "Repository",
      
      hero_kicker      = "COMFORTABLE & BALANCED TRAVEL • JAPAN TOURISM INTELLIGENCE",
      hero_title       = "Preserving Kyoto's Harmony in the Era of Overtourism",
      hero_desc        = "Evidence synthesis across peer-reviewed studies and published spatial datasets (Kyoto, Mt. Fuji, Tokyo) mapping destination crowding, visitor comfort, and sustainable policy interventions.",
      hero_btn1        = "Dispersal Simulator →",
      hero_btn2        = "Explore 10,636 POIs",
      
      kpi1_lbl         = "Tourism Facilities (POIs)",
      kpi1_sub         = "6 core Kyoto urban sectors",
      kpi2_lbl         = "Curated Literature Corpus",
      kpi2_sub         = "Tourist, resident & policy studies",
      kpi3_lbl         = "Dispersal & Etiquette Focus",
      kpi3_sub         = "42 of 64 governance artifacts",
      kpi4_lbl         = "Critical Peak Density",
      kpi4_sub         = ">50M annual Kyoto visits pre-COVID",
      
      crowd_sec_kicker = "SPATIAL CROWDING VISUALIZATION",
      crowd_sec_title  = "Visual Contrast of Tourist Density Across Kyoto",
      crowd_sec_sub    = "Illustrating the spatial imbalance where 80% of visitor load concentrates in Eastern & Central corridors versus under-visited alternative districts.",
      crowd_left_title = "Congested Corridor: Higashiyama, Gion & Central (80% Load)",
      crowd_left_desc  = "Heavy tourist foot traffic, overcrowded city buses, and rolling suitcase noise in narrow alleys strain local residents and erode visitor comfort.",
      crowd_right_title= "Alternative Districts: Fushimi, Sakyo & North (20% → 32%)",
      crowd_right_desc = "Spacious cultural landmarks and authentic neighborhood dining have ample capacity to absorb sustainable visitor dispersal.",
      
      sec_impact_kicker= "EMPIRICAL SYNTHESIS",
      sec_impact       = "Four Dimensions of Overtourism Impact",
      sec_impact_sub   = "Systematic mapping of crowding pressures on traveler experience and local residential life.",
      sec_donut_kicker = "RESEARCH PILLARS",
      sec_donut        = "Literature Thematic Distribution",
      donut_hint       = "Hover over ring segments to inspect study counts and IDs.",
      method_note      = "Data Integrity Note: All figures represent extracted secondary empirical values and coded synthesis from peer-reviewed literature (Hao et al. 2025, Boukamba 2026, Zhu 2025, Sakamoto 2025).",
      
      poi_filter_hdr   = "Tourism Facilities (Kyoto POIs) & Policy Zone Explorer Filters",
      poi_thresh_lbl   = "Minimum Facility Count Threshold (POI):",
      spa_thresh_lbl   = "Minimum Policy Documents per Zone:",
      poi_order_lbl    = "POI Sort Order:",
      order_desc       = "Highest First",
      order_alpha      = "Alphabetical (A-Z)",
      poi_card_hdr     = "Distribution of Tourism Points of Interest (10,133 Categorized POIs)",
      poi_src_note     = "Source: Hao et al. (2025) [A27] — Kyoto City GPS & POI Dataset.",
      poi_axis_x       = "Number of Facilities (POI)",
      spa_card_hdr     = "Communication Interventions by Spatial Zone",
      spa_src_note     = "Source: Boukamba (2026) [A03] — Governance Artifact Mapping (n = 64).",
      spa_axis_x       = "Policy Document Count",
      poi_tbl_hdr      = "POI Category Inventory & Real-World Facility Examples",
      col_cat          = "POI Category",
      col_qty          = "Quantity",
      col_share        = "Share",
      col_ex           = "Real-World Examples",
      col_src          = "Source Reference",
      
      msg_card_hdr     = "Public Policy Message Orientation (n = 64)",
      art_card_hdr     = "Public Communication Media Channels",
      cross_card_hdr   = "Cross-Matrix: Media Channel vs Message Strategy",
      mode_stack       = "Stacked",
      mode_group       = "Grouped",
      sim_card_hdr     = "Interactive Visitor Dispersal Policy Simulator",
      sim_slider_lbl   = "Visitor Dispersal Target from Congested Zones (%):",
      sim_int_lbl      = "Policy Intensity",
      sim_s0           = "Current Baseline (No Diversion)",
      sim_s1           = "Moderate Intervention (Realistic Target)",
      sim_s2           = "Aggressive Intervention (Multi-Route Rerouting)",
      sim_z1           = "Eastern (Higashiyama / Gion)",
      sim_z2           = "Central (Nakagyo / Station)",
      sim_z3           = "Alternative (Fushimi / Sakyo)",
      sim_base_lbl     = "Baseline:",
      sim_scen_base    = "Current Baseline",
      sim_scen_proj    = "Dispersal Projection",
      sim_axis_y       = "Visitor Load Share (%)",
      
      reg_card_hdr     = "Regression Modeling: Statistical Patterns in Overtourism Mitigation",
      reg_intro        = "Quantitative modeling of Kyoto's governance corpus (n = 64 artifacts) evaluating how media channels and strategic message orientations drive policy intensity.",
      reg_radio_lbl    = "Select Regression Model Specification:",
      reg_m1_lbl       = "Model 1: Poisson GLM (Media & Message Orientation -> Document Count)",
      reg_m2_lbl       = "Model 2: Linear OLS (Strategy Composition -> Total Documents per Zone)",
      reg_coef_hdr     = "Coefficient Estimates & 95% Confidence Intervals",
      reg_fit_hdr      = "Model Goodness-of-Fit Metrics",
      reg_diag_hdr     = "Diagnostics: Actual vs Model-Predicted Values",
      reg_heat_hdr     = "Heatmap: Media Channel x Strategic Message Intensity",
      reg_tbl_hdr      = "Complete Regression Parameter Summary Table",
      reg_axis_coef    = "Coefficient Estimate (95% CI)",
      reg_axis_act     = "Actual Value (y)",
      reg_axis_pred    = "Predicted Value (ŷ)",
      reg_note         = "Methodological Note: Models are estimated on published secondary aggregate tables (N = 15 media-message cells and N = 7 spatial zones) as exploratory policy pattern diagnostics.",
      
      biz_hero_kicker  = "COMMERCIAL STRATEGY & SUSTAINABLE INNOVATION • DATA-DRIVEN VENTURES",
      biz_hero_title   = "Strategic Business Opportunities from Japan Overtourism Analytics",
      biz_hero_desc    = "Translating digital infrastructure gaps, spatial clustering across 10,636 POIs, and the 65.6% dispersal policy focus into four high-impact commercial ventures.",
      biz_cards_hdr    = "Four Evidence-Backed Business Opportunity Pillars & Concept Visuals",
      biz_matrix_hdr   = "Priority Matrix: Congestion Mitigation Impact vs Commercial Feasibility",
      biz_tbl_hdr      = "Business Model Breakdown, Empirical Evidence & Monetization",
      biz_axis_x       = "Commercial & Implementation Feasibility (Score 1–10)",
      biz_axis_y       = "Congestion Mitigation Impact (Score 1–10)",
      biz_note         = "Strategic Takeaway: Combining B2C route-incentive apps with B2G multilingual smart signage offers the fastest market entry by directly aligning with Kyoto municipal dispersal targets.",
      
      repo_tab1        = "Research Literature Catalog",
      repo_tab2        = "Japan Empirical Indicators",
      repo_tab3        = "Excel Dataset Explorer",
      repo_tab4        = "Methodological Caveats",
      yr_slider_lbl    = "Filter Publication Year Range:",
      sheet_pick_lbl   = "Select Excel Dataset Sheet:"
    ),
    ja = list(
      brand_sub        = "日本観光データ分析スタジオ",
      nav_exec         = "概要",
      nav_spatial      = "空間・POI施設",
      nav_policy       = "観光政策",
      nav_models       = "回帰モデル",
      nav_biz          = "ビジネス機会",
      nav_repo         = "文献・データ",
      
      hero_kicker      = "快適な分散型観光の実現 • 持続可能な観光インテリジェンス",
      hero_title       = "オーバーツーリズム時代における京都の調和を守る",
      hero_desc        = "査読付き学術文献と公開空間データ（京都・富士山・東京）の統合分析により、観光地の混雑限界点・観光客の快適性・持続可能な政策介入を可視化します。",
      hero_btn1        = "分散シミュレーター →",
      hero_btn2        = "10,636件のPOIを探索",
      
      kpi1_lbl         = "観光関連施設 (POI)",
      kpi1_sub         = "京都市内6つの主要セクター",
      kpi2_lbl         = "厳選学術文献コーパス",
      kpi2_sub         = "観光客・住民・政策に関する研究",
      kpi3_lbl         = "分散誘導・マナー戦略",
      kpi3_sub         = "全64件の公共政策文書中42件",
      kpi4_lbl         = "ピーク時訪問密度",
      kpi4_sub         = "京都年間訪問者数 5,000万人超",
      
      crowd_sec_kicker = "空間的混雑のビジュアル比較",
      crowd_sec_title  = "京都市内における観光客集中のコントラスト",
      crowd_sec_sub    = "東部・中心部に80%の観光負荷が集中する現状と、分散受け入れ余力のある代替エリアの空間比較イラスト。",
      crowd_left_title = "過密エリア：東山・祇園・中心部（負荷80%）",
      crowd_left_desc  = "観光客の集中、市バスの満員状態、路地裏でのスーツケース騒音が地域住民の生活環境と観光客の満足度を低下させています。",
      crowd_right_title= "代替エリア：伏見・左京・洛北（20% → 32%）",
      crowd_right_desc = "豊かな文化資源と地域飲食店の受け入れ余力が高く、持続可能な観光分散の受け皿として機能します。",
      
      sec_impact_kicker= "実証的統合分析",
      sec_impact       = "オーバーツーリズム影響の4つの次元",
      sec_impact_sub   = "観光客の体験品質と地域住民の暮らしに対する混雑圧力の体系的マッピング。",
      sec_donut_kicker = "研究の柱",
      sec_donut        = "学術文献テーマ別構成比",
      donut_hint       = "リングの各セグメントにカーソルを合わせると研究件数とIDが表示されます。",
      method_note      = "データ整合性に関する注記：本プラットフォームの指標は国際査読論文および公開空間データセット（Hao et al. 2025, Boukamba 2026, Zhu 2025, Sakamoto 2025）に基づく二次分析値です。",
      
      poi_filter_hdr   = "京都観光施設（POI）および政策エリア探索フィルター",
      poi_thresh_lbl   = "最小施設数しきい値（POI）：",
      spa_thresh_lbl   = "エリア別最小政策文書数：",
      poi_order_lbl    = "POI表示順序：",
      order_desc       = "件数が多い順",
      order_alpha      = "名前順",
      poi_card_hdr     = "観光関連施設（POI）のカテゴリ別分布（10,133件分類済）",
      poi_src_note     = "出典：Hao et al. (2025) [A27] — 京都市GPS・POIデータセット",
      poi_axis_x       = "施設数 (POI)",
      spa_card_hdr     = "空間エリア別の広報・政策介入件数",
      spa_src_note     = "出典：Boukamba (2026) [A03] — 観光ガバナンス文書64件のマッピング",
      spa_axis_x       = "政策文書数",
      poi_tbl_hdr      = "POIカテゴリ一覧および具体施設例",
      col_cat          = "POIカテゴリ",
      col_qty          = "施設数",
      col_share        = "構成比",
      col_ex           = "具体施設例",
      col_src          = "出典",
      
      msg_card_hdr     = "公共政策メッセージの方向性 (n = 64)",
      art_card_hdr     = "公共コミュニケーション媒体チャネル",
      cross_card_hdr   = "クロス集計：媒体チャネル × メッセージ戦略",
      mode_stack       = "積み上げ (Stacked)",
      mode_group       = "並列比較 (Grouped)",
      sim_card_hdr     = "観光客分散政策シミュレーター（インタラクティブ）",
      sim_slider_lbl   = "過密エリアからの観光客分散目標率 (%)：",
      sim_int_lbl      = "政策介入レベル",
      sim_s0           = "現状ベースライン（分散施策なし）",
      sim_s1           = "中程度の介入（現実的な分散目標）",
      sim_s2           = "積極的な介入（広域マルチ・ルート誘導）",
      sim_z1           = "東部（東山・祇園）",
      sim_z2           = "中心部（中京・京都駅）",
      sim_z3           = "代替エリア（伏見・左京）",
      sim_base_lbl     = "初期値：",
      sim_scen_base    = "現状ベースライン",
      sim_scen_proj    = "分散シミュレーション後",
      sim_axis_y       = "観光客負荷割合 (%)",
      
      reg_card_hdr     = "回帰モデリング：オーバーツーリズム緩和策の統計的パターン",
      reg_intro        = "京都の観光ガバナンス文書（n = 64）を対象に、媒体チャネルとメッセージ戦略が政策強度に与える影響を定量的に検証します。",
      reg_radio_lbl    = "回帰モデル仕様を選択：",
      reg_m1_lbl       = "モデル1：ポアソンGLM（媒体・メッセージ方向性 → 文書件数）",
      reg_m2_lbl       = "モデル2：線形OLS回帰（戦略構成 → エリア別総文書数）",
      reg_coef_hdr     = "回帰係数推定値と95%信頼区間",
      reg_fit_hdr      = "モデル適合度指標",
      reg_diag_hdr     = "診断プロット：実測値 vs モデル予測値",
      reg_heat_hdr     = "ヒートマップ：媒体チャネル × 戦略メッセージ強度",
      reg_tbl_hdr      = "回帰パラメータ推定結果一覧",
      reg_axis_coef    = "係数推定値（95%信頼区間）",
      reg_axis_act     = "実測値 (y)",
      reg_axis_pred    = "予測値 (ŷ)",
      reg_note         = "分析手法注記：本回帰モデルは公開集計データ（N = 15セルおよびN = 7空間エリア）を用いた探索的政策パターン分析です。",
      
      biz_hero_kicker  = "商業戦略と持続可能なイノベーション • データ駆動型新規事業",
      biz_hero_title   = "日本のオーバーツーリズム分析から生まれる戦略的ビジネス機会",
      biz_hero_desc    = "デジタル基盤の空白、10,636件のPOI空間集中、および65.6%の分散誘導ニーズを4つの高付加価値ビジネスモデルへと転換します。",
      biz_cards_hdr    = "実証データとコンセプト図解に基づく4つのビジネス機会",
      biz_matrix_hdr   = "優先度マトリクス：混雑緩和インパクト vs 事業実現性",
      biz_tbl_hdr      = "ビジネスモデル詳細・データ根拠・収益化スキーム",
      biz_axis_x       = "実装・商業化の実現性（スコア 1–10）",
      biz_axis_y       = "混雑緩和インパクト（スコア 1–10）",
      biz_note         = "戦略的提言：B2Cのルート誘導クーポンアプリとB2Gの多言語スマートサイネージの連携は、京都市の分散政策と直結するため最も早期の導入が可能です。",
      
      repo_tab1        = "学術文献カタログ",
      repo_tab2        = "日本の実証指標一覧",
      repo_tab3        = "Excelデータシート探索",
      repo_tab4        = "研究手法上の留意点",
      yr_slider_lbl    = "出版年範囲で絞り込み：",
      sheet_pick_lbl   = "Excelデータシートを選択："
    )
  )
  db[[lang]][[key]]
}

# ------------------------------------------------------------------------------
# 5. ANTARMUKA PENGGUNA (UI EDITORIAL RAKU-TABI + 3 BAHASA)
# ------------------------------------------------------------------------------
ui <- page_fluid(
  title = "RAKU-TABI • Japan Overtourism Intelligence",
  theme = app_theme,
  padding = 0,
  
  tags$head(
    tags$style(HTML("
      body { background-color: #F8F4EC !important; color: #14181F !important; }
      .container-fluid { padding: 0 !important; max-width: 100% !important; }
      
      /* Top Editorial Navbar */
      .rt-navbar {
        background: rgba(20, 24, 31, 0.96);
        backdrop-filter: blur(10px);
        border-bottom: 1px solid rgba(248, 244, 236, 0.12);
        padding: 12px 32px;
        position: sticky; top: 0; z-index: 1030;
        display: flex; align-items: center; justify-content: space-between; flex-wrap: wrap; gap: 12px;
      }
      .rt-brand { display: flex; align-items: center; gap: 12px; }
      .rt-brand-title {
        font-family: 'Cormorant Garamond', serif; font-weight: 700; font-size: 21px;
        letter-spacing: 2.2px; color: #F8F4EC; line-height: 1;
      }
      .rt-brand-sub {
        font-size: 9.5px; letter-spacing: 1.5px; color: #D6CFC2; font-weight: 600; margin-top: 3px;
      }
      .rt-nav-links { display: flex; align-items: center; gap: 3px; flex-wrap: wrap; }
      .rt-nav-btn {
        background: transparent !important; border: none !important;
        color: #D6CFC2 !important; font-size: 12.5px !important; font-weight: 500 !important;
        padding: 7px 12px !important; border-radius: 999px !important;
        transition: all 0.2s ease; letter-spacing: 0.2px;
      }
      .rt-nav-btn:hover { color: #FFFFFF !important; background: rgba(248,244,236,0.08) !important; }
      .rt-nav-active {
        background: #C84B31 !important; color: #FFFFFF !important; font-weight: 700 !important;
        box-shadow: 0 4px 14px rgba(200, 75, 49, 0.45);
      }
      .flag-btn-wrap { display: inline-flex; gap: 5px; align-items: center; }
      .flag-only-btn {
        padding: 4px 7px !important; border-radius: 7px !important; border: 1.5px solid transparent !important;
        background: rgba(255,255,255,0.08) !important; transition: all 0.2s ease;
        display: inline-flex; align-items: center; gap: 5px; color: #E2E8F0 !important; font-size: 10.5px !important; font-weight: 700 !important;
      }
      .flag-only-btn:hover { background: rgba(255,255,255,0.18) !important; transform: scale(1.04); }
      .flag-only-active {
        border-color: #C59B27 !important; background: rgba(197, 155, 39, 0.25) !important;
        box-shadow: 0 0 10px rgba(197, 155, 39, 0.45); color: #FDE68A !important;
      }

      /* Main Editorial Wrapper */
      .rt-container { max-width: 1280px; margin: 0 auto; padding: 28px 32px 48px 32px; }

      /* Hero Banner with Vertical Calligraphy & Enso Brush Ring */
      .rt-hero {
        background: linear-gradient(115deg, #0D1015 0%, #171D26 55%, #261618 100%);
        color: #F8F4EC; border-radius: 18px; padding: 40px 42px; margin-bottom: 0;
        position: relative; overflow: hidden;
        box-shadow: 0 20px 45px -15px rgba(20, 24, 31, 0.35);
        border: 1px solid rgba(248, 244, 236, 0.12);
        display: grid; grid-template-columns: 36px 1.2fr 0.8fr; gap: 24px; align-items: center;
      }
      .vertical-jp {
        writing-mode: vertical-rl; text-orientation: upright;
        font-family: serif; font-size: 12.5px; letter-spacing: 5px;
        color: rgba(248, 244, 236, 0.55); border-right: 1px solid rgba(248, 244, 236, 0.18);
        padding-right: 12px; height: 220px; display: flex; align-items: center; justify-content: center;
      }
      .vertical-jp span { color: #C84B31; font-weight: 800; margin-top: 6px; }
      .enso-wrap { position: relative; z-index: 2; }
      .enso-circle {
        position: absolute; left: 95px; top: -18px; width: 165px; height: 165px;
        border-radius: 50%;
        border: 14px solid rgba(200, 75, 49, 0.42);
        border-top-color: rgba(200, 75, 49, 0.72);
        border-right-color: rgba(200, 75, 49, 0.22);
        transform: rotate(-18deg); pointer-events: none; z-index: -1;
      }
      .rt-kicker {
        font-size: 11px; font-weight: 700; letter-spacing: 2px; color: #E2B857;
        text-transform: uppercase; margin-bottom: 10px;
      }
      .rt-h1 {
        font-family: 'Cormorant Garamond', serif; font-size: 40px; font-weight: 700;
        line-height: 1.15; color: #F8F4EC; margin-bottom: 14px;
      }
      .rt-hero-p {
        font-size: 14px; color: #D6CFC2; line-height: 1.65; max-width: 600px; margin-bottom: 22px;
      }
      .hero-cta-row { display: flex; gap: 12px; flex-wrap: wrap; }
      .btn-vermilion {
        background: #C84B31 !important; color: #FFFFFF !important; border: none !important;
        border-radius: 999px !important; padding: 10px 22px !important; font-size: 13px !important;
        font-weight: 700 !important; box-shadow: 0 8px 20px rgba(200, 75, 49, 0.4);
      }
      .btn-vermilion:hover { background: #B03E26 !important; transform: translateY(-1px); }
      .btn-ghost-cream {
        background: rgba(248, 244, 236, 0.08) !important; color: #F8F4EC !important;
        border: 1px solid rgba(248, 244, 236, 0.35) !important; border-radius: 999px !important;
        padding: 10px 20px !important; font-size: 13px !important; font-weight: 600 !important;
      }
      .btn-ghost-cream:hover { background: rgba(248, 244, 236, 0.16) !important; }

      /* 4-Column KPI Strip */
      .rt-kpi-strip {
        background: #FFFDF9; border: 1px solid #E2D9C8; border-radius: 14px;
        margin: -18px 24px 28px 24px; padding: 20px 24px; position: relative; z-index: 5;
        display: grid; grid-template-columns: repeat(4, 1fr); gap: 16px;
        box-shadow: 0 12px 30px rgba(20, 24, 31, 0.07);
      }
      .kpi-strip-item {
        display: flex; align-items: flex-start; gap: 13px; padding-right: 12px;
        border-right: 1px solid #EDE6D8;
      }
      .kpi-strip-item:last-child { border-right: none; padding-right: 0; }
      .kpi-jp-icon {
        width: 40px; height: 40px; border-radius: 10px; background: #FDF2EE;
        border: 1px solid rgba(200, 75, 49, 0.25); color: #C84B31;
        display: flex; align-items: center; justify-content: center; font-size: 17px; flex-shrink: 0;
      }
      .kpi-strip-val {
        font-family: 'Cormorant Garamond', serif; font-size: 27px; font-weight: 700;
        color: #14181F; line-height: 1.05;
      }
      .kpi-strip-lbl { font-size: 12.5px; font-weight: 700; color: #14181F; margin-top: 2px; }
      .kpi-strip-sub { font-size: 11px; color: #78716C; margin-top: 1px; }

      /* Editorial Cards */
      .card {
        background: #FFFDF9 !important; border: 1px solid #E2D9C8 !important;
        border-radius: 16px !important; box-shadow: 0 8px 24px rgba(20, 24, 31, 0.04);
        margin-bottom: 22px; overflow: hidden;
      }
      .card-header {
        background: #FFFDF9 !important; border-bottom: 1px solid #EDE6D8 !important;
        font-family: 'Cormorant Garamond', serif; font-weight: 700; font-size: 20px;
        color: #14181F; padding: 16px 24px;
      }
      .card-sumi {
        background: #14181F !important; color: #F8F4EC !important;
        border: 1px solid #29303D !important; border-radius: 16px !important;
        box-shadow: 0 14px 32px rgba(20, 24, 31, 0.16); margin-bottom: 22px; overflow: hidden;
      }
      .card-sumi .card-header {
        background: #14181F !important; color: #F8F4EC !important;
        border-bottom: 1px solid rgba(248, 244, 236, 0.12) !important;
      }

      /* Impact & Business Visual Tiles */
      .washi-tile {
        background: #F8F4EC; border: 1px solid #E2D9C8; border-radius: 12px; padding: 16px;
        height: 100%; position: relative; transition: all 0.22s ease;
      }
      .washi-tile:hover {
        transform: translateY(-3px); border-color: #C84B31;
        box-shadow: 0 10px 24px rgba(200, 75, 49, 0.09);
      }
      .hanko-stamp {
        display: inline-flex; align-items: center; justify-content: center;
        width: 26px; height: 26px; border: 1.8px solid #C84B31; border-radius: 5px;
        color: #C84B31; font-family: serif; font-weight: 800; font-size: 12px;
        margin-right: 8px; background: rgba(200, 75, 49, 0.06); flex-shrink: 0;
      }
      .biz-badge {
        display: inline-block; font-size: 10px; font-weight: 700; padding: 3px 10px;
        border-radius: 999px; margin-bottom: 8px; letter-spacing: 0.5px;
      }
      .eq-banner {
        background: #14181F; color: #E2B857; font-family: 'JetBrains Mono', monospace;
        padding: 14px 20px; border-radius: 10px; border-left: 4px solid #C84B31;
        font-size: 13.5px; font-weight: 600; margin: 12px 0 4px 0;
      }
      .stat-pill-box {
        background: #F8F4EC; border: 1px solid #E2D9C8; border-radius: 12px; padding: 15px; text-align: center;
      }
      .stat-pill-val { font-family: 'Cormorant Garamond', serif; font-size: 28px; font-weight: 700; color: #14181F; line-height: 1.1; }
      .stat-pill-lbl { font-size: 10.5px; font-weight: 700; color: #78716C; text-transform: uppercase; letter-spacing: 0.7px; margin-top: 4px; }

      .wave-callout {
        background: #FFFDF9; border: 1px solid #E2D9C8; border-left: 4px solid #C84B31;
        border-radius: 12px; padding: 16px 22px; font-size: 13px; color: #44403C;
        position: relative; overflow: hidden;
      }

      /* Footer */
      .rt-footer {
        background: #14181F; color: #D6CFC2; padding: 38px 36px 28px 36px;
        border-top: 3px solid #C84B31; position: relative; overflow: hidden; margin-top: 24px;
      }
      .rt-footer-inner {
        max-width: 1280px; margin: 0 auto; display: grid;
        grid-template-columns: 1.4fr 1fr 1fr; gap: 28px; position: relative; z-index: 2;
      }
      .footer-wave-deco { position: absolute; right: 20px; bottom: -10px; opacity: 0.25; }

      table.dataTable thead th {
        background-color: #F2ECE1 !important; color: #14181F !important;
        border-bottom: 2px solid #D6CBB8 !important; font-weight: 700 !important;
      }
      table.dataTable tbody td { background-color: #FFFDF9 !important; border-bottom: 1px solid #EDE6D8 !important; }

      @media (max-width: 992px) {
        .rt-hero { grid-template-columns: 1fr; padding: 28px; }
        .vertical-jp { display: none; }
        .rt-kpi-strip { grid-template-columns: 1fr 1fr; margin: 16px 0; }
        .kpi-strip-item { border-right: none; }
        .rt-footer-inner { grid-template-columns: 1fr; }
      }
    "))
  ),
  
  # --- TOP NAVIGATION BAR ---
  tags$header(
    class = "rt-navbar",
    tags$div(
      class = "rt-brand",
      HTML(crest_logo_svg),
      tags$div(
        tags$div(class = "rt-brand-title", "RAKU-TABI"),
        tags$div(class = "rt-brand-sub", uiOutput("lbl_brand_sub", inline = TRUE))
      )
    ),
    uiOutput("top_nav_ui"),
    uiOutput("lang_switcher_ui")
  ),
  
  # --- KONTEN UTAMA ---
  tags$main(
    class = "rt-container",
    uiOutput("main_content_ui")
  ),
  
  # --- FOOTER ---
  uiOutput("footer_ui")
)

# ------------------------------------------------------------------------------
# 6. SERVER LOGIC
# ------------------------------------------------------------------------------
server <- function(input, output, session) {
  
  # --- A. STATE REAKTIF & NAVIGASI ---
  current_lang <- reactiveVal("id")
  active_tab   <- reactiveVal("exec")
  
  observeEvent(input$btn_id, { current_lang("id") })
  observeEvent(input$btn_en, { current_lang("en") })
  observeEvent(input$btn_ja, { current_lang("ja") })
  
  observeEvent(input$nav_btn_exec,    { active_tab("exec") })
  observeEvent(input$nav_btn_spatial, { active_tab("spatial") })
  observeEvent(input$nav_btn_policy,  { active_tab("policy") })
  observeEvent(input$nav_btn_models,  { active_tab("models") })
  observeEvent(input$nav_btn_biz,     { active_tab("biz") })
  observeEvent(input$nav_btn_repo,    { active_tab("repo") })
  
  observeEvent(input$hero_jump_policy,  { active_tab("policy") })
  observeEvent(input$hero_jump_spatial, { active_tab("spatial") })
  
  output$lbl_brand_sub <- renderUI({ tr("brand_sub", current_lang()) })
  
  output$lang_switcher_ui <- renderUI({
    l <- current_lang()
    tags$div(
      class = "flag-btn-wrap",
      actionButton(
        "btn_id",
        label = tagList(HTML(flag_id_svg), "ID"),
        title = "Bahasa Indonesia",
        class = paste("flag-only-btn", if (l == "id") "flag-only-active" else "")
      ),
      actionButton(
        "btn_en",
        label = tagList(HTML(flag_uk_svg), "EN"),
        title = "English",
        class = paste("flag-only-btn", if (l == "en") "flag-only-active" else "")
      ),
      actionButton(
        "btn_ja",
        label = tagList(HTML(flag_jp_svg), "日本語"),
        title = "日本語 (Japanese)",
        class = paste("flag-only-btn", if (l == "ja") "flag-only-active" else "")
      )
    )
  })
  
  output$top_nav_ui <- renderUI({
    l <- current_lang()
    tab <- active_tab()
    nav_items <- list(
      list(id = "nav_btn_exec",    key = "exec",    lbl = tr("nav_exec", l)),
      list(id = "nav_btn_spatial", key = "spatial", lbl = tr("nav_spatial", l)),
      list(id = "nav_btn_policy",  key = "policy",  lbl = tr("nav_policy", l)),
      list(id = "nav_btn_models",  key = "models",  lbl = tr("nav_models", l)),
      list(id = "nav_btn_biz",     key = "biz",     lbl = tr("nav_biz", l)),
      list(id = "nav_btn_repo",    key = "repo",    lbl = tr("nav_repo", l))
    )
    tags$nav(
      class = "rt-nav-links",
      lapply(nav_items, function(it) {
        cls <- paste("rt-nav-btn", if (tab == it$key) "rt-nav-active" else "")
        actionButton(it$id, label = it$lbl, class = cls)
      })
    )
  })
  
  output$footer_ui <- renderUI({
    l <- current_lang()
    f_title <- if (l == "ja") "RAKU-TABI（楽旅）" else "RAKU-TABI"
    f_sub   <- if (l == "ja") "持続可能観光・オーバーツーリズム研究ラボ" else if (l == "id") "LABORATORIUM PARIWISATA BERKELANJUTAN" else "SUSTAINABLE TOURISM & OVERTOURISM LAB"
    f_desc  <- if (l == "en") {
      "Peer-reviewed literature synthesis and spatial analytics platform for Japan tourism (Kyoto, Mt. Fuji, Tokyo) supporting sustainable destination governance."
    } else if (l == "ja") {
      "日本の観光地（京都・富士山・東京）における持続可能な観光ガバナンスを支援するための学術文献統合および空間データ分析プラットフォーム。"
    } else {
      "Platform sintesis literatur ilmiah dan analitik spasial pariwisata Jepang (Kyoto, Gunung Fuji, Tokyo) untuk mendukung tata kelola destinasi berkelanjutan."
    }
    f_h2 <- if (l == "en") "Core Corpus & Datasets" else if (l == "ja") "主要コーパス・データセット" else "Korpus & Dataset Utama"
    f_h3 <- if (l == "en") "Geographic Focus" else if (l == "ja") "対象研究エリア" else "Fokus Wilayah Studi"
    
    c2_items <- if (l == "ja") {
      list("• Hao et al. (2025) — 京都市内 10,636件のPOI",
           "• Boukamba (2026) — 観光政策・広報文書 64件",
           "• Zhu (2025) & Sakamoto (2025) — 住民意識調査")
    } else if (l == "id") {
      list("• Hao et al. (2025) — 10.636 Titik POI Kyoto",
           "• Boukamba (2026) — 64 Dokumen Tata Kelola",
           "• Zhu (2025) & Sakamoto (2025) — Sentimen Warga")
    } else {
      list("• Hao et al. (2025) — 10,636 Kyoto POIs",
           "• Boukamba (2026) — 64 Governance Artifacts",
           "• Zhu (2025) & Sakamoto (2025) — Resident Sentiment")
    }
    
    c3_items <- if (l == "ja") {
      list("• 東山・祇園・中京区回廊エリア",
           "• 伏見・左京区の分散受入エリア",
           "• 富士山保全・東京都市圏")
    } else if (l == "id") {
      list("• Koridor Higashiyama, Gion & Nakagyo",
           "• Zona Dispersal Fushimi & Sakyo",
           "• Konservasi Gunung Fuji & Metro Tokyo")
    } else {
      list("• Higashiyama, Gion & Nakagyo Corridors",
           "• Fushimi & Sakyo Dispersal Zones",
           "• Mt. Fuji Conservation & Tokyo Metro")
    }
    
    tags$footer(
      class = "rt-footer",
      tags$div(class = "footer-wave-deco", HTML(seigaiha_corner_svg)),
      tags$div(
        class = "rt-footer-inner",
        tags$div(
          tags$div(
            style = "display:flex; align-items:center; gap:12px; margin-bottom:12px;",
            HTML(crest_logo_svg),
            tags$div(
              tags$div(style = "font-family:'Cormorant Garamond',serif; font-size:20px; font-weight:700; letter-spacing:2px; color:#F8F4EC;", f_title),
              tags$div(style = "font-size:10px; letter-spacing:1.3px; color:#E2B857;", f_sub)
            )
          ),
          tags$p(style = "font-size:12.5px; line-height:1.6; color:#A8A29E; margin:0;", f_desc)
        ),
        tags$div(
          tags$div(style = "font-family:'Cormorant Garamond',serif; font-size:17px; font-weight:700; color:#F8F4EC; margin-bottom:8px;", f_h2),
          tags$div(style = "font-size:12px; color:#A8A29E; line-height:1.75;", c2_items[[1]], tags$br(), c2_items[[2]], tags$br(), c2_items[[3]])
        ),
        tags$div(
          tags$div(style = "font-family:'Cormorant Garamond',serif; font-size:17px; font-weight:700; color:#F8F4EC; margin-bottom:8px;", f_h3),
          tags$div(style = "font-size:12px; color:#A8A29E; line-height:1.75;", c3_items[[1]], tags$br(), c3_items[[2]], tags$br(), c3_items[[3]])
        )
      )
    )
  })
  
  # --- B. ROUTING KONTEN UTAMA ---
  output$main_content_ui <- renderUI({
    l <- current_lang()
    tab <- active_tab()
    
    if (tab == "exec") {
      tagList(
        uiOutput("exec_hero_ui"),
        uiOutput("exec_kpi_ui"),
        
        # Kartu Visualisasi Kepadatan Wisatawan di Jepang (Zona Padat vs Zona Alternatif)
        card(
          card_header(
            tags$div(
              style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:8px;",
              tags$span(tr("crowd_sec_title", l)),
              tags$span(style = "font-family:'Plus Jakarta Sans',sans-serif; font-size:10.5px; letter-spacing:1.5px; color:#C84B31; font-weight:700;", tr("crowd_sec_kicker", l))
            )
          ),
          card_body(
            tags$p(style = "font-size:13px; color:#57534E; margin-bottom:16px;", tr("crowd_sec_sub", l)),
            layout_columns(
              col_widths = c(6, 6),
              tags$div(
                class = "washi-tile",
                style = "border-color: rgba(200,75,49,0.4);",
                HTML(get_crowd_dense_svg(l)),
                tags$div(style = "font-family:'Cormorant Garamond',serif; font-weight:700; font-size:18px; color:#991B1B; margin:12px 0 6px 0;", tr("crowd_left_title", l)),
                tags$p(style = "font-size:12.5px; color:#57534E; margin:0; line-height:1.55;", tr("crowd_left_desc", l))
              ),
              tags$div(
                class = "washi-tile",
                style = "border-color: rgba(45,106,79,0.4);",
                HTML(get_crowd_calm_svg(l)),
                tags$div(style = "font-family:'Cormorant Garamond',serif; font-weight:700; font-size:18px; color:#166534; margin:12px 0 6px 0;", tr("crowd_right_title", l)),
                tags$p(style = "font-size:12.5px; color:#57534E; margin:0; line-height:1.55;", tr("crowd_right_desc", l))
              )
            )
          )
        ),
        
        layout_columns(
          col_widths = c(7, 5),
          card(
            card_header(
              tags$div(
                style = "display:flex; justify-content:space-between; align-items:center;",
                tags$span(tr("sec_impact", l)),
                tags$span(style = "font-family:'Plus Jakarta Sans',sans-serif; font-size:10.5px; letter-spacing:1.5px; color:#C84B31; font-weight:700;", tr("sec_impact_kicker", l))
              )
            ),
            card_body(
              tags$p(style = "font-size:13px; color:#57534E; margin-bottom:14px;", tr("sec_impact_sub", l)),
              uiOutput("impact_matrix_ui")
            )
          ),
          tags$div(
            class = "card-sumi",
            tags$div(
              class = "card-header",
              style = "display:flex; justify-content:space-between; align-items:center;",
              tags$span(tr("sec_donut", l)),
              tags$span(style = "font-family:'Plus Jakarta Sans',sans-serif; font-size:10.5px; letter-spacing:1.5px; color:#E2B857; font-weight:700;", tr("sec_donut_kicker", l))
            ),
            tags$div(
              style = "padding: 20px;",
              plotlyOutput("plot_thematic_donut", height = "320px"),
              tags$div(style = "font-size:12px; color:#A8A29E; text-align:center; margin-top:8px;", tr("donut_hint", l))
            )
          )
        ),
        tags$div(
          class = "wave-callout",
          tags$div(style = "position:absolute; right:0; bottom:-12px;", HTML(seigaiha_corner_svg)),
          icon("circle-info", style = "color:#C84B31; margin-right:8px;"), tr("method_note", l)
        )
      )
    } else if (tab == "spatial") {
      tagList(
        card(
          card_header(tagList(icon("sliders", style = "color:#C84B31; margin-right:8px;"), tr("poi_filter_hdr", l))),
          card_body(
            layout_columns(
              col_widths = c(5, 4, 3),
              sliderInput("poi_thresh", tr("poi_thresh_lbl", l), min = 0, max = 3000, value = 0, step = 250, sep = if (l == "id") "." else ",", width = "100%"),
              sliderInput("spatial_thresh", tr("spa_thresh_lbl", l), min = 0, max = 15, value = 0, step = 1, width = "100%"),
              radioButtons("poi_order", tr("poi_order_lbl", l), choices = setNames(c("desc", "alpha"), c(tr("order_desc", l), tr("order_alpha", l))), selected = "desc", inline = TRUE)
            )
          )
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header(tagList(icon("location-dot", style = "color:#C84B31; margin-right:8px;"), tr("poi_card_hdr", l))),
            card_body(
              plotlyOutput("plot_poi_lollipop", height = "350px"),
              tags$div(style = "font-size:11.5px; color:#78716C; margin-top:8px;", tr("poi_src_note", l))
            )
          ),
          card(
            card_header(tagList(icon("compass", style = "color:#2D6A4F; margin-right:8px;"), tr("spa_card_hdr", l))),
            card_body(
              plotlyOutput("plot_spatial_stack", height = "350px"),
              tags$div(style = "font-size:11.5px; color:#78716C; margin-top:8px;", tr("spa_src_note", l))
            )
          )
        ),
        card(
          card_header(tagList(icon("table", style = "color:#14181F; margin-right:8px;"), tr("poi_tbl_hdr", l))),
          card_body(DTOutput("dt_poi_table"))
        )
      )
    } else if (tab == "policy") {
      tagList(
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header(tagList(icon("bullhorn", style = "color:#C84B31; margin-right:8px;"), tr("msg_card_hdr", l))),
            card_body(plotlyOutput("plot_msg_orient", height = "290px"))
          ),
          card(
            card_header(tagList(icon("signs-post", style = "color:#1E3A5F; margin-right:8px;"), tr("art_card_hdr", l))),
            card_body(plotlyOutput("plot_artifact_dist", height = "290px"))
          )
        ),
        card(
          card_header(
            tags$div(
              style = "display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:10px;",
              tags$span(icon("layer-group", style = "color:#2D6A4F; margin-right:8px;"), tr("cross_card_hdr", l)),
              radioButtons("cross_mode", NULL, choices = setNames(c("stack", "group"), c(tr("mode_stack", l), tr("mode_group", l))), selected = "stack", inline = TRUE)
            )
          ),
          card_body(plotlyOutput("plot_cross_matrix", height = "320px"))
        ),
        card(
          card_header(tagList(icon("wand-magic-sparkles", style = "color:#C84B31; margin-right:8px;"), tr("sim_card_hdr", l))),
          card_body(
            layout_columns(
              col_widths = c(7, 5),
              sliderInput("sim_target", tr("sim_slider_lbl", l), min = 0, max = 40, value = 15, step = 5, post = "%", width = "100%"),
              uiOutput("sim_badge_ui")
            ),
            tags$hr(style = "border-color:#E2D9C8;"),
            uiOutput("sim_cards_ui"),
            plotlyOutput("plot_sim_compare", height = "310px")
          )
        )
      )
    } else if (tab == "models") {
      tagList(
        card(
          card_header(tagList(icon("flask", style = "color:#C84B31; margin-right:8px;"), tr("reg_card_hdr", l))),
          card_body(
            tags$p(style = "font-size:13.5px; color:#57534E; margin-bottom:14px;", tr("reg_intro", l)),
            radioButtons(
              "model_type", tr("reg_radio_lbl", l),
              choices = setNames(c("poisson", "linear"), c(tr("reg_m1_lbl", l), tr("reg_m2_lbl", l))),
              selected = "poisson", inline = TRUE
            ),
            uiOutput("model_equation_ui")
          )
        ),
        layout_columns(
          col_widths = c(8, 4),
          card(
            card_header(tagList(icon("code-branch", style = "color:#1E3A5F; margin-right:8px;"), tr("reg_coef_hdr", l))),
            card_body(plotlyOutput("plot_reg_coef", height = "330px"))
          ),
          card(
            card_header(tagList(icon("square-poll-vertical", style = "color:#2D6A4F; margin-right:8px;"), tr("reg_fit_hdr", l))),
            card_body(uiOutput("reg_metrics_ui"))
          )
        ),
        layout_columns(
          col_widths = c(6, 6),
          card(
            card_header(tagList(icon("circle-nodes", style = "color:#C84B31; margin-right:8px;"), tr("reg_diag_hdr", l))),
            card_body(plotlyOutput("plot_reg_fit", height = "300px"))
          ),
          card(
            card_header(tagList(icon("table-cells", style = "color:#C59B27; margin-right:8px;"), tr("reg_heat_hdr", l))),
            card_body(plotlyOutput("plot_reg_heat", height = "300px"))
          )
        ),
        card(
          card_header(tagList(icon("table", style = "color:#14181F; margin-right:8px;"), tr("reg_tbl_hdr", l))),
          card_body(
            DTOutput("dt_reg_summary"),
            tags$div(
              class = "wave-callout",
              style = "margin-top:16px; border-left-color:#2D6A4F;",
              icon("circle-info", style = "color:#2D6A4F; margin-right:6px;"), tr("reg_note", l)
            )
          )
        )
      )
    } else if (tab == "biz") {
      tagList(
        tags$div(
          class = "rt-hero",
          style = "margin-bottom:24px; grid-template-columns: 36px 1.35fr 0.65fr;",
          tags$div(class = "vertical-jp", HTML("持続可能な観光<span>創</span>")),
          tags$div(
            class = "enso-wrap",
            tags$div(class = "enso-circle", style = "left: 140px;"),
            tags$div(class = "rt-kicker", tr("biz_hero_kicker", l)),
            tags$h1(class = "rt-h1", style = "font-size:36px;", tr("biz_hero_title", l)),
            tags$p(class = "rt-hero-p", tr("biz_hero_desc", l))
          ),
          tags$div(style = "max-height:220px;", HTML(get_hero_art_svg(l)))
        ),
        layout_columns(
          col_widths = c(7, 5),
          card(
            card_header(tagList(icon("lightbulb", style = "color:#C59B27; margin-right:8px;"), tr("biz_cards_hdr", l))),
            card_body(uiOutput("biz_cards_ui"))
          ),
          card(
            card_header(tagList(icon("bullseye", style = "color:#C84B31; margin-right:8px;"), tr("biz_matrix_hdr", l))),
            card_body(plotlyOutput("plot_biz_matrix", height = "460px"))
          )
        ),
        card(
          card_header(tagList(icon("table", style = "color:#14181F; margin-right:8px;"), tr("biz_tbl_hdr", l))),
          card_body(
            DTOutput("dt_biz_table"),
            tags$div(
              class = "wave-callout",
              style = "margin-top:16px; border-left-color:#1E3A5F;",
              icon("rocket", style = "color:#1E3A5F; margin-right:6px;"), tr("biz_note", l)
            )
          )
        )
      )
    } else {
      raw_sheets <- excel_sheets(dataset_path)
      sheet_choices <- setNames(raw_sheets, tr_sheet_names(raw_sheets, l))
      navset_card_tab(
        nav_panel(
          title = tr("repo_tab1", l),
          icon = icon("graduation-cap"),
          tags$div(
            style = "padding-top:14px;",
            sliderInput("yr_filter", tr("yr_slider_lbl", l), min = min_yr, max = max_yr, value = c(min_yr, max_yr), step = 1, sep = "", width = "450px"),
            DTOutput("dt_articles")
          )
        ),
        nav_panel(
          title = tr("repo_tab2", l),
          icon = icon("chart-simple"),
          tags$div(style = "padding-top:14px;", DTOutput("dt_facts"))
        ),
        nav_panel(
          title = tr("repo_tab3", l),
          icon = icon("database"),
          tags$div(
            style = "padding-top:14px;",
            selectInput("sheet_pick", tr("sheet_pick_lbl", l), choices = sheet_choices, selected = "Thematic_Synthesis", width = "420px"),
            DTOutput("dt_explorer")
          )
        ),
        nav_panel(
          title = tr("repo_tab4", l),
          icon = icon("shield-halved"),
          tags$div(style = "padding-top:14px;", uiOutput("limits_cards_ui"))
        )
      )
    }
  })
  
  # --- C. TAB 1: EXECUTIVE OVERVIEW ---
  output$exec_hero_ui <- renderUI({
    l <- current_lang()
    tags$div(
      class = "rt-hero",
      tags$div(class = "vertical-jp", HTML("心地よい日本の<span>旅</span>")),
      tags$div(
        class = "enso-wrap",
        tags$div(class = "enso-circle"),
        tags$div(class = "rt-kicker", tr("hero_kicker", l)),
        tags$h1(class = "rt-h1", tr("hero_title", l)),
        tags$p(class = "rt-hero-p", tr("hero_desc", l)),
        tags$div(
          class = "hero-cta-row",
          actionButton("hero_jump_policy", tr("hero_btn1", l), class = "btn-vermilion"),
          actionButton("hero_jump_spatial", tr("hero_btn2", l), class = "btn-ghost-cream")
        )
      ),
      tags$div(style = "max-height:275px;", HTML(get_hero_art_svg(l)))
    )
  })
  
  output$exec_kpi_ui <- renderUI({
    l <- current_lang()
    num_fmt <- if (l == "id") "." else ","
    study_unit <- if (l == "en") "Studies" else if (l == "ja") "件の論文" else "Studi"
    dens_val <- if (l == "id") "60.025 / km²" else if (l == "ja") "60,025人 / km²" else "60,025 / km²"
    tags$div(
      class = "rt-kpi-strip",
      tags$div(
        class = "kpi-strip-item",
        tags$div(class = "kpi-jp-icon", icon("torii-gate")),
        tags$div(
          tags$div(class = "kpi-strip-val", format(total_pois, big.mark = num_fmt)),
          tags$div(class = "kpi-strip-lbl", tr("kpi1_lbl", l)),
          tags$div(class = "kpi-strip-sub", tr("kpi1_sub", l))
        )
      ),
      tags$div(
        class = "kpi-strip-item",
        tags$div(class = "kpi-jp-icon", icon("book-open")),
        tags$div(
          tags$div(class = "kpi-strip-val", paste(total_articles, study_unit)),
          tags$div(class = "kpi-strip-lbl", tr("kpi2_lbl", l)),
          tags$div(class = "kpi-strip-sub", tr("kpi2_sub", l))
        )
      ),
      tags$div(
        class = "kpi-strip-item",
        tags$div(class = "kpi-jp-icon", icon("compass")),
        tags$div(
          tags$div(class = "kpi-strip-val", paste0(pct_dispersal, "%")),
          tags$div(class = "kpi-strip-lbl", tr("kpi3_lbl", l)),
          tags$div(class = "kpi-strip-sub", tr("kpi3_sub", l))
        )
      ),
      tags$div(
        class = "kpi-strip-item",
        tags$div(class = "kpi-jp-icon", icon("mountain-sun")),
        tags$div(
          tags$div(class = "kpi-strip-val", dens_val),
          tags$div(class = "kpi-strip-lbl", tr("kpi4_lbl", l)),
          tags$div(class = "kpi-strip-sub", tr("kpi4_sub", l))
        )
      )
    )
  })
  
  output$impact_matrix_ui <- renderUI({
    l <- current_lang()
    items <- if (l == "id") {
      list(
        list(kanji = "壱", title = "Kenyamanan & Kepuasan Wisatawan",
             desc = "Kepadatan ekstrem menurunkan kualitas pengalaman, keaslian budaya, citra destinasi, dan niat berkunjung kembali (10 studi)."),
        list(kanji = "弐", title = "Tekanan Ruang Hidup Warga Lokal",
             desc = "Kepadatan bus kota, kebisingan koper di gang sempit, inflasi sewa hunian, dan komodifikasi budaya memicu stres penduduk (9 studi)."),
        list(kanji = "参", title = "Sentimen Warga & Etika Wisata",
             desc = "Kepuasan warga Kyoto menurun konsisten sejak 2012 akibat pelanggaran privasi dan etika wisata yang dipicu konten viral media sosial."),
        list(kanji = "四", title = "Hotspot Kritis & Daya Dukung",
             desc = "Penumpukan wisatawan terpusat pada koridor Nakagyo–Higashiyama–Gion serta jalur pendakian Gunung Fuji melampaui kapasitas fisik.")
      )
    } else if (l == "ja") {
      list(
        list(kanji = "壱", title = "観光客の快適性と満足度",
             desc = "過度な混雑感は体験の質・文化の本物らしさ・観光地イメージおよび再訪意欲を大きく低下させます（10件の研究）。"),
        list(kanji = "弐", title = "地域住民の生活空間への圧力",
             desc = "市バスの混雑、住宅路地でのスーツケース騒音、家賃上昇、文化の商業化が住民のストレス要因となっています（9件の研究）。"),
        list(kanji = "参", title = "住民意識と観光マナー問題",
             desc = "SNSの拡散に伴うプライバシー侵害やマナー違反により、2012年以降京都市民の観光満足度は低下傾向にあります。"),
        list(kanji = "四", title = "過密ホットスポットと環境収容力",
             desc = "中京区・東山・祇園の回廊や富士山の登山ルートに訪問者が集中し、物理的・環境的収容力を超過しています。")
      )
    } else {
      list(
        list(kanji = "壱", title = "Tourist Comfort & Satisfaction",
             desc = "Extreme perceived crowding degrades experience quality, cultural authenticity, destination image, and revisit intention (10 studies)."),
        list(kanji = "弐", title = "Local Resident Living Pressures",
             desc = "Overcrowded city buses, suitcase noise in residential alleys, housing inflation, and cultural commodification strain residents (9 studies)."),
        list(kanji = "参", title = "Resident Sentiment & Etiquette",
             desc = "Kyoto resident satisfaction has steadily declined since 2012, exacerbated by viral social media-driven etiquette breaches."),
        list(kanji = "四", title = "Critical Hotspots & Capacity",
             desc = "Severe congestion concentrates in Nakagyo-Higashiyama-Gion and Mt. Fuji climbing routes, exceeding environmental carrying capacity.")
      )
    }
    tags$div(
      style = "display:grid; grid-template-columns:1fr 1fr; gap:14px;",
      lapply(items, function(it) {
        tags$div(
          class = "washi-tile",
          tags$div(style = "font-family:'Cormorant Garamond',serif; font-weight:700; font-size:17px; color:#14181F; margin-bottom:6px; display:flex; align-items:center;",
                   tags$span(class = "hanko-stamp", it$kanji), it$title),
          tags$p(style = "font-size:12.5px; color:#57534E; margin:0; line-height:1.55;", it$desc)
        )
      })
    )
  })
  
  output$plot_thematic_donut <- renderPlotly({
    l <- current_lang()
    lbl_art <- if (l == "en") "Studies" else if (l == "ja") "件の研究" else "Studi"
    df_donut <- thematic_synthesis %>%
      mutate(dim_label = tr_thematic(research_dimension, l))
    
    plot_ly(
      df_donut,
      labels = ~dim_label,
      values = ~article_count,
      type = "pie",
      hole = 0.64,
      textinfo = "percent",
      textfont = list(color = "#F8F4EC"),
      hoverinfo = "text",
      text = ~paste0("<b>", dim_label, "</b><br>", lbl_art, ": ", article_count, "<br>IDs: ", article_ids),
      marker = list(
        colors = c(pal$vermilion, "#3B82F6", "#10B981", pal$gold, "#94A3B8"),
        line = list(color = "#14181F", width = 2.5)
      )
    ) %>%
      layout(
        showlegend = TRUE,
        legend = list(orientation = "h", x = 0, y = -0.15, font = list(size = 10.5, color = "#D6CFC2")),
        annotations = list(list(text = paste0("<b>", total_articles, "</b><br>", lbl_art), x = 0.5, y = 0.5, font = list(size = 15, color = "#F8F4EC"), showarrow = FALSE)),
        margin = list(l = 10, r = 10, t = 10, b = 10),
        paper_bgcolor = "transparent"
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  # --- D. TAB 2: SPATIAL & POI ---
  poi_filtered <- reactive({
    l <- current_lang()
    thresh <- if (is.null(input$poi_thresh)) 0 else input$poi_thresh
    ord    <- if (is.null(input$poi_order)) "desc" else input$poi_order
    df <- poi_data %>%
      mutate(
        cat_disp = tr_poi_cat(poi_category, l),
        ex_disp  = tr_poi_examples(poi_category, poi_examples, l)
      ) %>%
      filter(quantity >= thresh)
    if (ord == "desc") df %>% arrange(quantity) else df %>% arrange(desc(cat_disp))
  })
  
  output$plot_poi_lollipop <- renderPlotly({
    df <- poi_filtered()
    l <- current_lang()
    if (nrow(df) == 0) return(plot_ly() %>% layout(title = if (l == "en") "No data" else if (l == "ja") "該当データなし" else "Tidak ada data"))
    df$pct <- round(df$quantity / total_pois * 100, 1)
    num_fmt <- if (l == "id") "." else ","
    lbl_c <- if (l == "en") "Count" else if (l == "ja") "施設数" else "Jumlah"
    plot_ly(df) %>%
      add_segments(x = 0, xend = ~quantity, y = ~cat_disp, yend = ~cat_disp,
                   line = list(color = "#D6CBB8", width = 3), showlegend = FALSE) %>%
      add_markers(x = ~quantity, y = ~cat_disp,
                  marker = list(color = pal$vermilion, size = 14, line = list(color = "#14181F", width = 1.5)),
                  hoverinfo = "text",
                  text = ~paste0("<b>", cat_disp, "</b><br>", lbl_c, ": ", format(quantity, big.mark = num_fmt), " (", pct, "%)"),
                  showlegend = FALSE) %>%
      layout(
        xaxis = list(title = tr("poi_axis_x", l), gridcolor = "#EDE6D8"),
        yaxis = list(title = "", automargin = TRUE),
        margin = list(l = 10, r = 25, t = 15, b = 45),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  output$plot_spatial_stack <- renderPlotly({
    sthresh <- if (is.null(input$spatial_thresh)) 0 else input$spatial_thresh
    l <- current_lang()
    df <- spatial_data %>%
      filter(total >= sthresh) %>%
      mutate(zone_disp = tr_spatial(spatial_scope, l))
    if (nrow(df) == 0) return(plot_ly() %>% layout(title = if (l == "en") "No data" else if (l == "ja") "該当データなし" else "Tidak ada data"))
    lbl_doc <- if (l == "en") "docs" else if (l == "ja") "件" else "dokumen"
    df_long <- df %>%
      pivot_longer(cols = c(dispersal_behavioral_guidance, restriction, invitational_place_guidance),
                   names_to = "type", values_to = "val") %>%
      mutate(label = case_when(
        type == "dispersal_behavioral_guidance" ~ if (l == "en") "Dispersal & Behavior" else if (l == "ja") "分散誘導・マナー" else "Penyebaran & Etika",
        type == "restriction" ~ if (l == "en") "Restriction" else if (l == "ja") "規制・制限" else "Pembatasan",
        TRUE ~ if (l == "en") "Invitational" else if (l == "ja") "代替エリア誘客" else "Undangan Lokasi"
      ))
    plot_ly(df_long, x = ~val, y = ~reorder(zone_disp, val), color = ~label,
            colors = c(pal$matcha, pal$gold, pal$vermilion), type = "bar", orientation = "h",
            hoverinfo = "text", text = ~paste0("<b>", zone_disp, "</b><br>", label, ": ", val, " ", lbl_doc)) %>%
      layout(
        barmode = "stack",
        xaxis = list(title = tr("spa_axis_x", l), gridcolor = "#EDE6D8"),
        yaxis = list(title = "", automargin = TRUE),
        legend = list(orientation = "h", x = 0, y = 1.15),
        margin = list(l = 10, r = 20, t = 35, b = 45),
        paper_bgcolor = "transparent", plot_bgcolor = "transparent"
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  output$dt_poi_table <- renderDT({
    l <- current_lang()
    df <- poi_filtered() %>%
      arrange(desc(quantity)) %>%
      mutate(Share = paste0(round(quantity / total_pois * 100, 1), "%")) %>%
      select(cat_disp, quantity, Share, ex_disp, source)
    colnames(df) <- c(tr("col_cat", l), tr("col_qty", l), tr("col_share", l), tr("col_ex", l), tr("col_src", l))
    datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 10, language = dt_lang_opt(l)))
  })
  
  # --- E. TAB 3: GOVERNANCE & SIMULATOR ---
  output$plot_msg_orient <- renderPlotly({
    l <- current_lang()
    lbl_doc <- if (l == "en") "docs" else if (l == "ja") "件" else "dokumen"
    df <- message_data %>% mutate(msg_disp = tr_msg_orient(message_orientation, l))
    plot_ly(df, x = ~count, y = ~reorder(msg_disp, count), type = "bar", orientation = "h",
            marker = list(color = c(pal$gold, pal$vermilion, pal$matcha)),
            hoverinfo = "text", text = ~paste0("<b>", msg_disp, "</b><br>", count, " ", lbl_doc, " (", percent, "%)")) %>%
      layout(xaxis = list(title = if (l == "en") "Documents" else if (l == "ja") "文書数" else "Dokumen", gridcolor = "#EDE6D8"),
             yaxis = list(title = "", automargin = TRUE),
             margin = list(l = 10, r = 20, t = 10, b = 40), paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
      config(displayModeBar = FALSE)
  })
  
  output$plot_artifact_dist <- renderPlotly({
    l <- current_lang()
    lbl_ch <- if (l == "en") "channels" else if (l == "ja") "件" else "saluran"
    df <- artifact_data %>% mutate(art_disp = tr_artifact(artifact_type, l))
    plot_ly(df, x = ~count, y = ~reorder(art_disp, count), type = "bar", orientation = "h",
            marker = list(color = pal$indigo),
            hoverinfo = "text", text = ~paste0("<b>", art_disp, "</b><br>", count, " ", lbl_ch, " (", percent, "%)")) %>%
      layout(xaxis = list(title = if (l == "en") "Media Channels" else if (l == "ja") "媒体数" else "Saluran Media", gridcolor = "#EDE6D8"),
             yaxis = list(title = "", automargin = TRUE),
             margin = list(l = 10, r = 20, t = 10, b = 40), paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
      config(displayModeBar = FALSE)
  })
  
  output$plot_cross_matrix <- renderPlotly({
    l <- current_lang()
    bmode <- if (is.null(input$cross_mode)) "stack" else input$cross_mode
    df <- message_artifact %>%
      mutate(art_disp = tr_artifact(artifact_type, l), msg_disp = tr_msg_orient(message_orientation, l))
    plot_ly(df, x = ~art_disp, y = ~count, color = ~msg_disp,
            colors = c(pal$matcha, pal$gold, pal$vermilion), type = "bar",
            hoverinfo = "text", text = ~paste0("<b>", art_disp, "</b><br>", msg_disp, ": ", count)) %>%
      layout(barmode = bmode, xaxis = list(title = ""), yaxis = list(title = if (l == "en") "Artifact Count" else if (l == "ja") "媒体件数" else "Jumlah Artefak", gridcolor = "#EDE6D8"),
             legend = list(orientation = "h", x = 0.05, y = 1.15), margin = list(l = 45, r = 20, t = 35, b = 40),
             paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
      config(displayModeBar = FALSE)
  })
  
  sim_calc <- reactive({
    d <- if (is.null(input$sim_target)) 15 else input$sim_target
    east_b <- 55; cen_b <- 25; alt_b <- 20
    east_s <- round(east_b * (1 - d / 100), 1)
    cen_s  <- round(cen_b * (1 - d / 100), 1)
    alt_s  <- round(alt_b + (east_b - east_s) + (cen_b - cen_s), 1)
    list(d = d, east_b = east_b, cen_b = cen_b, alt_b = alt_b, east_s = east_s, cen_s = cen_s, alt_s = alt_s)
  })
  
  output$sim_badge_ui <- renderUI({
    l <- current_lang()
    d <- if (is.null(input$sim_target)) 15 else input$sim_target
    txt <- if (d == 0) tr("sim_s0", l) else if (d <= 15) tr("sim_s1", l) else tr("sim_s2", l)
    col <- if (d == 0) "#C84B31" else if (d <= 15) "#1E3A5F" else "#2D6A4F"
    tags$div(
      style = paste0("background:#F8F4EC; border-left:4px solid ", col, "; padding:12px 16px; border-radius:10px; margin-top:18px; border:1px solid #E2D9C8; border-left-width:4px;"),
      tags$div(style = "font-size:11px; font-weight:700; color:#78716C; text-transform:uppercase;", tr("sim_int_lbl", l)),
      tags$div(style = paste0("font-size:14px; font-weight:700; color:", col, ";"), txt)
    )
  })
  
  output$sim_cards_ui <- renderUI({
    l <- current_lang()
    s <- sim_calc()
    base_txt <- tr("sim_base_lbl", l)
    layout_columns(
      col_widths = c(4, 4, 4),
      tags$div(class = "stat-pill-box", tags$div(class = "stat-pill-lbl", tr("sim_z1", l)),
               tags$div(class = "stat-pill-val", style = "color:#C84B31;", paste0(s$east_s, "%")),
               tags$div(style = "font-size:12px; color:#78716C;", paste(base_txt, paste0(s$east_b, "%")))),
      tags$div(class = "stat-pill-box", tags$div(class = "stat-pill-lbl", tr("sim_z2", l)),
               tags$div(class = "stat-pill-val", style = "color:#1E3A5F;", paste0(s$cen_s, "%")),
               tags$div(style = "font-size:12px; color:#78716C;", paste(base_txt, paste0(s$cen_b, "%")))),
      tags$div(class = "stat-pill-box", tags$div(class = "stat-pill-lbl", tr("sim_z3", l)),
               tags$div(class = "stat-pill-val", style = "color:#2D6A4F;", paste0(s$alt_s, "%")),
               tags$div(style = "font-size:12px; color:#78716C;", paste(base_txt, paste0(s$alt_b, "%"))))
    )
  })
  
  output$plot_sim_compare <- renderPlotly({
    l <- current_lang()
    s <- sim_calc()
    zones <- c(tr("sim_z1", l), tr("sim_z2", l), tr("sim_z3", l))
    scens <- c(tr("sim_scen_base", l), tr("sim_scen_proj", l))
    df <- data.frame(
      Zona = factor(rep(zones, 2), levels = zones),
      Skenario = factor(c(rep(scens[1], 3), rep(scens[2], 3)), levels = scens),
      Beban = c(s$east_b, s$cen_b, s$alt_b, s$east_s, s$cen_s, s$alt_s)
    )
    plot_ly(df, x = ~Zona, y = ~Beban, color = ~Skenario, colors = c(pal$sumi, pal$vermilion), type = "bar",
            hoverinfo = "text", text = ~paste0("<b>", Zona, "</b><br>", Skenario, ": ", Beban, "%")) %>%
      layout(barmode = "group", xaxis = list(title = ""), yaxis = list(title = tr("sim_axis_y", l), range = c(0, 70), gridcolor = "#EDE6D8"),
             legend = list(orientation = "h", x = 0.1, y = 1.15), margin = list(l = 50, r = 20, t = 30, b = 40),
             paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
      config(displayModeBar = FALSE)
  })
  
  # --- F. TAB 4: REGRESSION MODELING ---
  output$model_equation_ui <- renderUI({
    l <- current_lang()
    mtype <- if (is.null(input$model_type)) "poisson" else input$model_type
    eq <- if (mtype == "poisson") {
      if (l == "en") "Poisson GLM: log(E[Count]) = β₀ + β₁·Media_Channel + β₂·Message_Orientation"
      else if (l == "ja") "ポアソンGLM: log(E[文書数]) = β₀ + β₁·媒体チャネル + β₂·メッセージ方向性"
      else "GLM Poisson: log(E[Jumlah]) = β₀ + β₁·Saluran_Media + β₂·Orientasi_Pesan"
    } else {
      if (l == "en") "Linear OLS: Total_Docs = β₀ + β₁·Dispersal + β₂·Restriction + β₃·Invitational"
      else if (l == "ja") "線形OLS回帰: 総文書数 = β₀ + β₁·分散誘導 + β₂·規制制限 + β₃·代替エリア誘客"
      else "Regresi Linear OLS: Total_Dokumen = β₀ + β₁·Penyebaran + β₂·Pembatasan + β₃·Undangan"
    }
    tags$div(class = "eq-banner", eq)
  })
  
  fit_model <- reactive({
    mtype <- if (is.null(input$model_type)) "poisson" else input$model_type
    if (mtype == "poisson") {
      glm(count ~ artifact_type + message_orientation, data = message_artifact, family = poisson(link = "log"))
    } else {
      sp <- spatial_data %>% filter(total > 0)
      lm(total ~ dispersal_behavioral_guidance + restriction + invitational_place_guidance, data = sp)
    }
  })
  
  output$plot_reg_coef <- renderPlotly({
    l <- current_lang()
    m <- fit_model()
    cf <- as.data.frame(summary(m)$coefficients)
    cf$term <- tr_reg_term(rownames(cf), l)
    names(cf)[1:2] <- c("est", "se")
    cf$col <- ifelse(cf$est >= 0, pal$matcha, pal$vermilion)
    lbl_est <- if (l == "en") "Estimate" else if (l == "ja") "推定値" else "Estimasi"
    plot_ly(cf, x = ~est, y = ~reorder(term, est), type = "bar", orientation = "h",
            marker = list(color = ~col),
            hoverinfo = "text", text = ~paste0("<b>", term, "</b><br>", lbl_est, ": ", round(est, 4), " (±", round(1.96 * se, 4), ")"),
            error_x = list(array = 1.96 * cf$se, color = "#14181F", thickness = 2)) %>%
      layout(xaxis = list(title = tr("reg_axis_coef", l), gridcolor = "#EDE6D8"),
             yaxis = list(title = "", automargin = TRUE),
             margin = list(l = 10, r = 20, t = 15, b = 45), paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
      config(displayModeBar = FALSE)
  })
  
  output$reg_metrics_ui <- renderUI({
    l <- current_lang()
    mtype <- if (is.null(input$model_type)) "poisson" else input$model_type
    m <- fit_model(); s <- summary(m)
    if (mtype == "poisson") {
      cards <- list(
        list(v = round(1 - s$deviance / s$null.deviance, 3), l = if (l == "en") "McFadden Pseudo R²" else if (l == "ja") "疑似決定係数 R²" else "Pseudo R² McFadden"),
        list(v = round(AIC(m), 2), l = if (l == "en") "AIC Score" else if (l == "ja") "AIC 情報量規準" else "Skor AIC"),
        list(v = round(s$null.deviance, 2), l = if (l == "en") "Null Deviance" else if (l == "ja") "ヌル逸脱度" else "Devians Nol"),
        list(v = round(s$deviance, 2), l = if (l == "en") "Residual Deviance" else if (l == "ja") "残差逸脱度" else "Devians Residual")
      )
    } else {
      cards <- list(
        list(v = round(s$r.squared, 3), l = if (l == "en") "R-Squared" else if (l == "ja") "決定係数 (R²)" else "Koefisien Determinasi (R²)"),
        list(v = round(s$adj.r.squared, 3), l = if (l == "en") "Adjusted R²" else if (l == "ja") "自由度調整済 R²" else "R² Disesuaikan"),
        list(v = round(s$fstatistic[1], 2), l = if (l == "en") "F-Statistic" else if (l == "ja") "F統計量" else "Statistik-F"),
        list(v = round(AIC(m), 2), l = if (l == "en") "AIC Score" else if (l == "ja") "AIC 情報量規準" else "Skor AIC")
      )
    }
    tags$div(
      style = "display:grid; grid-template-columns:1fr 1fr; gap:12px;",
      lapply(cards, function(c) tags$div(class = "stat-pill-box", tags$div(class = "stat-pill-val", c$v), tags$div(class = "stat-pill-lbl", c$l)))
    )
  })
  
  output$plot_reg_fit <- renderPlotly({
    l <- current_lang()
    m <- fit_model()
    act <- m$model[[1]]; fit <- fitted(m); rng <- range(c(act, fit))
    lbl_a <- if (l == "en") "Actual" else if (l == "ja") "実測値" else "Aktual"
    lbl_p <- if (l == "en") "Predicted" else if (l == "ja") "予測値" else "Prediksi"
    plot_ly(data.frame(act = act, fit = fit)) %>%
      add_markers(x = ~act, y = ~fit, marker = list(color = pal$indigo, size = 10),
                  hoverinfo = "text", text = ~paste0(lbl_a, ": ", round(act, 2), "<br>", lbl_p, ": ", round(fit, 2))) %>%
      add_lines(x = rng, y = rng, line = list(color = pal$vermilion, dash = "dot"), showlegend = FALSE) %>%
      layout(xaxis = list(title = tr("reg_axis_act", l), gridcolor = "#EDE6D8"), yaxis = list(title = tr("reg_axis_pred", l), gridcolor = "#EDE6D8"),
             margin = list(l = 50, r = 15, t = 15, b = 45), paper_bgcolor = "transparent", plot_bgcolor = "transparent") %>%
      config(displayModeBar = FALSE)
  })
  
  output$plot_reg_heat <- renderPlotly({
    l <- current_lang()
    hm <- message_artifact %>%
      mutate(art_disp = tr_artifact(artifact_type, l), msg_disp = tr_msg_orient(message_orientation, l)) %>%
      select(art_disp, msg_disp, count) %>%
      pivot_wider(names_from = msg_disp, values_from = count, values_fill = 0)
    z <- as.matrix(hm[, -1])
    lbl_cnt <- if (l == "en") "Count" else if (l == "ja") "文書件数" else "Jumlah"
    plot_ly(
      x = colnames(z), y = hm$art_disp, z = z, type = "heatmap",
      colorscale = list(c(0, "#F8F4EC"), c(0.45, "#E2B857"), c(1, "#C84B31")),
      hovertemplate = paste0("%{y}<br>%{x}<br>", lbl_cnt, ": %{z}<extra></extra>")
    ) %>%
      layout(xaxis = list(title = ""), yaxis = list(title = "", automargin = TRUE),
             margin = list(l = 10, r = 10, t = 15, b = 30), paper_bgcolor = "transparent") %>%
      config(displayModeBar = FALSE)
  })
  
  output$dt_reg_summary <- renderDT({
    l <- current_lang()
    m <- fit_model()
    cf <- as.data.frame(summary(m)$coefficients)
    cf$Parameter <- tr_reg_term(rownames(cf), l)
    names(cf)[1:4] <- c("Estimate", "Std_Error", "Stat_Value", "P_Value")
    cf <- cf %>%
      mutate(
        Estimate   = round(Estimate, 4),
        Std_Error  = round(Std_Error, 4),
        Stat_Value = round(Stat_Value, 3),
        P_Value    = signif(P_Value, 3),
        Signif     = case_when(
          P_Value < 0.001 ~ "*** (p < 0.001)",
          P_Value < 0.01  ~ "** (p < 0.01)",
          P_Value < 0.05  ~ "* (p < 0.05)",
          P_Value < 0.1   ~ ". (p < 0.1)",
          TRUE ~ if (l == "en") "ns (Not Sig.)" else if (l == "ja") "ns (有意差なし)" else "ts (Tidak Sig.)"
        )
      ) %>%
      select(Parameter, Estimate, Std_Error, Stat_Value, P_Value, Signif)
    colnames(cf) <- if (l == "en") {
      c("Parameter", "Estimate", "Std. Error", "z / t-Value", "p-Value", "Significance")
    } else if (l == "ja") {
      c("パラメータ", "推定値", "標準誤差 (SE)", "z / t値", "p値", "有意性")
    } else {
      c("Parameter", "Estimasi", "Galat Baku (SE)", "Nilai z / t", "Nilai-p", "Signifikansi")
    }
    datatable(cf, rownames = FALSE, options = list(dom = "t", pageLength = 15, language = dt_lang_opt(l)))
  })
  
  # --- G. TAB 5: BUSINESS OPPORTUNITIES ---
  output$biz_cards_ui <- renderUI({
    l <- current_lang()
    items <- if (l == "id") {
      list(
        list(
          kanji = "壱", badge = "B2C • INSENTIF RUTE", col = "#C84B31", bg = "#FDF2EE", img = get_biz_img_1(l),
          title = "Aplikasi Smart Dispersal & Voucher Rute Alternatif",
          desc = "Memanfaatkan minimnya kanal aplikasi mobile dalam tata kelola Kyoto dengan memberi notifikasi kepadatan real-time dan diskon merchant di zona alternatif (Fushimi/Sakyo)."
        ),
        list(
          kanji = "弐", badge = "B2C / B2B • LOGISTIK", col = "#1E3A5F", bg = "#EEF2FF", img = get_biz_img_2(l),
          title = "Layanan Pengiriman Koper Pintar (Baggage-Free Travel)",
          desc = "Mengatasi penuhnya bus kota dan kebisingan koper di gang pemukiman melalui layanan antar koper same-day terintegrasi dari stasiun utama langsung ke hotel."
        ),
        list(
          kanji = "参", badge = "B2G • SMART CITY", col = "#2D6A4F", bg = "#ECFDF5", img = get_biz_img_3(l),
          title = "Sistem Digital Smart Signage Multibahasa",
          desc = "Mengembangkan papan penunjuk digital bertenaga surya yang menampilkan antrean real-time dan panduan etika wisata dinamis bagi pemerintah kota serta pengelola kuil."
        ),
        list(
          kanji = "四", badge = "B2B • EKONOMI LOKAL", col = "#A16207", bg = "#FEFCE8", img = get_biz_img_4(l),
          title = "Platform Kurasi Micro-Tourism & UMKM Pinggiran",
          desc = "Mendistribusikan konsentrasi 10.636 POI pusat kota dengan mengkurasi paket kuliner lokal dan lokakarya budaya di kawasan pinggiran dan utara Kyoto."
        )
      )
    } else if (l == "ja") {
      list(
        list(
          kanji = "壱", badge = "B2C • ルート誘導クーポン", col = "#C84B31", bg = "#FDF2EE", img = get_biz_img_1(l),
          title = "スマート分散アプリ＆代替エリア割引クーポン",
          desc = "京都の観光ガバナンスで不足しているモバイルアプリを活用し、リアルタイム混雑通知と伏見・左京エリア加盟店の即時割引クーポンを提供します。"
        ),
        list(
          kanji = "弐", badge = "B2C / B2B • 手ぶら観光物流", col = "#1E3A5F", bg = "#EEF2FF", img = get_biz_img_2(l),
          title = "スマート手荷物当日配送サービス（Baggage-Free）",
          desc = "市バスの混雑や住宅路地でのスーツケース騒音を解消するため、主要駅から宿泊先ホテルへQRタグ管理で手荷物を当日直送します。"
        ),
        list(
          kanji = "参", badge = "B2G • スマートシティ", col = "#2D6A4F", bg = "#ECFDF5", img = get_biz_img_3(l),
          title = "多言語デジタル・スマートサイネージシステム",
          desc = "回帰分析で最も有意な物理案内板を太陽光発電デジタルサイネージへ進化させ、リアルタイム混雑度と4言語マナー啓発を表示します。"
        ),
        list(
          kanji = "四", badge = "B2B • 地域経済循環", col = "#A16207", bg = "#FEFCE8", img = get_biz_img_4(l),
          title = "郊外マイクロツーリズム＆地域店舗キュレーション",
          desc = "中心部に集中する10,636件のPOI負荷を分散させるため、洛北・郊外エリアの伝統工芸体験や地域飲食店の予約プラットフォームを構築します。"
        )
      )
    } else {
      list(
        list(
          kanji = "壱", badge = "B2C • ROUTE INCENTIVE", col = "#C84B31", bg = "#FDF2EE", img = get_biz_img_1(l),
          title = "Smart Dispersal & Alternative-Route Voucher App",
          desc = "Bridging the mobile-app gap in Kyoto governance with real-time congestion alerts and instant merchant discounts in alternative zones (Fushimi/Sakyo)."
        ),
        list(
          kanji = "弐", badge = "B2C / B2B • LOGISTICS", col = "#1E3A5F", bg = "#EEF2FF", img = get_biz_img_2(l),
          title = "Baggage-Free Travel & Smart Luggage Delivery",
          desc = "Relieving overcrowded city buses and residential alley suitcase noise via integrated same-day luggage delivery between major stations and hotels."
        ),
        list(
          kanji = "参", badge = "B2G • SMART CITY", col = "#2D6A4F", bg = "#ECFDF5", img = get_biz_img_3(l),
          title = "Multilingual Digital Smart Signage Systems",
          desc = "Upgrading static signage—the most statistically significant policy channel—into solar-powered dynamic displays showing live crowd levels and etiquette cues."
        ),
        list(
          kanji = "四", badge = "B2B • LOCAL ECONOMY", col = "#A16207", bg = "#FEFCE8", img = get_biz_img_4(l),
          title = "Suburban Micro-Tourism & MSME Curation Platform",
          desc = "Balancing the dense 10,636 central POI cluster by curating authentic dining and cultural workshops across Kyoto's northern and suburban districts."
        )
      )
    }
    tags$div(
      style = "display:grid; grid-template-columns:1fr 1fr; gap:14px;",
      lapply(items, function(it) {
        tags$div(
          class = "washi-tile",
          HTML(it$img),
          tags$span(class = "biz-badge", style = paste0("color:", it$col, "; background:", it$bg, "; border:1px solid ", it$col, "33;"), it$badge),
          tags$div(style = "font-family:'Cormorant Garamond',serif; font-weight:700; font-size:16.5px; color:#14181F; margin-bottom:6px; display:flex; align-items:center;",
                   tags$span(class = "hanko-stamp", it$kanji), it$title),
          tags$p(style = "font-size:12.5px; color:#57534E; margin:0; line-height:1.5;", it$desc)
        )
      })
    )
  })
  
  output$plot_biz_matrix <- renderPlotly({
    l <- current_lang()
    df_biz <- if (l == "id") {
      data.frame(
        Venture = c("Aplikasi Dispersal Cerdas", "Logistik Koper Pintar", "Smart Signage Multibahasa", "Kurasi UMKM Pinggiran"),
        Feasibility = c(8.6, 7.8, 8.2, 7.2),
        Impact = c(9.1, 8.0, 8.5, 7.6),
        MarketSize = c(34, 28, 30, 24),
        Model = c("B2C / Komisi Merchant", "B2C / B2B Hotel", "B2G Kontrak Kota", "B2B Marketplace")
      )
    } else if (l == "ja") {
      data.frame(
        Venture = c("スマート分散アプリ", "手荷物当日配送", "多言語スマートサイネージ", "郊外地域店舗キュレーション"),
        Feasibility = c(8.6, 7.8, 8.2, 7.2),
        Impact = c(9.1, 8.0, 8.5, 7.6),
        MarketSize = c(34, 28, 30, 24),
        Model = c("B2C / 加盟店手数料", "B2C / B2B ホテル提携", "B2G 自治体契約", "B2B マーケットプレイス")
      )
    } else {
      data.frame(
        Venture = c("Smart Dispersal App", "Baggage-Free Logistics", "Multilingual Smart Signage", "Suburban MSME Curation"),
        Feasibility = c(8.6, 7.8, 8.2, 7.2),
        Impact = c(9.1, 8.0, 8.5, 7.6),
        MarketSize = c(34, 28, 30, 24),
        Model = c("B2C / Merchant Commission", "B2C / B2B Hotel", "B2G Municipal Contract", "B2B Marketplace")
      )
    }
    lbl_m <- if (l == "ja") "事業モデル" else "Model"
    lbl_f <- if (l == "en") "Feasibility" else if (l == "ja") "事業実現性" else "Kelayakan"
    lbl_i <- if (l == "en") "Mitigation Impact" else if (l == "ja") "混雑緩和効果" else "Dampak Mitigasi"
    plot_ly(
      df_biz,
      x = ~Feasibility,
      y = ~Impact,
      type = "scatter",
      mode = "markers+text",
      text = ~Venture,
      textposition = "top center",
      textfont = list(size = 11, color = "#14181F"),
      marker = list(
        size = ~MarketSize,
        color = c(pal$vermilion, pal$indigo, pal$matcha, pal$gold),
        opacity = 0.88,
        line = list(color = "#FFFDF9", width = 2)
      ),
      hoverinfo = "text",
      hovertext = ~paste0("<b>", Venture, "</b><br>", lbl_m, ": ", Model, "<br>", lbl_f, ": ", Feasibility, "/10<br>", lbl_i, ": ", Impact, "/10")
    ) %>%
      layout(
        xaxis = list(title = tr("biz_axis_x", l), range = c(6.5, 9.5), gridcolor = "#EDE6D8"),
        yaxis = list(title = tr("biz_axis_y", l), range = c(6.8, 9.8), gridcolor = "#EDE6D8"),
        margin = list(l = 50, r = 25, t = 25, b = 45),
        paper_bgcolor = "transparent",
        plot_bgcolor = "transparent"
      ) %>%
      config(displayModeBar = FALSE)
  })
  
  output$dt_biz_table <- renderDT({
    l <- current_lang()
    df <- if (l == "id") {
      data.frame(
        `Inisiatif Bisnis` = c(
          "1. Aplikasi Smart Dispersal & Voucher Rute",
          "2. Layanan Pengiriman Koper Pintar (Baggage-Free)",
          "3. Digital Smart Signage Multibahasa",
          "4. Platform Kurasi Micro-Tourism & UMKM"
        ),
        `Dasar Temuan Data Dashboard` = c(
          "Kanal aplikasi mobile masih paling rendah, padahal 65,6% kebijakan berfokus pada penyebaran arus (dispersal).",
          "Keluhan utama warga lokal adalah penuhnya bus kota dan kebisingan koper wisatawan di gang pemukiman.",
          "Papan rambu fisik merupakan saluran komunikasi paling dominan & signifikan secara statistik dalam model regresi.",
          "Sebaran 10.636 POI menumpuk di pusat kota (kuliner & ritel), sementara kawasan pinggiran minim eksposur."
        ),
        `Segmen & Skema Monetisasi` = c(
          "B2C / Komisi merchant (5–12%) & kemitraan DMO daerah.",
          "B2C / B2B tarif per koper & langganan jaringan hotel/stasiun.",
          "B2G / Kontrak pengadaan perangkat & pemeliharaan SaaS pemerintah kota.",
          "B2B / Biaya listing & komisi reservasi paket wisata UMKM lokal."
        ),
        check.names = FALSE
      )
    } else if (l == "ja") {
      data.frame(
        `ビジネス構想` = c(
          "1. スマート分散アプリ＆代替ルートクーポン",
          "2. スマート手荷物当日配送（手ぶら観光）",
          "3. 多言語デジタル・スマートサイネージ",
          "4. 郊外マイクロツーリズム＆地域店舗基盤"
        ),
        `ダッシュボード分析根拠` = c(
          "政策の65.6%が分散誘導を重視する一方、モバイルアプリの活用率が最も低く大きな市場余白が存在。",
          "地域住民の最大不満要因である市バスの混雑と住宅路地でのスーツケース騒音を直接解消。",
          "物理案内板は回帰モデルにおいて統計的に最も有意な広報チャネルであり、デジタル化で効果が倍増。",
          "10,636件のPOIが中心部の飲食・小売に集中しており、洛北・郊外エリアへの経済波及が必要。"
        ),
        `ターゲット＆収益化スキーム` = c(
          "B2C / 加盟店送客手数料（5〜12%）および地域DMO連携契約。",
          "B2C / 手荷物1個あたり配送料＆B2Bホテル・駅ネットワーク定額契約。",
          "B2G / 自治体・社寺向けハードウェア導入およびクラウドSaaS保守契約。",
          "B2B / 地域事業者掲載料および体験プログラム予約手数料。"
        ),
        check.names = FALSE
      )
    } else {
      data.frame(
        `Business Initiative` = c(
          "1. Smart Dispersal & Route-Voucher App",
          "2. Baggage-Free Smart Luggage Delivery",
          "3. Multilingual Digital Smart Signage",
          "4. Suburban Micro-Tourism & MSME Platform"
        ),
        `Empirical Dashboard Basis` = c(
          "Mobile apps represent the lowest-utilized channel despite 65.6% of governance artifacts prioritizing visitor dispersal.",
          "Key resident pain points include overcrowded municipal buses and suitcase noise in narrow residential alleys.",
          "Physical signage is the most dominant and statistically significant communication channel in the regression models.",
          "The 10,636 POIs heavily cluster in central dining and retail zones, leaving suburban districts under-visited."
        ),
        `Target Segment & Monetization` = c(
          "B2C / Merchant commission (5–12%) & regional DMO partnerships.",
          "B2C / B2B per-bag delivery fee & hotel/station network subscriptions.",
          "B2G / Municipal hardware deployment & cloud SaaS maintenance contracts.",
          "B2B / Curated experience booking fees & local MSME listing partnerships."
        ),
        check.names = FALSE
      )
    }
    datatable(df, rownames = FALSE, options = list(dom = "t", pageLength = 10, language = dt_lang_opt(l)))
  })
  
  # --- H. TAB 6: REPOSITORY & DATA ---
  output$dt_articles <- renderDT({
    l <- current_lang()
    yr <- if (is.null(input$yr_filter)) c(min_yr, max_yr) else input$yr_filter
    df <- article_map %>%
      filter(year_num >= yr[1] & year_num <= yr[2]) %>%
      mutate(study_location = tr_loc_ja(study_location, l)) %>%
      select(article_id, title, year, study_location, method_or_data, use_in_Japan_dashboard)
    colnames(df) <- if (l == "en") {
      c("ID", "Study Title", "Year", "Location", "Methodology / Data", "Dashboard Contribution")
    } else if (l == "ja") {
      c("ID", "論文タイトル", "出版年", "対象地域", "分析手法・データ", "ダッシュボードでの活用")
    } else {
      c("ID", "Judul Studi", "Tahun", "Lokasi", "Metodologi / Data", "Kontribusi Dashboard")
    }
    datatable(df, rownames = FALSE, filter = "top", options = list(pageLength = 8, autoWidth = TRUE, language = dt_lang_opt(l)))
  })
  
  output$dt_facts <- renderDT({
    l <- current_lang()
    df <- japan_facts
    if (l == "id" && ncol(df) >= 4) {
      colnames(df)[1:4] <- c("Indikator / Fakta Empiris", "Nilai / Temuan", "Lokasi / Konteks", "Sumber Studi")
    } else if (l == "ja" && ncol(df) >= 4) {
      colnames(df)[1:4] <- c("実証指標・ファクト", "数値・分析結果", "地域・文脈", "出典論文")
      df[[3]] <- tr_loc_ja(df[[3]], l)
    }
    datatable(df, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, language = dt_lang_opt(l)))
  })
  
  output$dt_explorer <- renderDT({
    l <- current_lang()
    spick <- if (is.null(input$sheet_pick)) "Thematic_Synthesis" else input$sheet_pick
    df <- read_excel(dataset_path, sheet = spick)
    datatable(df, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE, language = dt_lang_opt(l)))
  })
  
  output$limits_cards_ui <- renderUI({
    l <- current_lang()
    items <- if (l == "id") {
      list(
        list(t = "Ketergantungan pada Data Sekunder Terpublikasi",
             g = "Seluruh metrik dan angka dalam platform ini berasal dari literatur ilmiah terpublikasi dan dataset terbuka Kyoto, bukan survei lapangan primer waktu nyata."),
        list(t = "Konsentrasi Geografis Studi Kasus",
             g = "Sebagian besar bukti empiris berfokus pada Kyoto, Gunung Fuji, dan Tokyo sehingga temuan belum tentu merepresentasikan destinasi pedesaan Jepang secara merata."),
        list(t = "Variasi Periode Pra- dan Pasca-Pandemi",
             g = "Beberapa indikator kepadatan puncak (seperti >50 juta kunjungan Kyoto) mencerminkan kondisi puncak pra-COVID-19 yang dibandingkan dengan pemulihan pariwisata terkini."),
        list(t = "Ukuran Sampel Agregat pada Pemodelan Regresi",
             g = "Model GLM Poisson dan Regresi Linear OLS diestimasi pada sel matriks agregat (N = 15 dan N = 7) untuk memetakan pola kebijakan, bukan inferensi kausal tingkat individu.")
      )
    } else if (l == "ja") {
      list(
        list(t = "公開二次データおよび学術文献への依拠",
             g = "本プラットフォームの全指標は査読付き学術論文および京都市公開データセットに基づくものであり、リアルタイムの一次現地調査ではありません。"),
        list(t = "事例研究の地理的集中",
             g = "実証データの多くは京都・富士山・東京に集中しているため、日本の地方農村観光地全体にそのまま一般化できるとは限りません。"),
        list(t = "パンデミック前後のデータ時期の差異",
             g = "京都の年間訪問者数5,000万人超などのピーク指標はCOVID-19以前の最高値を反映しており、最新の回復期データと併せて解釈する必要があります。"),
        list(t = "回帰モデリングにおける集計サンプルサイズ",
             g = "ポアソンGLMおよびOLS回帰は集計マトリクス（N = 15およびN = 7）に基づく探索的政策パターン分析であり、個人レベルの因果推論ではありません。")
      )
    } else {
      lapply(1:nrow(data_limits), function(i) list(t = data_limits$topic[i], g = data_limits$guidance[i]))
    }
    lapply(items, function(it) {
      tags$div(
        class = "wave-callout",
        style = "margin-bottom:10px;",
        tags$div(style = "font-family:'Cormorant Garamond',serif; font-weight:700; font-size:16.5px; color:#14181F; margin-bottom:4px;", it$t),
        tags$p(style = "font-size:12.5px; color:#57534E; margin:0;", it$g)
      )
    })
  })
}

# ------------------------------------------------------------------------------
# 7. JALANKAN APLIKASI
# ------------------------------------------------------------------------------
shinyApp(ui = ui, server = server)