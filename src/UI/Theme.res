// Persian Landscapes theme registry — faithful port of the eight modus-themes
// palettes by Komeil Parseh (https://github.com/mmdbalkhi/persian-landscapes).

type id =
  | KashiLight
  | KashiDark
  | KavirLight
  | KavirDark
  | AnarLight
  | AnarDark
  | GoyLight
  | GoyDark

type info = {
  id: id,
  key: string,
  name: string,
  family: string,
  isDark: bool,
  description: string,
  swatchBg: string,
  swatchSurface: string,
  swatchAccent: string,
  swatchInk: string,
}

let all: array<info> = [
  {
    id: KashiLight,
    key: "kashi-light",
    name: "Kashi Light",
    family: "Kashi",
    isDark: false,
    description: "Pale stone-blue ground with cobalt and turquoise.",
    swatchBg: "#EEF2F7",
    swatchSurface: "#F8FAFC",
    swatchAccent: "#245A8E",
    swatchInk: "#212C3B",
  },
  {
    id: KashiDark,
    key: "kashi-dark",
    name: "Kashi Dark",
    family: "Kashi",
    isDark: true,
    description: "Deep lapis slate with cobalt, turquoise, and aged gold.",
    swatchBg: "#1D2430",
    swatchSurface: "#263040",
    swatchAccent: "#7EB0DC",
    swatchInk: "#E2E7EC",
  },
  {
    id: KavirLight,
    key: "kavir-light",
    name: "Kavir Light",
    family: "Kavir",
    isDark: false,
    description: "Pale sand-linen with clay, teal, and botanical green.",
    swatchBg: "#F5EFE6",
    swatchSurface: "#FBF7F1",
    swatchAccent: "#23696B",
    swatchInk: "#2E2922",
  },
  {
    id: KavirDark,
    key: "kavir-dark",
    name: "Kavir Dark",
    family: "Kavir",
    isDark: true,
    description: "Warm desert stone with copper, teal, and sand-gold.",
    swatchBg: "#26231F",
    swatchSurface: "#312D28",
    swatchAccent: "#89B6B2",
    swatchInk: "#EAE3D9",
  },
  {
    id: AnarLight,
    key: "anar-light",
    name: "Anar Light",
    family: "Anar",
    isDark: false,
    description: "Soft rose-ivory with pomegranate and mineral accents.",
    swatchBg: "#F6EEEF",
    swatchSurface: "#FCF8F8",
    swatchAccent: "#8F3F5B",
    swatchInk: "#2E2027",
  },
  {
    id: AnarDark,
    key: "anar-dark",
    name: "Anar Dark",
    family: "Anar",
    isDark: true,
    description: "Deep pomegranate with rose, pistachio, and lilac.",
    swatchBg: "#261C22",
    swatchSurface: "#31242C",
    swatchAccent: "#D28B9D",
    swatchInk: "#ECE2E3",
  },
  {
    id: GoyLight,
    key: "goy-light",
    name: "Goy Light",
    family: "Goy",
    isDark: false,
    description: "Crisp glazed mineral light with cool botanical contrast.",
    swatchBg: "#F1F6F5",
    swatchSurface: "#F8FBFA",
    swatchAccent: "#1B6E73",
    swatchInk: "#1E2D2F",
  },
  {
    id: GoyDark,
    key: "goy-dark",
    name: "Goy Dark",
    family: "Goy",
    isDark: true,
    description: "Cool glazed mineral slate with turquoise and sage.",
    swatchBg: "#1D282A",
    swatchSurface: "#243235",
    swatchAccent: "#8FD3C8",
    swatchInk: "#DCE7E5",
  },
]

let defaultTheme: id = KashiLight

let toString = (themeId: id): string =>
  switch themeId {
  | KashiLight => "kashi-light"
  | KashiDark => "kashi-dark"
  | KavirLight => "kavir-light"
  | KavirDark => "kavir-dark"
  | AnarLight => "anar-light"
  | AnarDark => "anar-dark"
  | GoyLight => "goy-light"
  | GoyDark => "goy-dark"
  }

let fromString = (raw: string): id =>
  switch String.trim(String.toLowerCase(raw)) {
  | "kashi-light" => KashiLight
  | "kashi-dark" => KashiDark
  | "kavir-light" => KavirLight
  | "kavir-dark" => KavirDark
  | "anar-light" => AnarLight
  | "anar-dark" => AnarDark
  | "goy-light" => GoyLight
  | "goy-dark" => GoyDark
  | _ => defaultTheme
  }

let getInfo = (themeId: id): info =>
  switch all->Array.find(item => item.id == themeId) {
  | Some(item) => item
  | None => all->Array.getUnsafe(0)
  }

let isDark = (themeId: id): bool => getInfo(themeId).isDark
let label = (themeId: id): string => getInfo(themeId).name

let families: array<(string, id, id)> = [
  ("Kashi", KashiLight, KashiDark),
  ("Kavir", KavirLight, KavirDark),
  ("Anar", AnarLight, AnarDark),
  ("Goy", GoyLight, GoyDark),
]
