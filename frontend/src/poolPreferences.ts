// ============================================================================
// Persistent Pool Preferences (localStorage + Cookie mirror) & Pool Metadata
// ============================================================================

const STORAGE_KEY_FAVORITES = 'zwemsterdam-favorite-pools';
const STORAGE_KEY_SHOW_ALL = 'zwemsterdam-show-all-pools';
const STORAGE_KEY_FILTERS_OPEN = 'zwemsterdam-filters-expanded';
const COOKIE_KEY_FAVORITES = 'zwemsterdam_pools';
const COOKIE_MAX_AGE_SECONDS = 60 * 60 * 24 * 365; // 1 year

export interface PoolDistrictGroup {
  label: string;
  pools: string[];
}

export const POOL_DISTRICTS: PoolDistrictGroup[] = [
  {
    label: 'Amsterdam Centrum & West',
    pools: [
      'Zuiderbad',
      'Het Marnix',
      'Sportplaza Mercator',
      'Sloterparkbad',
      'Brediusbad',
    ],
  },
  {
    label: 'Amsterdam Noord & Oost',
    pools: [
      'Noorderparkbad',
      'Sportfondsenbad Oost',
      'Flevoparkbad',
    ],
  },
  {
    label: 'Amsterdam Zuid & Zuidoost',
    pools: [
      'De Mirandabad',
      'Bijlmer Sportcentrum',
    ],
  },
  {
    label: 'Regio Amsterdam',
    pools: [
      'Duranbad (Diemen)',
      'De Meerkamp (Amstelveen)',
      'De Sporthoeve (Badhoevedorp)',
      'De Waterlelie (Aalsmeer)',
      'De Slag (Zaandam)',
      'De Breek (Landsmeer)',
      'Amstelbad (Ouderkerk aan de Amstel)',
    ],
  },
];

export const ALL_KNOWN_POOLS: string[] = POOL_DISTRICTS.flatMap(g => g.pools);

export interface SeasonalOutdoorInfo {
  typicalSeason: string;
  shortNote: string;
}

export const OUTDOOR_SEASONAL_POOLS: Record<string, SeasonalOutdoorInfo> = {
  'Brediusbad': {
    typicalSeason: 'mei t/m september',
    shortNote: 'Buitenbad, geopend in het zomerseizoen (mei t/m september)',
  },
  'Flevoparkbad': {
    typicalSeason: 'mei t/m september',
    shortNote: 'Buitenbad, geopend in het zomerseizoen (mei t/m september)',
  },
  'De Breek (Landsmeer)': {
    typicalSeason: 'mei t/m augustus',
    shortNote: 'Openluchtzwembad in Landsmeer, geopend van mei t/m augustus',
  },
  'Amstelbad (Ouderkerk aan de Amstel)': {
    typicalSeason: 'eind april t/m september',
    shortNote: 'Openluchtzwembad in Ouderkerk, geopend van eind april t/m september',
  },
};

function readCookie(name: string): string | null {
  if (typeof document === 'undefined') return null;
  const prefix = `${name}=`;
  const parts = document.cookie.split(';');
  for (const part of parts) {
    const trimmed = part.trim();
    if (trimmed.startsWith(prefix)) {
      try {
        return decodeURIComponent(trimmed.slice(prefix.length));
      } catch {
        return null;
      }
    }
  }
  return null;
}

function writeCookie(name: string, value: string): void {
  if (typeof document === 'undefined') return;
  try {
    document.cookie = `${name}=${encodeURIComponent(value)}; max-age=${COOKIE_MAX_AGE_SECONDS}; path=/; SameSite=Lax`;
  } catch {
    // Ignore cookie write errors in restricted environments
  }
}

export function loadSavedPools(): string[] {
  if (typeof window === 'undefined') return [];

  // 1. Primary: localStorage
  try {
    const raw = window.localStorage.getItem(STORAGE_KEY_FAVORITES);
    if (raw) {
      const parsed = JSON.parse(raw);
      if (Array.isArray(parsed)) {
        return parsed.filter((p): p is string => typeof p === 'string' && p.length > 0);
      }
    }
  } catch {
    // Fallback to cookie below
  }

  // 2. Fallback: cookie
  const cookieRaw = readCookie(COOKIE_KEY_FAVORITES);
  if (cookieRaw) {
    try {
      const parsed = JSON.parse(cookieRaw);
      if (Array.isArray(parsed)) {
        return parsed.filter((p): p is string => typeof p === 'string' && p.length > 0);
      }
    } catch {
      return [];
    }
  }

  return [];
}

export function persistSavedPools(pools: string[]): void {
  if (typeof window === 'undefined') return;
  const serialized = JSON.stringify(pools);
  try {
    window.localStorage.setItem(STORAGE_KEY_FAVORITES, serialized);
  } catch {
    // Ignore storage quota / privacy mode errors
  }
  writeCookie(COOKIE_KEY_FAVORITES, serialized);
}

export function loadShowAllOverride(): boolean {
  if (typeof window === 'undefined') return false;
  try {
    return window.localStorage.getItem(STORAGE_KEY_SHOW_ALL) === 'true';
  } catch {
    return false;
  }
}

export function persistShowAllOverride(showAll: boolean): void {
  if (typeof window === 'undefined') return;
  try {
    window.localStorage.setItem(STORAGE_KEY_SHOW_ALL, showAll ? 'true' : 'false');
  } catch {
    // Ignore
  }
}

export function loadFiltersExpanded(): boolean {
  if (typeof window === 'undefined') return true;
  try {
    const raw = window.localStorage.getItem(STORAGE_KEY_FILTERS_OPEN);
    if (raw === 'false') return false;
    if (raw === 'true') return true;
  } catch {
    // Ignore
  }
  return true;
}

export function persistFiltersExpanded(expanded: boolean): void {
  if (typeof window === 'undefined') return;
  try {
    window.localStorage.setItem(STORAGE_KEY_FILTERS_OPEN, expanded ? 'true' : 'false');
  } catch {
    // Ignore
  }
}
