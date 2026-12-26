import React, { useState, useEffect, useMemo, useRef, useCallback } from 'react';
import {
  Search,
  MapPin,
  Clock,
  Calendar,
  ChevronDown,
  ChevronUp,
  Waves,
  List,
  Navigation,
  ExternalLink,
  Info,
  AlertTriangle,
  X,
  Database,
  Github,
  BarChart3,
  Coffee,
  Wallet,
  Heart,
  Linkedin,
  Globe,
  Map as MapIcon,
  Users,
  Star,
  Check,
  Sparkles,
  RotateCcw,
} from 'lucide-react';
import { MapContainer, TileLayer, Marker, Popup, useMap } from 'react-leaflet';
import L from 'leaflet';
import 'leaflet/dist/leaflet.css';
import {
  POOL_DISTRICTS,
  ALL_KNOWN_POOLS,
  OUTDOOR_SEASONAL_POOLS,
  loadSavedPools,
  persistSavedPools,
  loadShowAllOverride,
  persistShowAllOverride,
  loadFiltersExpanded,
  persistFiltersExpanded,
} from './poolPreferences';

// Bluesky butterfly icon
const BlueskyIcon: React.FC<{ size?: number; className?: string }> = ({ size = 16, className = '' }) => (
  <svg width={size} height={size} viewBox="0 0 24 24" fill="currentColor" className={className}>
    <path d="M12 10.8c-1.087-2.114-4.046-6.053-6.798-7.995C2.566.944 1.561 1.266.902 1.565.139 1.908 0 3.08 0 3.768c0 .69.378 5.65.624 6.479.815 2.736 3.713 3.66 6.383 3.364.136-.02.275-.039.415-.056-.138.022-.276.04-.415.056-3.912.58-7.387 2.005-2.83 7.078 5.013 5.19 6.87-1.113 7.823-4.308.953 3.195 2.05 9.271 7.733 4.308 4.267-4.882 1.082-6.498-2.83-7.078-.139-.017-.278-.035-.418-.057.14.018.28.037.418.057 2.67.297 5.568-.628 6.383-3.364.246-.828.624-5.79.624-6.478 0-.69-.139-1.861-.902-2.206-.659-.298-1.664-.62-4.3 1.24C16.046 4.748 13.087 8.687 12 10.8z" />
  </svg>
);

// ============================================================================
// Types
// ============================================================================

interface SwimmingSession {
  id: number;
  bad: string;
  dag: string;
  date?: string;
  activity: string;
  crowd?: string | null;
  extra: string;
  start: number;
  end: number;
  website?: string;
}

interface DataSource {
  name: string;
  description: string;
  url: string;
  pools: string[] | string;
}

interface PoolNotice {
  pool: string;
  title: string;
  summary: string;
  url: string;
  type?: string;
}

interface Metadata {
  lastUpdated: string;
  lastUpdatedLocal: string;
  totalSessions: number;
  pools: string[];
  poolNotices?: PoolNotice[];
  dataSources: DataSource[];
}

// ============================================================================
// Constants
// ============================================================================

const DUTCH_DAYS = ['Zondag', 'Maandag', 'Dinsdag', 'Woensdag', 'Donderdag', 'Vrijdag', 'Zaterdag'];
const DAY_ABBREVIATIONS: Record<string, string> = {
  'Maandag': 'Ma',
  'Dinsdag': 'Di',
  'Woensdag': 'Wo',
  'Donderdag': 'Do',
  'Vrijdag': 'Vr',
  'Zaterdag': 'Za',
  'Zondag': 'Zo',
};

const POOL_COLORS: Record<string, string> = {
  'Zuiderbad': '#C8102E',
  'Brediusbad': '#E11D48',
  'Sloterparkbad': '#EA580C',
  'Flevoparkbad': '#16A34A',
  'Sportplaza Mercator': '#0D9488',
  'Noorderparkbad': '#0284C7',
  'Het Marnix': '#2563EB',
  'De Mirandabad': '#7C3AED',
  'Sportfondsenbad Oost': '#A855F7',
  'Bijlmer Sportcentrum': '#DB2777',
  'Duranbad (Diemen)': '#6366F1',
  'De Meerkamp (Amstelveen)': '#0F766E',
  'De Sporthoeve (Badhoevedorp)': '#0891B2',
  'De Waterlelie (Aalsmeer)': '#059669',
  'De Slag (Zaandam)': '#D97706',
  'De Breek (Landsmeer)': '#06B6D4',
  'Amstelbad (Ouderkerk aan de Amstel)': '#65A30D',
};

const DAY_COLORS: Record<string, string> = {
  'Maandag': '#C8102E',
  'Dinsdag': '#0077B6',
  'Woensdag': '#059669',
  'Donderdag': '#7C3AED',
  'Vrijdag': '#EA580C',
  'Zaterdag': '#0891B2',
  'Zondag': '#BE185D',
};

const POOL_WEBSITES: Record<string, string> = {
  'Zuiderbad': 'https://www.amsterdam.nl/zuiderbad/zwembadrooster-zuiderbad/',
  'Noorderparkbad': 'https://www.amsterdam.nl/noorderparkbad/rooster/',
  'De Mirandabad': 'https://www.amsterdam.nl/demirandabad/rooster/',
  'Flevoparkbad': 'https://www.amsterdam.nl/flevoparkbad/rooster/',
  'Brediusbad': 'https://www.amsterdam.nl/brediusbad/rooster/',
  'Het Marnix': 'https://hetmarnix.nl/schedule/tijden/',
  'Sportfondsenbad Oost': 'https://amsterdamoost.sportfondsen.nl/tijden-en-tarieven/',
  'Sportplaza Mercator': 'https://mercator.sportfondsen.nl/tijden-tarieven-van-mercator/',
  'Bijlmer Sportcentrum': 'https://www.optisport.nl/zwembad-bijlmer-amsterdam-zuidoost',
  'Sloterparkbad': 'https://www.optisport.nl/zwembad-het-sloterparkbad-amsterdam',
  'Duranbad (Diemen)': 'https://www.diemen.nl/zwembad/Openingstijden',
  'De Meerkamp (Amstelveen)': 'https://amstelveensport.nl/zwembad-de-meerkamp/',
  'De Sporthoeve (Badhoevedorp)': 'https://sporthoeve.sportfondsen.nl/tijden-en-tarieven/',
  'De Waterlelie (Aalsmeer)': 'https://sportinaalsmeer.nl/zwembad-de-waterlelie',
  'De Slag (Zaandam)': 'https://www.sportbedrijfzaanstad.nl/zwembaden/de-slag/',
  'De Breek (Landsmeer)': 'https://www.debreek.nl/openingstijden/',
  'Amstelbad (Ouderkerk aan de Amstel)': 'https://www.amstelbad.nl/praktische-info/openingstijden/',
};

const POOL_MAPS: Record<string, string> = {
  'Zuiderbad': 'https://maps.google.com/?q=Zuiderbad+Amsterdam',
  'Noorderparkbad': 'https://maps.google.com/?q=Noorderparkbad+Amsterdam',
  'De Mirandabad': 'https://maps.google.com/?q=De+Mirandabad+Amsterdam',
  'Flevoparkbad': 'https://maps.google.com/?q=Flevoparkbad+Amsterdam',
  'Brediusbad': 'https://maps.google.com/?q=Brediusbad+Amsterdam',
  'Het Marnix': 'https://maps.google.com/?q=Het+Marnix+Amsterdam',
  'Sportfondsenbad Oost': 'https://maps.google.com/?q=Sportfondsenbad+Oost+Amsterdam',
  'Sportplaza Mercator': 'https://maps.google.com/?q=Sportplaza+Mercator+Amsterdam',
  'Bijlmer Sportcentrum': 'https://maps.google.com/?q=Bijlmer+Sportcentrum+Amsterdam',
  'Sloterparkbad': 'https://maps.google.com/?q=Sloterparkbad+Amsterdam',
  'Duranbad (Diemen)': 'https://maps.google.com/?q=Duran+Sportcentrum+Diemen',
  'De Meerkamp (Amstelveen)': 'https://maps.google.com/?q=Zwembad+De+Meerkamp+Amstelveen',
  'De Sporthoeve (Badhoevedorp)': 'https://maps.google.com/?q=Sporthoeve+Badhoevedorp',
  'De Waterlelie (Aalsmeer)': 'https://maps.google.com/?q=Zwembad+De+Waterlelie+Aalsmeer',
  'De Slag (Zaandam)': 'https://maps.google.com/?q=Zwembad+De+Slag+Zaandam',
  'De Breek (Landsmeer)': 'https://maps.google.com/?q=Zwembad+De+Breek+Landsmeer',
  'Amstelbad (Ouderkerk aan de Amstel)': 'https://maps.google.com/?q=Amstelbad+Ouderkerk+aan+de+Amstel',
};

const POOL_COORDINATES: Record<string, [number, number]> = {
  'Zuiderbad': [52.3587, 4.8860],
  'Noorderparkbad': [52.39803, 4.91848],
  'De Mirandabad': [52.33879, 4.90264],
  'Flevoparkbad': [52.36448, 4.95290],
  'Brediusbad': [52.39253, 4.86828],
  'Het Marnix': [52.37799, 4.87843],
  'Sportfondsenbad Oost': [52.3567, 4.9282],
  'Sportplaza Mercator': [52.37164, 4.84603],
  'Bijlmer Sportcentrum': [52.31535, 4.95803],
  'Sloterparkbad': [52.37007, 4.81765],
  'Duranbad (Diemen)': [52.33611, 4.95870],
  'De Meerkamp (Amstelveen)': [52.28804, 4.85243],
  'De Sporthoeve (Badhoevedorp)': [52.34312, 4.77441],
  'De Waterlelie (Aalsmeer)': [52.25563, 4.76741],
  'De Slag (Zaandam)': [52.44274, 4.83846],
  'De Breek (Landsmeer)': [52.43215, 4.90543],
  'Amstelbad (Ouderkerk aan de Amstel)': [52.30256, 4.92082],
};

const MIN_TIME = 6;
const MAX_TIME = 22.5;
const TIME_RANGE = MAX_TIME - MIN_TIME;

// ============================================================================
// Activity Categorization & Helpers
// ============================================================================

const isClosedActivity = (activity: string): boolean => {
  return activity.toLowerCase().includes('gesloten');
};

type DetailedCategory = 'lap' | 'recreational' | 'lesson' | 'aqua' | 'baby' | 'target' | 'wellness' | 'other' | 'closed';

const categorizeActivity = (activity: string): DetailedCategory => {
  const lower = activity.toLowerCase();

  if (lower.includes('gesloten')) return 'closed';

  // Lap swimming (matches BOTH "Banenzwemmen" and Amsterdam API's "Banen zwemmen"!)
  if (
    lower.includes('banenzwem') ||
    lower.includes('banen zwem') ||
    lower.includes('banen-zwem') ||
    lower.includes('duurtraining') ||
    lower.includes('baantjes')
  ) {
    return 'lap';
  }

  // Swimming lessons
  if (
    lower.includes('zwemles') ||
    lower.includes('les ') ||
    lower.includes(' les') ||
    lower.includes('borstcrawl') ||
    /zwem.*abc/.test(lower) ||
    /abc.*zwem/.test(lower) ||
    lower.includes('diploma') ||
    lower.includes('oefenuur') ||
    lower.includes('zwemtechniek') ||
    lower.includes('spetterles') ||
    lower.includes('liz & wes') ||
    lower.includes('afzwem') ||
    lower.includes('zwemvaardigheid') ||
    lower.includes('zed & sop') ||
    lower.includes('privéles') ||
    lower.includes('volwassenles')
  ) {
    return 'lesson';
  }

  // Aqua / water fitness
  if (lower.includes('aqua') || lower.includes('float')) return 'aqua';

  // Baby & Peuter swimming
  if (lower.includes('baby') || lower.includes('peuter') || lower.includes('kleuter')) return 'baby';

  // Non-swimming / wellness / fitness
  if (
    lower.includes('squash') ||
    lower.includes('sauna') ||
    lower.includes('stoombad') ||
    lower.includes('wellness') ||
    lower.includes('zwemfeestje') ||
    lower.includes('bbb') ||
    lower.includes('jumping') ||
    lower.includes('fitness') ||
    lower.includes('personal training') ||
    lower.includes('bewegen met') ||
    lower.includes('reuma') ||
    lower.includes('therapie') ||
    lower.includes('revalidatie')
  ) {
    return 'wellness';
  }

  // Target groups
  if (
    lower.includes('dames') ||
    lower.includes('vrouwen') ||
    lower.includes('naaktz') ||
    lower.includes('naturist') ||
    lower.includes('bloot') ||
    lower.includes('zwangerschap') ||
    lower.includes('pregnant') ||
    lower.includes('functiebeperking') ||
    lower.includes('aangepast') ||
    lower.includes('prikkelarm') ||
    lower.includes('ouder & kind') ||
    lower.includes('ouder en kind') ||
    lower.includes('ouder-kind') ||
    lower.includes('fifty fit') ||
    lower.includes('55+') ||
    lower.includes('65+') ||
    lower.includes('mbvo') ||
    lower.includes('senioren') ||
    lower.includes('vitaliteitszwem')
  ) {
    return 'target';
  }

  // Recreational & special fun events (disco, zeemeermin, gezinszwemmen, etc.)
  if (
    lower.includes('recreat') ||
    lower.includes('vrijzwem') ||
    lower.includes('zwemplezier') ||
    lower.includes('familiezwem') ||
    lower.includes('familie zwem') ||
    lower.includes('gezinszwem') ||
    lower.includes('iedereen') ||
    lower.includes('disco') ||
    lower.includes('zeemeermin') ||
    lower.includes('snorkel')
  ) {
    return 'recreational';
  }

  return 'other';
};

const getActivityCategory = (activity: string): 'swimming' | 'aqua' | 'closed' | 'other' => {
  const cat = categorizeActivity(activity);
  if (cat === 'closed') return 'closed';
  if (cat === 'aqua') return 'aqua';
  if (cat === 'wellness') return 'other';
  return 'swimming';
};

const getCategoryEmoji = (category: string): string => {
  switch (category) {
    case 'lap': return '🏊‍♂️';
    case 'recreational': return '🌊';
    case 'lesson': return '📚';
    case 'aqua': return '💧';
    case 'baby': return '👶';
    case 'target': return '👥';
    case 'wellness': return '🧖';
    case 'other': return '➕';
    default: return '🏊';
  }
};

const getCategoryName = (category: string): string => {
  switch (category) {
    case 'lap': return 'Banenzwemmen';
    case 'recreational': return 'Recreatief';
    case 'lesson': return 'Zwemlessen';
    case 'aqua': return 'Aqua & Float';
    case 'baby': return 'Baby & Peuter';
    case 'target': return 'Doelgroepen';
    case 'wellness': return 'Fitness & Wellness';
    case 'other': return 'Overig';
    default: return category;
  }
};

const hasImportantNote = (session: SwimmingSession): boolean => {
  if (!session.extra) return false;
  const importantKeywords = ['minder', 'beperkt', 'gesloten', 'reserveren', 'vol', 'geen', 'aangepast', 'feestdag', 'vakantie'];
  return importantKeywords.some(k => session.extra.toLowerCase().includes(k));
};

// ============================================================================
// Date & Formatting Utilities
// ============================================================================

const formatTime = (decimalTime: number): string => {
  const clamped = Math.max(0, decimalTime);
  const hours = Math.floor(clamped);
  const minutes = Math.round((clamped - hours) * 60);
  if (minutes === 60) return `${hours + 1}:00`;
  return `${hours}:${minutes.toString().padStart(2, '0')}`;
};

const formatCompactTime = (decimalTime: number): string => {
  const clamped = Math.max(0, decimalTime);
  const hours = Math.floor(clamped);
  const minutes = Math.round((clamped - hours) * 60);
  if (minutes === 60) return `${hours + 1}`;
  if (minutes === 0) return `${hours}`;
  return `${hours}:${minutes.toString().padStart(2, '0')}`;
};

const formatDateISO = (date: Date): string => {
  const year = date.getFullYear();
  const month = String(date.getMonth() + 1).padStart(2, '0');
  const day = String(date.getDate()).padStart(2, '0');
  return `${year}-${month}-${day}`;
};

const formatDateShort = (date: Date): string => {
  const months = ['jan', 'feb', 'mrt', 'apr', 'mei', 'jun', 'jul', 'aug', 'sep', 'okt', 'nov', 'dec'];
  return `${date.getDate()} ${months[date.getMonth()]}`;
};

const formatDateLabelFromISO = (isoDate: string): string => {
  const parts = isoDate.split('-').map(Number);
  if (parts.length !== 3) return isoDate;
  const dt = new Date(parts[0], parts[1] - 1, parts[2]);
  const dayName = DUTCH_DAYS[dt.getDay()];
  return `${DAY_ABBREVIATIONS[dayName] || dayName} ${formatDateShort(dt)}`;
};

const getCurrentDecimalTime = (): number => {
  const now = new Date();
  return now.getHours() + now.getMinutes() / 60;
};

const getTodayDutch = (): string => {
  return DUTCH_DAYS[new Date().getDay()];
};

const isSessionNow = (session: SwimmingSession): boolean => {
  if (isClosedActivity(session.activity)) return false;
  const now = getCurrentDecimalTime();
  const todayISO = formatDateISO(new Date());
  const matchesToday = session.date ? session.date === todayISO : session.dag === getTodayDutch();
  return matchesToday && session.start <= now && session.end > now;
};

const deduplicateSessions = (sessions: SwimmingSession[]): SwimmingSession[] => {
  const seen = new Map<string, SwimmingSession>();
  sessions.forEach(session => {
    const key = `${session.bad}|${session.date || session.dag}|${session.activity}|${session.extra}|${session.start.toFixed(2)}|${session.end.toFixed(2)}`;
    if (!seen.has(key)) {
      seen.set(key, session);
    }
  });
  return Array.from(seen.values());
};

const getPoolColor = (poolName: string, index: number = 0): string => {
  return POOL_COLORS[poolName] || Object.values(POOL_COLORS)[index % Object.values(POOL_COLORS).length];
};

const getPoolWebsite = (poolName: string, sessionWebsite?: string): string => {
  return sessionWebsite || POOL_WEBSITES[poolName] || '#';
};

const getPoolMapLink = (poolName: string): string => {
  return POOL_MAPS[poolName] || `https://maps.google.com/?q=${encodeURIComponent(poolName)}+Amsterdam`;
};

const getDomainLabel = (url: string): string => {
  try {
    return new URL(url).hostname.replace(/^www\./, '');
  } catch {
    return 'officiële website';
  }
};

const formatLastUpdated = (isoString: string): string => {
  try {
    const date = new Date(isoString);
    return date.toLocaleDateString('nl-NL', {
      day: 'numeric',
      month: 'long',
      year: 'numeric',
      hour: '2-digit',
      minute: '2-digit',
    });
  } catch {
    return isoString;
  }
};

const getWeekInfo = (weekOffset: number = 0): { start: Date; end: Date; startISO: string; endISO: string; weekNumber: number } => {
  const now = new Date();
  const dayOfWeek = now.getDay();
  const monday = new Date(now.getFullYear(), now.getMonth(), now.getDate() - (dayOfWeek === 0 ? 6 : dayOfWeek - 1) + weekOffset * 7);
  const sunday = new Date(monday.getFullYear(), monday.getMonth(), monday.getDate() + 6);

  // ISO week number
  const tempDate = new Date(monday.getFullYear(), monday.getMonth(), monday.getDate());
  tempDate.setDate(tempDate.getDate() + 3 - ((tempDate.getDay() + 6) % 7));
  const week1 = new Date(tempDate.getFullYear(), 0, 4);
  const weekNumber = 1 + Math.round(((tempDate.getTime() - week1.getTime()) / 86400000 - 3 + ((week1.getDay() + 6) % 7)) / 7);

  return {
    start: monday,
    end: sunday,
    startISO: formatDateISO(monday),
    endISO: formatDateISO(sunday),
    weekNumber,
  };
};

const getDateForDay = (dayName: string, weekOffset: number = 0): Date => {
  const dayIndex: Record<string, number> = {
    'Maandag': 0, 'Dinsdag': 1, 'Woensdag': 2, 'Donderdag': 3,
    'Vrijdag': 4, 'Zaterdag': 5, 'Zondag': 6,
  };
  const { start } = getWeekInfo(weekOffset);
  return new Date(start.getFullYear(), start.getMonth(), start.getDate() + (dayIndex[dayName] ?? 0));
};

const useCurrentTime = () => {
  const [currentTime, setCurrentTime] = useState(getCurrentDecimalTime);
  useEffect(() => {
    const interval = setInterval(() => {
      setCurrentTime(getCurrentDecimalTime());
    }, 60000);
    return () => clearInterval(interval);
  }, []);
  return currentTime;
};

// ============================================================================
// Persistent Pool Favorites Hook (localStorage + Cookie mirror)
// ============================================================================

const usePoolPreferences = () => {
  const [savedPools, setSavedPoolsState] = useState<string[]>(loadSavedPools);
  const [isShowAllOverride, setIsShowAllOverrideState] = useState<boolean>(() => {
    const saved = loadSavedPools();
    return saved.length > 0 ? loadShowAllOverride() : false;
  });

  const activePools = useMemo(() => {
    if (savedPools.length === 0 || isShowAllOverride) return [];
    return savedPools;
  }, [savedPools, isShowAllOverride]);

  const togglePool = useCallback((pool: string) => {
    setIsShowAllOverrideState(false);
    persistShowAllOverride(false);
    setSavedPoolsState(prev => {
      const next = prev.includes(pool)
        ? prev.filter(p => p !== pool)
        : [...prev, pool];
      persistSavedPools(next);
      return next;
    });
  }, []);

  const setSavedPools = useCallback((pools: string[]) => {
    const unique = Array.from(new Set(pools));
    setIsShowAllOverrideState(false);
    persistShowAllOverride(false);
    setSavedPoolsState(unique);
    persistSavedPools(unique);
  }, []);

  const showAllTemporarily = useCallback(() => {
    setIsShowAllOverrideState(true);
    persistShowAllOverride(true);
  }, []);

  const showFavoritesOnly = useCallback(() => {
    setIsShowAllOverrideState(false);
    persistShowAllOverride(false);
  }, []);

  const clearFavorites = useCallback(() => {
    setSavedPoolsState([]);
    setIsShowAllOverrideState(false);
    persistSavedPools([]);
    persistShowAllOverride(false);
  }, []);

  return {
    savedPools,
    isShowAllOverride,
    activePools,
    togglePool,
    setSavedPools,
    showAllTemporarily,
    showFavoritesOnly,
    clearFavorites,
  };
};

// ============================================================================
// Wave XXX Logo Component
// ============================================================================

const WaveXXXLogo: React.FC<{ size?: 'sm' | 'md' | 'lg' }> = ({ size = 'md' }) => {
  const dimensions = { sm: 28, md: 40, lg: 48 };
  const dim = dimensions[size];

  return (
    <svg width={dim} height={dim} viewBox="0 0 64 64" className="flex-shrink-0" aria-hidden="true">
      <g className="animate-wave">
        <path d="M12 20 L20 32 M20 20 L12 32" stroke="#C8102E" strokeWidth="4" strokeLinecap="round" fill="none" />
        <path d="M10 26 Q16 22 22 26" stroke="#06B6D4" strokeWidth="2" strokeLinecap="round" fill="none" opacity="0.85" />
      </g>
      <g className="animate-wave-delay-1">
        <path d="M26 20 L38 32 M38 20 L26 32" stroke="#C8102E" strokeWidth="4" strokeLinecap="round" fill="none" />
        <path d="M24 26 Q32 22 40 26" stroke="#06B6D4" strokeWidth="2" strokeLinecap="round" fill="none" opacity="0.85" />
      </g>
      <g className="animate-wave-delay-2">
        <path d="M44 20 L52 32 M52 20 L44 32" stroke="#C8102E" strokeWidth="4" strokeLinecap="round" fill="none" />
        <path d="M42 26 Q48 22 54 26" stroke="#06B6D4" strokeWidth="2" strokeLinecap="round" fill="none" opacity="0.85" />
      </g>
      <path d="M6 44 Q18 38 32 44 Q46 50 58 44" stroke="#0077B6" strokeWidth="3" strokeLinecap="round" fill="none" opacity="0.75" />
      <path d="M6 52 Q18 46 32 52 Q46 58 58 52" stroke="#0077B6" strokeWidth="2.5" strokeLinecap="round" fill="none" opacity="0.5" />
    </svg>
  );
};

// ============================================================================
// Loading Skeleton Component
// ============================================================================

const LoadingSkeleton: React.FC = () => (
  <div className="bg-white rounded-2xl p-6 shadow-lg border border-slate-200">
    <div className="space-y-4">
      <div className="flex gap-4 mb-6">
        <div className="skeleton-loading h-10 w-36 rounded-xl" />
        <div className="flex-1 skeleton-loading h-10 rounded-xl" />
      </div>
      {[1, 2, 3, 4, 5].map(i => (
        <div key={i} className="flex gap-4 items-center">
          <div className="skeleton-loading h-12 w-36 rounded-xl" />
          <div className="flex-1 skeleton-loading h-12 rounded-xl" />
        </div>
      ))}
    </div>
  </div>
);

// ============================================================================
// Libsterdam-inspired Favorites Menu (Popover in Header)
// ============================================================================

interface FavoritesMenuProps {
  allPools: string[];
  savedPools: string[];
  isShowAllOverride: boolean;
  seasonallyClosedPools: Set<string>;
  isOpen: boolean;
  onToggleOpen: (open: boolean) => void;
  onTogglePool: (pool: string) => void;
  onShowAll: () => void;
  onShowFavorites: () => void;
  onClearFavorites: () => void;
}

const FavoritesMenu: React.FC<FavoritesMenuProps> = ({
  allPools,
  savedPools,
  isShowAllOverride,
  seasonallyClosedPools,
  isOpen,
  onToggleOpen,
  onTogglePool,
  onShowAll,
  onShowFavorites,
  onClearFavorites,
}) => {
  const menuRef = useRef<HTMLDivElement>(null);

  useEffect(() => {
    if (!isOpen) return;
    const handleOutsideClick = (e: MouseEvent) => {
      if (menuRef.current && !menuRef.current.contains(e.target as Node)) {
        onToggleOpen(false);
      }
    };
    const handleEscape = (e: KeyboardEvent) => {
      if (e.key === 'Escape') onToggleOpen(false);
    };
    document.addEventListener('mousedown', handleOutsideClick);
    window.addEventListener('keydown', handleEscape);
    return () => {
      document.removeEventListener('mousedown', handleOutsideClick);
      window.removeEventListener('keydown', handleEscape);
    };
  }, [isOpen, onToggleOpen]);

  // Organize all pools into districts (+ any extra dynamically scraped pools)
  const districtGroups = useMemo(() => {
    const knownSet = new Set(ALL_KNOWN_POOLS);
    const groups = POOL_DISTRICTS.map(group => ({
      label: group.label,
      pools: group.pools.filter(p => allPools.includes(p)),
    })).filter(g => g.pools.length > 0);

    const extras = allPools.filter(p => !knownSet.has(p));
    if (extras.length > 0) {
      groups.push({ label: 'Overige zwembaden', pools: extras });
    }
    return groups;
  }, [allPools]);

  const hasSaved = savedPools.length > 0;
  const isFilteringFavorites = hasSaved && !isShowAllOverride;

  return (
    <div ref={menuRef} className="relative">
      <button
        type="button"
        onClick={() => onToggleOpen(!isOpen)}
        className={`inline-flex items-center gap-1.5 px-3 py-2 rounded-xl text-xs sm:text-sm font-semibold border transition-all ${
          isFilteringFavorites
            ? 'bg-amber-50 border-amber-300 text-amber-900 shadow-sm hover:bg-amber-100'
            : 'bg-white border-slate-200 text-slate-700 hover:bg-slate-100 shadow-sm'
        }`}
        aria-expanded={isOpen}
        aria-haspopup="dialog"
        title="Kies en bewaar je favoriete zwembaden"
      >
        <Star
          size={15}
          className={isFilteringFavorites ? 'fill-amber-400 text-amber-500 flex-shrink-0' : 'text-amber-500 flex-shrink-0'}
        />
        {isFilteringFavorites ? (
          <>
            <span className="hidden sm:inline">Mijn baden</span>
            <span className="inline-flex items-center justify-center min-w-[20px] h-5 px-1.5 rounded-full bg-amber-500 text-white text-[11px] font-bold">
              {savedPools.length}
            </span>
          </>
        ) : hasSaved && isShowAllOverride ? (
          <>
            <span className="hidden sm:inline">Alle</span>
            <span className="text-[11px] text-slate-500">({allPools.length})</span>
          </>
        ) : (
          <span className="hidden sm:inline">Favorieten</span>
        )}
        <ChevronDown
          size={14}
          className={`text-slate-400 transition-transform duration-200 ${isOpen ? 'rotate-180' : ''}`}
        />
      </button>

      {isOpen && (
        <div
          role="dialog"
          aria-modal="true"
          aria-label="Favoriete zwembaden kiezen"
          className="absolute right-0 top-full mt-2 z-50 w-80 max-w-[calc(100vw-2rem)] max-h-[75vh] flex flex-col rounded-2xl border border-slate-200 bg-white shadow-2xl fade-in overflow-hidden"
        >
          {/* Popover Header */}
          <div className="p-3.5 border-b border-slate-200 bg-slate-50 space-y-2.5">
            <div className="flex items-start justify-between gap-2">
              <div>
                <p className="font-bold text-sm text-slate-900 flex items-center gap-1.5">
                  <Star size={14} className="fill-amber-400 text-amber-500" />
                  Mijn zwembaden
                </p>
                <p className="text-[11px] text-slate-500 mt-0.5">
                  Vink aan waar je zwemt. Je keuze wordt automatisch onthouden.
                </p>
              </div>
              <button
                type="button"
                onClick={() => onToggleOpen(false)}
                className="p-1 rounded-lg text-slate-400 hover:text-slate-700 hover:bg-slate-200/70"
                aria-label="Sluiten"
              >
                <X size={16} />
              </button>
            </div>

            {/* Quick mode switch (exact Libsterdam ergonomics: Toon alle vs Favorieten) */}
            <div className="flex gap-1.5">
              <button
                type="button"
                onClick={onShowAll}
                className={`flex-1 rounded-lg px-2.5 py-1.5 text-xs font-semibold border transition-all ${
                  !isFilteringFavorites
                    ? 'bg-[#0077B6] text-white border-[#0077B6] shadow-sm'
                    : 'bg-white text-slate-700 border-slate-200 hover:bg-slate-100'
                }`}
              >
                Toon alle ({allPools.length})
              </button>
              <button
                type="button"
                onClick={onShowFavorites}
                disabled={!hasSaved}
                className={`flex-1 rounded-lg px-2.5 py-1.5 text-xs font-semibold border transition-all flex items-center justify-center gap-1 ${
                  isFilteringFavorites
                    ? 'bg-amber-500 text-white border-amber-500 shadow-sm'
                    : hasSaved
                      ? 'bg-white text-slate-700 border-slate-200 hover:bg-amber-50'
                      : 'bg-slate-100 text-slate-400 border-slate-200 cursor-not-allowed'
                }`}
              >
                <Star size={12} className={isFilteringFavorites ? 'fill-white' : ''} />
                Favorieten ({savedPools.length})
              </button>
            </div>
          </div>

          {/* Scrollable District Pool Checklist */}
          <div className="overflow-y-auto p-2.5 space-y-3 flex-1 bg-white">
            {districtGroups.map(group => (
              <div key={group.label}>
                <p className="px-2 py-1 text-[10px] font-bold uppercase tracking-wider text-slate-400">
                  {group.label}
                </p>
                <div className="space-y-0.5">
                  {group.pools.map(pool => {
                    const isChecked = savedPools.includes(pool);
                    const isSeasonClosed = seasonallyClosedPools.has(pool);
                    const color = getPoolColor(pool);
                    return (
                      <label
                        key={pool}
                        className={`flex items-center gap-2.5 rounded-xl px-2.5 py-2 cursor-pointer transition-colors ${
                          isChecked ? 'bg-amber-50 hover:bg-amber-100/70' : 'hover:bg-slate-100'
                        }`}
                      >
                        <input
                          type="checkbox"
                          checked={isChecked}
                          onChange={() => onTogglePool(pool)}
                          className="sr-only"
                        />
                        <span
                          className={`w-4 h-4 rounded flex items-center justify-center border transition-colors flex-shrink-0 ${
                            isChecked
                              ? 'bg-amber-500 border-amber-500 text-white'
                              : 'bg-white border-slate-300'
                          }`}
                        >
                          {isChecked && <Check size={11} strokeWidth={3} />}
                        </span>
                        <span
                          className="w-2.5 h-2.5 rounded-full flex-shrink-0"
                          style={{ backgroundColor: color }}
                        />
                        <span className={`text-sm flex-1 truncate ${isSeasonClosed ? 'text-slate-400' : 'text-slate-800 font-medium'}`}>
                          {pool}
                        </span>
                        {isSeasonClosed && (
                          <span className="text-[11px] text-slate-400 flex-shrink-0" title="Buitenbad (seizoen gesloten)">
                            ❄️
                          </span>
                        )}
                      </label>
                    );
                  })}
                </div>
              </div>
            ))}
          </div>

          {/* Footer actions */}
          {hasSaved && (
            <div className="p-2.5 border-t border-slate-200 bg-slate-50 flex items-center justify-between text-xs">
              <span className="text-slate-500">
                {savedPools.length} {savedPools.length === 1 ? 'zwembad' : 'zwembaden'} bewaard
              </span>
              <button
                type="button"
                onClick={onClearFavorites}
                className="inline-flex items-center gap-1 text-red-600 hover:text-red-700 font-semibold px-2 py-1 rounded-lg hover:bg-red-50 transition-colors"
              >
                <RotateCcw size={12} />
                Wis selectie
              </button>
            </div>
          )}
        </div>
      )}
    </div>
  );
};

// ============================================================================
// Live Holiday & Special-Event Notices Banner
// ============================================================================

interface PoolNoticesBannerProps {
  notices: PoolNotice[];
}

const PoolNoticesBanner: React.FC<PoolNoticesBannerProps> = ({ notices }) => {
  const [expanded, setExpanded] = useState(false);

  if (notices.length === 0) return null;

  return (
    <div className="bg-amber-50/90 border border-amber-200/90 rounded-2xl shadow-sm overflow-hidden">
      <button
        type="button"
        onClick={() => setExpanded(!expanded)}
        className="w-full px-4 py-3 flex items-center justify-between gap-3 text-left hover:bg-amber-100/50 transition-colors"
      >
        <div className="flex items-center gap-2.5 min-w-0">
          <span className="w-7 h-7 rounded-lg bg-amber-500/15 text-amber-700 flex items-center justify-center flex-shrink-0">
            <Sparkles size={15} />
          </span>
          <div className="min-w-0">
            <p className="text-xs sm:text-sm font-bold text-amber-950 truncate">
              Aangepaste openingstijden &amp; feestdagen bij {notices.length} {notices.length === 1 ? 'zwembad' : 'zwembaden'}
            </p>
            {!expanded && (
              <p className="text-[11px] text-amber-800/80 truncate">
                {notices.map(n => n.pool).join(', ')}
              </p>
            )}
          </div>
        </div>
        <div className="flex items-center gap-1 text-xs font-semibold text-amber-800 flex-shrink-0">
          <span className="hidden sm:inline">{expanded ? 'Verbergen' : 'Details'}</span>
          {expanded ? <ChevronUp size={16} /> : <ChevronDown size={16} />}
        </div>
      </button>

      {expanded && (
        <div className="px-4 pb-3.5 pt-1 grid grid-cols-1 md:grid-cols-2 gap-2.5 border-t border-amber-200/70">
          {notices.map((notice, idx) => (
            <div
              key={`${notice.pool}-${idx}`}
              className="bg-white/90 rounded-xl p-3 border border-amber-200/70 flex items-start justify-between gap-3"
            >
              <div className="min-w-0">
                <div className="flex items-center gap-1.5 mb-1">
                  <span
                    className="w-2.5 h-2.5 rounded-full flex-shrink-0"
                    style={{ backgroundColor: getPoolColor(notice.pool) }}
                  />
                  <span className="font-bold text-xs text-base-content">{notice.pool}</span>
                </div>
                <p className="text-xs font-semibold text-amber-900">{notice.title}</p>
                {notice.summary && (
                  <p className="text-[11px] text-base-content/65 mt-0.5 line-clamp-2">{notice.summary}</p>
                )}
              </div>
              {notice.url && (
                <a
                  href={notice.url}
                  target="_blank"
                  rel="noopener noreferrer"
                  className="btn btn-ghost btn-xs text-secondary flex-shrink-0 gap-1"
                  title="Bekijk officieel bericht"
                >
                  <ExternalLink size={12} />
                </a>
              )}
            </div>
          ))}
        </div>
      )}
    </div>
  );
};

// ============================================================================
// Week Selector Component
// ============================================================================

interface WeekSelectorProps {
  selectedWeek: 'this' | 'next';
  onSelectWeek: (week: 'this' | 'next') => void;
  availableDates: string[];
}

const WeekSelector: React.FC<WeekSelectorProps> = ({ selectedWeek, onSelectWeek, availableDates }) => {
  const thisWeek = getWeekInfo(0);
  const nextWeek = getWeekInfo(1);

  const hasThisWeekData = availableDates.some(d => d >= thisWeek.startISO && d <= thisWeek.endISO);
  const hasNextWeekData = availableDates.some(d => d >= nextWeek.startISO && d <= nextWeek.endISO);

  const currentWeekInfo = selectedWeek === 'this' ? thisWeek : nextWeek;

  return (
    <div className="flex flex-col sm:flex-row items-start sm:items-center gap-3 bg-gradient-to-r from-sky-50 via-cyan-50/60 to-slate-50 rounded-xl p-3.5 border border-sky-200/80">
      <div className="flex items-center gap-3">
        <div className="w-10 h-10 rounded-xl bg-[#0077B6] text-white flex items-center justify-center font-bold text-sm shadow-sm">
          W{currentWeekInfo.weekNumber}
        </div>
        <div>
          <div className="text-[11px] text-slate-500 uppercase tracking-wide font-semibold">
            {selectedWeek === 'this' ? 'Deze week' : 'Volgende week'}
          </div>
          <div className="font-bold text-sm sm:text-base text-slate-900">
            {formatDateShort(currentWeekInfo.start)} t/m {formatDateShort(currentWeekInfo.end)}
          </div>
        </div>
      </div>

      <div className="flex bg-white rounded-xl p-1 gap-1 sm:ml-auto w-full sm:w-auto border border-slate-200 shadow-sm">
        <button
          type="button"
          onClick={() => onSelectWeek('this')}
          disabled={!hasThisWeekData}
          className={`flex-1 sm:flex-initial px-3.5 py-1.5 text-xs sm:text-sm font-semibold rounded-lg transition-all ${
            selectedWeek === 'this'
              ? 'bg-[#0077B6] text-white shadow-sm'
              : hasThisWeekData
                ? 'text-slate-600 hover:bg-slate-100 hover:text-slate-900'
                : 'text-slate-300 cursor-not-allowed'
          }`}
        >
          Deze week
        </button>
        <button
          type="button"
          onClick={() => onSelectWeek('next')}
          disabled={!hasNextWeekData}
          className={`flex-1 sm:flex-initial px-3.5 py-1.5 text-xs sm:text-sm font-semibold rounded-lg transition-all ${
            selectedWeek === 'next'
              ? 'bg-[#0077B6] text-white shadow-sm'
              : hasNextWeekData
                ? 'text-slate-600 hover:bg-slate-100 hover:text-slate-900'
                : 'text-slate-300 cursor-not-allowed'
          }`}
        >
          Volgende week
        </button>
      </div>
    </div>
  );
};

// ============================================================================
// Day Pills Selector Component
// ============================================================================

interface DayPillsProps {
  selectedDay: string;
  onSelectDay: (day: string) => void;
  selectedWeek: 'this' | 'next';
  availableDates: string[];
  onlyOpenNow: boolean;
  openNowCount: number;
  onToggleOpenNow: () => void;
}

const DayPills: React.FC<DayPillsProps> = ({
  selectedDay,
  onSelectDay,
  selectedWeek,
  availableDates,
  onlyOpenNow,
  openNowCount,
  onToggleOpenNow,
}) => {
  const orderedDays = ['Maandag', 'Dinsdag', 'Woensdag', 'Donderdag', 'Vrijdag', 'Zaterdag', 'Zondag'];
  const weekOffset = selectedWeek === 'this' ? 0 : 1;
  const todayStr = formatDateISO(new Date());
  const isTodayInSelectedWeek = selectedWeek === 'this';

  return (
    <div className="flex flex-wrap gap-1.5 sm:gap-2">
      {(openNowCount > 0 || onlyOpenNow) && (
        <button
          type="button"
          onClick={onToggleOpenNow}
          className={`day-pill px-3.5 py-1.5 rounded-full text-xs sm:text-sm font-bold transition-all border ${
            onlyOpenNow
              ? 'bg-emerald-600 text-white border-emerald-600 shadow-sm'
              : 'bg-emerald-50 text-emerald-800 border-emerald-300 hover:bg-emerald-100'
          }`}
          title="Toon alleen zwembaden die op dit moment open zijn"
        >
          <span className="flex items-center gap-1.5">
            <span className={`w-2 h-2 rounded-full animate-pulse ${onlyOpenNow ? 'bg-white' : 'bg-emerald-500'}`} />
            Nu open
            <span className={`text-[11px] font-bold ${onlyOpenNow ? 'text-emerald-100' : 'text-emerald-700'}`}>
              ({openNowCount})
            </span>
          </span>
        </button>
      )}

      {isTodayInSelectedWeek && (
        <button
          type="button"
          onClick={() => onSelectDay('Today')}
          className={`day-pill px-3.5 py-1.5 rounded-full text-xs sm:text-sm font-bold transition-all border ${
            selectedDay === 'Today' && !onlyOpenNow
              ? 'bg-[#C8102E] text-white border-[#C8102E] active shadow-sm'
              : 'bg-slate-100 text-slate-700 border-slate-200 hover:bg-slate-200'
          }`}
        >
          <span className="flex items-center gap-1.5">
            <span className={`w-2 h-2 rounded-full animate-pulse ${selectedDay === 'Today' && !onlyOpenNow ? 'bg-white' : 'bg-[#C8102E]'}`} />
            Vandaag
          </span>
        </button>
      )}

      <button
        type="button"
        onClick={() => onSelectDay('All Days')}
        className={`day-pill px-3.5 py-1.5 rounded-full text-xs sm:text-sm font-bold transition-all border ${
          selectedDay === 'All Days' && !onlyOpenNow
            ? 'bg-[#0077B6] text-white border-[#0077B6] shadow-sm'
            : 'bg-slate-100 text-slate-700 border-slate-200 hover:bg-slate-200'
        }`}
      >
        Hele week
      </button>

      {orderedDays.map(day => {
        const dayDate = getDateForDay(day, weekOffset);
        const dateStr = formatDateISO(dayDate);
        const isToday = dateStr === todayStr;
        const hasData = availableDates.includes(dateStr);
        const isSelected = !onlyOpenNow && (selectedDay === dateStr || (selectedDay === 'Today' && isToday));

        return (
          <button
            key={`${day}-${weekOffset}`}
            type="button"
            onClick={() => onSelectDay(isToday && isTodayInSelectedWeek ? 'Today' : dateStr)}
            disabled={!hasData}
            className={`day-pill px-3 py-1.5 rounded-full text-xs sm:text-sm font-bold transition-all relative flex items-center gap-1 border ${
              isSelected && selectedDay !== 'Today'
                ? 'bg-[#0077B6] text-white border-[#0077B6] shadow-sm'
                : isToday && selectedDay === 'Today' && !onlyOpenNow
                  ? 'bg-red-50 text-[#C8102E] border-red-200'
                  : hasData
                    ? 'bg-slate-100 text-slate-700 border-slate-200 hover:bg-slate-200'
                    : 'bg-slate-50 text-slate-300 border-slate-200/60 cursor-not-allowed'
            }`}
          >
            <span>{DAY_ABBREVIATIONS[day]}</span>
            <span className={`text-[11px] ${isSelected && selectedDay !== 'Today' ? 'text-white/80' : hasData ? 'text-slate-500' : 'text-slate-300'}`}>
              {dayDate.getDate()}
            </span>
            {isToday && (
              <span className="absolute -top-0.5 -right-0.5 w-2 h-2 bg-[#C8102E] rounded-full animate-pulse" />
            )}
          </button>
        );
      })}
    </div>
  );
};

// ============================================================================
// Activity Chips Component
// ============================================================================

interface ActivityChipsProps {
  selectedActivity: string;
  onSelectActivity: (activity: string) => void;
  availableActivities: string[];
}

const ActivityChips: React.FC<ActivityChipsProps> = ({ selectedActivity, onSelectActivity, availableActivities }) => {
  const [expandedCategory, setExpandedCategory] = useState<string | null>(null);

  const groupedActivities = useMemo(() => {
    const groups: Record<string, string[]> = {
      lap: [],
      recreational: [],
      lesson: [],
      aqua: [],
      baby: [],
      target: [],
      wellness: [],
      other: [],
    };

    availableActivities.forEach(activity => {
      const category = categorizeActivity(activity);
      if (category !== 'closed' && groups[category]) {
        const isDupe = groups[category].some(existing => existing.toLowerCase() === activity.toLowerCase());
        if (!isDupe) groups[category].push(activity);
      }
    });

    Object.keys(groups).forEach(key => {
      groups[key].sort((a, b) => a.localeCompare(b, 'nl'));
    });

    return groups;
  }, [availableActivities]);

  const mainCategories = ['lap', 'recreational', 'aqua', 'baby', 'target'];

  const isCategoryActive = (category: string) => {
    if (selectedActivity === `category:${category}`) return true;
    if (selectedActivity === 'All Activities' || selectedActivity.startsWith('category:')) return false;
    return categorizeActivity(selectedActivity) === category;
  };

  const buttonClass = (isActive: boolean) =>
    `px-3 py-1.5 rounded-full text-xs font-semibold transition-all border ${
      isActive
        ? 'bg-[#0891B2] text-white border-[#0891B2] shadow-sm'
        : 'bg-slate-100 text-slate-700 border-slate-200 hover:bg-slate-200'
    }`;

  const categoryButtonClass = (category: string) => {
    const isActive = isCategoryActive(category);
    return `px-3 py-1.5 rounded-full text-xs font-semibold transition-all border ${
      isActive
        ? 'bg-[#0891B2] text-white border-[#0891B2] shadow-sm'
        : expandedCategory === category
          ? 'bg-sky-50 text-[#0077B6] border-sky-300'
          : 'bg-slate-100 text-slate-700 border-slate-200 hover:bg-slate-200'
    }`;
  };

  const handleCategoryClick = (category: string) => {
    const alreadySelectedCategory = selectedActivity === `category:${category}`;
    if (alreadySelectedCategory) {
      setExpandedCategory(prev => (prev === category ? null : category));
    } else {
      onSelectActivity(`category:${category}`);
      setExpandedCategory(category);
    }
  };

  return (
    <div className="space-y-2">
      <div className="flex flex-wrap gap-1.5 sm:gap-2 items-center">
        <button
          type="button"
          onClick={() => {
            onSelectActivity('All Activities');
            setExpandedCategory(null);
          }}
          className={buttonClass(selectedActivity === 'All Activities')}
        >
          🏊 Alles
        </button>

        {mainCategories.map(category => {
          const activities = groupedActivities[category];
          if (!activities || activities.length === 0) return null;
          return (
            <button
              key={category}
              type="button"
              onClick={() => handleCategoryClick(category)}
              className={categoryButtonClass(category)}
            >
              {getCategoryEmoji(category)} {getCategoryName(category)}
              <span className="ml-1 opacity-70 text-[10px]">({activities.length})</span>
            </button>
          );
        })}

        {groupedActivities.lesson.length > 0 && (
          <button
            type="button"
            onClick={() => handleCategoryClick('lesson')}
            className={categoryButtonClass('lesson')}
          >
            {getCategoryEmoji('lesson')} Lessen
            <span className="ml-1 opacity-70 text-[10px]">({groupedActivities.lesson.length})</span>
          </button>
        )}

        {groupedActivities.wellness.length > 0 && (
          <button
            type="button"
            onClick={() => handleCategoryClick('wellness')}
            className={`${categoryButtonClass('wellness')} opacity-80`}
          >
            {getCategoryEmoji('wellness')} Fitness &amp; Wellness
          </button>
        )}

        {groupedActivities.other.length > 0 && (
          <button
            type="button"
            onClick={() => handleCategoryClick('other')}
            className={`${categoryButtonClass('other')} opacity-70`}
          >
            {getCategoryEmoji('other')} Overig
          </button>
        )}
      </div>

      {expandedCategory && groupedActivities[expandedCategory]?.length > 1 && (
        <div className="flex flex-wrap gap-1.5 pt-2 pl-3 border-l-2 border-cyan-500/40 fade-in">
          <span className="text-[10px] text-slate-500 uppercase tracking-wide font-bold mr-1 self-center">
            {getCategoryName(expandedCategory)}:
          </span>
          <button
            type="button"
            onClick={() => onSelectActivity(`category:${expandedCategory}`)}
            className={`px-2.5 py-1 rounded-lg text-[11px] font-semibold transition-all border ${
              selectedActivity === `category:${expandedCategory}`
                ? 'bg-[#0891B2] text-white border-[#0891B2]'
                : 'bg-sky-50 text-[#0077B6] border-sky-200 hover:bg-sky-100'
            }`}
          >
            ✓ Alles ({groupedActivities[expandedCategory].length})
          </button>
          {groupedActivities[expandedCategory].map(activity => {
            const isDirectlySelected = selectedActivity.toLowerCase() === activity.toLowerCase();
            const isShort = activity.length <= 34;
            return (
              <button
                key={activity}
                type="button"
                title={!isShort ? activity : undefined}
                onClick={() => onSelectActivity(activity)}
                className={`px-2.5 py-1 rounded-lg text-[11px] font-medium transition-all border ${
                  isDirectlySelected
                    ? 'bg-[#0891B2] text-white border-[#0891B2] shadow-sm'
                    : 'bg-slate-100 text-slate-700 border-slate-200 hover:bg-slate-200'
                }`}
              >
                {isShort ? activity : `${activity.substring(0, 31)}...`}
              </button>
            );
          })}
        </div>
      )}
    </div>
  );
};

// ============================================================================
// Tooltip & Crowd Indicator
// ============================================================================

const CrowdIndicator: React.FC<{ crowd?: string | null }> = ({ crowd }) => {
  if (!crowd) return null;
  return (
    <div className="flex items-center gap-2 text-xs sm:text-sm text-base-content/70 mt-1">
      <Users size={14} className="flex-shrink-0" />
      <span>
        <span className="font-medium">Drukte:</span> {crowd}
      </span>
    </div>
  );
};

interface TooltipProps {
  session: SwimmingSession;
  x: number;
  y: number;
  poolColor: string;
}

const Tooltip: React.FC<TooltipProps> = ({ session, x, y, poolColor }) => {
  const isNow = isSessionNow(session);
  const category = getActivityCategory(session.activity);
  const isClosed = category === 'closed';
  const isOther = category === 'other';
  const hasNote = hasImportantNote(session);

  const clampedLeft = Math.max(12, Math.min(x + 14, window.innerWidth - 310));
  const clampedTop = Math.max(12, Math.min(y + 10, window.innerHeight - 230));

  return (
    <div
      className="fixed z-50 bg-white rounded-2xl shadow-2xl p-4 w-72 pointer-events-none border border-slate-200 border-l-4 fade-in"
      style={{
        left: clampedLeft,
        top: clampedTop,
        borderLeftColor: poolColor,
      }}
    >
      <div className="flex items-start justify-between gap-2 mb-2">
        <div className="font-bold text-base leading-tight text-slate-900 flex items-center gap-1.5 flex-wrap">
          {session.bad}
          {isClosed && <span className="px-2 py-0.5 rounded-full bg-slate-100 text-slate-600 text-[10px] font-semibold">Gesloten</span>}
          {isOther && <span className="px-2 py-0.5 rounded-full bg-slate-100 text-slate-600 text-[10px] font-semibold">Overig</span>}
        </div>
        {isNow && <span className="px-2 py-0.5 rounded-full bg-emerald-600 text-white text-[10px] font-bold nu-open-badge flex-shrink-0">Nu open</span>}
      </div>

      <div className="space-y-1.5 text-sm">
        <div className="flex items-center gap-2 text-slate-500 text-xs">
          <Calendar size={13} />
          <span className="font-medium">
            {session.date ? formatDateLabelFromISO(session.date) : session.dag}
          </span>
        </div>

        {!isClosed && (
          <div className="flex items-center gap-2">
            <Clock size={14} className="text-[#C8102E]" />
            <span className="font-bold text-[#C8102E]">
              {formatTime(session.start)} - {formatTime(session.end)}
            </span>
          </div>
        )}

        <div className="pt-2 border-t border-slate-200">
          <p className="font-bold text-sm text-slate-900">{session.activity}</p>
          <CrowdIndicator crowd={session.crowd} />
          {session.extra && (
            <div className={`mt-2 text-xs p-2 rounded-lg ${hasNote ? 'bg-amber-50 border border-amber-200 text-amber-950' : 'bg-slate-100 text-slate-700'}`}>
              {hasNote && <AlertTriangle size={12} className="inline mr-1 text-amber-600" />}
              <span>{session.extra}</span>
            </div>
          )}
        </div>

        <div className="pt-1 text-[11px] text-[#0891B2] font-semibold">
          Klik voor details &amp; website →
        </div>
      </div>
    </div>
  );
};

// ============================================================================
// Session Detail Modal
// ============================================================================

interface SessionModalProps {
  session: SwimmingSession;
  poolColor: string;
  poolNotice?: PoolNotice;
  onClose: () => void;
}

const SessionModal: React.FC<SessionModalProps> = ({ session, poolColor, poolNotice, onClose }) => {
  const isNow = isSessionNow(session);
  const isClosed = isClosedActivity(session.activity);
  const website = getPoolWebsite(session.bad, session.website);

  useEffect(() => {
    const handleEscape = (e: KeyboardEvent) => {
      if (e.key === 'Escape') onClose();
    };
    window.addEventListener('keydown', handleEscape);
    return () => window.removeEventListener('keydown', handleEscape);
  }, [onClose]);

  return (
    <div
      className="fixed inset-0 z-50 flex items-center justify-center p-4 bg-slate-900/50 backdrop-blur-sm fade-in"
      onClick={onClose}
    >
      <div
        role="dialog"
        aria-modal="true"
        aria-label={`${session.bad} - ${session.activity}`}
        className="bg-white rounded-2xl shadow-2xl max-w-md w-full overflow-hidden border-l-4"
        style={{ borderLeftColor: poolColor }}
        onClick={e => e.stopPropagation()}
      >
        <div className="p-5 pb-4 border-b border-slate-200">
          <div className="flex items-start justify-between gap-4">
            <div>
              <h2 className="text-xl font-black text-slate-900 flex items-center gap-2">
                {session.bad}
                <a
                  href={getPoolMapLink(session.bad)}
                  target="_blank"
                  rel="noopener noreferrer"
                  className="text-slate-400 hover:text-[#C8102E] transition-colors"
                  title="Open in Google Maps"
                >
                  <MapPin size={17} />
                </a>
              </h2>
              <div className="flex items-center gap-2 mt-1.5 flex-wrap">
                {isNow && <span className="badge badge-success badge-sm nu-open-badge">Nu open</span>}
                {isClosed && <span className="badge badge-error badge-sm text-white">Gesloten</span>}
                <span className="badge badge-ghost badge-sm">
                  {session.date ? formatDateLabelFromISO(session.date) : session.dag}
                </span>
              </div>
            </div>
            <button type="button" onClick={onClose} className="btn btn-ghost btn-sm btn-circle" aria-label="Sluiten">
              <X size={20} />
            </button>
          </div>
        </div>

        <div className="p-5 space-y-3.5">
          {!isClosed && (
            <div className="flex items-center gap-3 p-3.5 bg-red-50 border border-red-100 rounded-xl">
              <Clock size={22} className="text-[#C8102E] flex-shrink-0" />
              <div>
                <p className="text-xs text-slate-500 font-medium">Tijdstip</p>
                <p className="text-lg font-bold text-[#C8102E]">
                  {formatTime(session.start)} - {formatTime(session.end)}
                </p>
              </div>
            </div>
          )}

          <div className="p-3.5 bg-slate-50 border border-slate-200/80 rounded-xl">
            <p className="text-xs text-slate-500 font-medium mb-1">Activiteit</p>
            <p className="text-base font-bold text-slate-900">{session.activity}</p>
            <CrowdIndicator crowd={session.crowd} />
            {session.extra && (
              <p className="text-sm text-slate-600 mt-2 leading-relaxed">{session.extra}</p>
            )}
          </div>

          {poolNotice && (
            <div className="p-3.5 bg-amber-50 border border-amber-200 rounded-xl text-xs space-y-1">
              <div className="font-bold text-amber-900 flex items-center gap-1.5">
                <Sparkles size={14} className="text-amber-600" />
                {poolNotice.title}
              </div>
              {poolNotice.summary && <p className="text-amber-900/80">{poolNotice.summary}</p>}
              {poolNotice.url && (
                <a
                  href={poolNotice.url}
                  target="_blank"
                  rel="noopener noreferrer"
                  className="inline-flex items-center gap-1 text-[#0077B6] font-semibold hover:underline pt-0.5"
                >
                  Bekijk melding <ExternalLink size={11} />
                </a>
              )}
            </div>
          )}

          <div className="flex items-start gap-2.5 p-3 bg-amber-50/70 border border-amber-200/70 rounded-xl text-xs">
            <AlertTriangle size={16} className="text-amber-600 flex-shrink-0 mt-0.5" />
            <p className="text-slate-600">
              Controleer altijd de officiële website voor last-minute wijzigingen. Zwemsterdam is geen officiële bron.
            </p>
          </div>

          <div className="flex flex-col sm:flex-row gap-2 pt-1">
            <a
              href={website}
              target="_blank"
              rel="noopener noreferrer"
              className="inline-flex items-center justify-center gap-2 px-4 py-2.5 rounded-xl bg-[#C8102E] hover:bg-[#a60d26] text-white font-semibold text-sm flex-1 shadow-sm transition-colors"
            >
              <ExternalLink size={16} />
              Officiële website
            </a>
            <a
              href={getPoolMapLink(session.bad)}
              target="_blank"
              rel="noopener noreferrer"
              className="inline-flex items-center justify-center gap-2 px-4 py-2.5 rounded-xl bg-white hover:bg-slate-50 text-slate-700 border border-slate-300 font-semibold text-sm flex-1 transition-colors"
            >
              <MapPin size={16} />
              Google Maps
            </a>
          </div>
        </div>
      </div>
    </div>
  );
};

// ============================================================================
// About / Data Sources Modal
// ============================================================================

interface AboutModalProps {
  metadata: Metadata | null;
  onClose: () => void;
}

const AboutModal: React.FC<AboutModalProps> = ({ metadata, onClose }) => {
  useEffect(() => {
    const handleEscape = (e: KeyboardEvent) => {
      if (e.key === 'Escape') onClose();
    };
    window.addEventListener('keydown', handleEscape);
    return () => window.removeEventListener('keydown', handleEscape);
  }, [onClose]);

  return (
    <div
      className="fixed inset-0 z-50 flex items-center justify-center p-4 bg-slate-900/50 backdrop-blur-sm fade-in"
      onClick={onClose}
    >
      <div
        role="dialog"
        aria-modal="true"
        aria-label="Over Zwemsterdam"
        className="bg-white rounded-2xl shadow-2xl max-w-lg w-full max-h-[90vh] overflow-y-auto"
        onClick={e => e.stopPropagation()}
      >
        <div className="sticky top-0 bg-white p-5 pb-4 border-b border-slate-200 z-10">
          <div className="flex items-start justify-between gap-4">
            <div className="flex items-center gap-3">
              <div className="p-2 bg-sky-100 rounded-xl">
                <Info size={22} className="text-[#0077B6]" />
              </div>
              <div>
                <h2 className="text-xl font-black text-slate-900">Over Zwemsterdam</h2>
                <p className="text-xs text-slate-500">Data &amp; Bronnen</p>
              </div>
            </div>
            <button type="button" onClick={onClose} className="p-1.5 rounded-full hover:bg-slate-100 text-slate-500 hover:text-slate-800 transition-colors" aria-label="Sluiten">
              <X size={20} />
            </button>
          </div>
        </div>

        <div className="p-5 space-y-5">
          {metadata && (
            <div className="p-4 bg-cyan-50 border border-cyan-200/80 rounded-xl">
              <div className="flex items-center gap-2 mb-1">
                <Database size={16} className="text-[#0891B2]" />
                <span className="font-bold text-sm text-[#0891B2]">Laatste update</span>
              </div>
              <p className="text-base font-bold text-slate-900">{formatLastUpdated(metadata.lastUpdated)}</p>
              <p className="text-xs text-slate-600 mt-0.5">
                {metadata.totalSessions} zwemtijden van {metadata.pools.length} actieve zwembaden (van {ALL_KNOWN_POOLS.length} ondersteunde zwembaden)
              </p>
            </div>
          )}

          <div>
            <h3 className="font-bold text-base mb-2.5 flex items-center gap-2 text-slate-900">
              <ExternalLink size={16} className="text-[#C8102E]" />
              Databronnen
            </h3>
            <div className="space-y-2.5">
              {metadata?.dataSources.map((source, idx) => {
                const sourcePools = Array.isArray(source.pools) ? source.pools : [source.pools];
                return (
                  <div key={idx} className="p-3.5 border border-slate-200 rounded-xl hover:bg-slate-50 transition-colors">
                    <div className="flex items-start justify-between gap-2">
                      <div>
                        <h4 className="font-bold text-sm text-slate-900">{source.name}</h4>
                        <p className="text-xs text-slate-500">{source.description}</p>
                        <div className="flex flex-wrap gap-1 mt-2">
                          {sourcePools.map(pool => (
                            <span key={pool} className="px-2 py-0.5 rounded-full bg-slate-100 text-slate-700 text-[11px] font-medium">{pool}</span>
                          ))}
                        </div>
                      </div>
                      <a
                        href={source.url}
                        target="_blank"
                        rel="noopener noreferrer"
                        className="p-1.5 rounded-lg text-slate-400 hover:text-[#0077B6] hover:bg-sky-50 flex-shrink-0 transition-colors"
                        title={`Bezoek ${source.name}`}
                      >
                        <ExternalLink size={14} />
                      </a>
                    </div>
                  </div>
                );
              })}
            </div>
          </div>

          <div className="p-4 bg-amber-50 border border-amber-200/80 rounded-xl">
            <div className="flex items-start gap-3">
              <AlertTriangle size={20} className="text-amber-600 flex-shrink-0 mt-0.5" />
              <div>
                <h4 className="font-bold text-sm text-amber-900 mb-1">Belangrijke disclaimer</h4>
                <p className="text-xs text-amber-950/80 leading-relaxed">
                  Zwemsterdam is een onofficieel hulpmiddel dat openbare data van diverse zwembaden verzamelt.{' '}
                  <strong className="text-amber-950">Dit is geen officiële bron.</strong> Zwemtijden kunnen wijzigen zonder waarschuwing.
                  Controleer altijd de officiële website van het zwembad voordat je gaat zwemmen.
                </p>
              </div>
            </div>
          </div>

          <div>
            <h4 className="font-bold text-sm mb-2">Snelle links naar officiële websites</h4>
            <div className="grid grid-cols-2 gap-1.5">
              {Object.entries(POOL_WEBSITES).map(([pool, url]) => (
                <a
                  key={pool}
                  href={url}
                  target="_blank"
                  rel="noopener noreferrer"
                  className="text-xs text-[#0077B6] hover:underline flex items-center gap-1 p-1.5 hover:bg-slate-100 rounded-lg transition-colors truncate"
                >
                  <ExternalLink size={11} className="flex-shrink-0" />
                  <span className="truncate">{pool}</span>
                </a>
              ))}
            </div>
          </div>

          <div className="pt-4 border-t border-base-300">
            <div className="flex flex-col sm:flex-row items-start sm:items-center justify-between gap-3">
              <div>
                <p className="text-xs text-base-content/60">Gemaakt door</p>
                <p className="font-bold text-sm">Fabio Votta</p>
                <p className="text-xs text-base-content/50">Postdoc @ University of Amsterdam</p>
              </div>
              <div className="flex gap-1">
                <a href="https://favstats.eu/" target="_blank" rel="noopener noreferrer" className="btn btn-ghost btn-sm btn-circle" title="Website">
                  <Globe size={16} />
                </a>
                <a href="https://github.com/favstats/zwemsterdam" target="_blank" rel="noopener noreferrer" className="btn btn-ghost btn-sm btn-circle" title="GitHub Repo">
                  <Github size={16} />
                </a>
                <a href="https://www.linkedin.com/in/dr-fabio-votta-81a862131/" target="_blank" rel="noopener noreferrer" className="btn btn-ghost btn-sm btn-circle text-blue-700" title="LinkedIn">
                  <Linkedin size={16} />
                </a>
                <a href="https://bsky.app/profile/favstats.eu" target="_blank" rel="noopener noreferrer" className="btn btn-ghost btn-sm btn-circle text-sky-500" title="Bluesky">
                  <BlueskyIcon size={16} />
                </a>
              </div>
            </div>
            <p className="text-xs text-base-content/60 mt-3.5 flex items-center gap-1">
              <Heart size={13} className="text-red-400" />
              Vind je Zwemsterdam handig? Overweeg een kleine donatie!
            </p>
            <div className="flex gap-2 mt-2">
              <a href="https://www.buymeacoffee.com/favstats" target="_blank" rel="noopener noreferrer" className="btn btn-warning btn-sm gap-2">
                <Coffee size={16} />
                Buy me a coffee
              </a>
              <a
                href="https://paypal.me/FVotta"
                target="_blank"
                rel="noopener noreferrer"
                className="btn btn-outline btn-sm gap-2 text-blue-600 border-blue-400 hover:bg-blue-600 hover:text-white hover:border-blue-600"
              >
                <Wallet size={16} />
                PayPal
              </a>
            </div>
          </div>
        </div>
      </div>
    </div>
  );
};

// ============================================================================
// Closed Pools Strip (shown cleanly beneath Gantt/Calendar when some pools are closed)
// ============================================================================

const ClosedPoolsStrip: React.FC<{ closedSessions: SwimmingSession[] }> = ({ closedSessions }) => {
  const uniqueByPool = useMemo(() => {
    const map = new Map<string, SwimmingSession>();
    closedSessions.forEach(s => {
      if (!map.has(s.bad)) map.set(s.bad, s);
    });
    return Array.from(map.values()).sort((a, b) => a.bad.localeCompare(b.bad, 'nl'));
  }, [closedSessions]);

  if (uniqueByPool.length === 0) return null;

  return (
    <div className="mt-3 bg-white border border-slate-200 rounded-xl px-4 py-3 text-xs shadow-sm">
      <div className="flex flex-wrap items-center gap-2">
        <span className="font-bold text-slate-600">Gesloten op deze dag:</span>
        {uniqueByPool.map(session => (
          <a
            key={session.bad}
            href={getPoolWebsite(session.bad, session.website)}
            target="_blank"
            rel="noopener noreferrer"
            className="inline-flex items-center gap-1.5 px-2.5 py-1 rounded-full bg-slate-100 text-slate-700 border border-slate-200/80 hover:bg-slate-200 transition-colors"
            title={session.extra || session.activity}
          >
            <span className="w-2 h-2 rounded-full opacity-75" style={{ backgroundColor: getPoolColor(session.bad) }} />
            <span className="font-medium">{session.bad}</span>
          </a>
        ))}
      </div>
    </div>
  );
};

// ============================================================================
// Gantt (Timeline) View Component - Unified scroll + accurate Now line
// ============================================================================

interface GanttViewProps {
  data: SwimmingSession[];
  closedSessions: SwimmingSession[];
  selectedDay: string;
  onSessionClick: (session: SwimmingSession, color: string) => void;
}

const GanttView: React.FC<GanttViewProps> = ({ data, closedSessions, selectedDay, onSessionClick }) => {
  const deduplicatedData = useMemo(
    () => deduplicateSessions(data).filter(session => !isClosedActivity(session.activity)),
    [data]
  );
  const pools = useMemo(() => Array.from(new Set(deduplicatedData.map(d => d.bad))).sort((a, b) => a.localeCompare(b, 'nl')), [deduplicatedData]);
  const [tooltip, setTooltip] = useState<{ session: SwimmingSession; x: number; y: number; color: string } | null>(null);

  const currentTime = useCurrentTime();
  const todayISO = formatDateISO(new Date());
  const showNowLine =
    (selectedDay === 'Today' || selectedDay === todayISO) &&
    currentTime >= MIN_TIME &&
    currentTime <= MAX_TIME;
  const nowPercent = ((currentTime - MIN_TIME) / TIME_RANGE) * 100;

  const uniqueDates = useMemo(() => new Set(deduplicatedData.map(d => d.date || d.dag)), [deduplicatedData]);
  const isSingleDay = uniqueDates.size <= 1;

  const assignRows = (sessions: SwimmingSession[]): Map<number, number> => {
    const rowMap = new Map<number, number>();
    const EPSILON = 0.02;

    const sortedSessions = [...sessions].sort((a, b) => {
      const dateA = a.date || a.dag;
      const dateB = b.date || b.dag;
      if (dateA !== dateB) return dateA.localeCompare(dateB);
      return a.start - b.start || a.end - b.end;
    });

    const rowEndTimes: { date: string; endTime: number }[] = [];

    sortedSessions.forEach(session => {
      const sessionDate = session.date || session.dag;
      let assignedRow = rowEndTimes.findIndex(
        slot => slot.date === sessionDate && slot.endTime <= session.start + EPSILON
      );

      if (assignedRow === -1) {
        assignedRow = rowEndTimes.length;
        rowEndTimes.push({ date: sessionDate, endTime: session.end });
      } else {
        rowEndTimes[assignedRow] = { date: sessionDate, endTime: session.end };
      }

      rowMap.set(session.id, assignedRow);
    });

    return rowMap;
  };

  const clampTime = (t: number) => Math.max(MIN_TIME, Math.min(MAX_TIME, t));
  const getBarPosition = (start: number) => ((clampTime(start) - MIN_TIME) / TIME_RANGE) * 100;
  const getBarWidth = (start: number, end: number) => {
    const s = clampTime(start);
    const e = clampTime(end);
    return Math.max(((e - s) / TIME_RANGE) * 100, 2.8);
  };

  const hourMarkers = [6, 8, 10, 12, 14, 16, 18, 20, 22];

  if (pools.length === 0) return null;

  return (
    <>
      <div className="bg-white rounded-2xl shadow-lg overflow-hidden border border-slate-200">
        {/* Single horizontal scroll container keeps sticky header, pool rows, and Now indicator 100% aligned */}
        <div className="gantt-scroll overflow-x-auto">
          <div className="min-w-[920px]">
            {/* Time Header Row */}
            <div className="flex border-b-2 border-sky-100 bg-slate-50">
              <div className="w-40 md:w-48 flex-shrink-0 px-3.5 py-3 bg-slate-100 font-bold text-xs uppercase tracking-wide text-slate-600 flex items-center sticky left-0 z-20 border-r border-slate-200">
                <Waves size={15} className="mr-2 text-[#0077B6] flex-shrink-0" />
                Zwembad
              </div>

              <div className="flex-1 relative h-12 bg-gradient-to-b from-slate-100/80 to-slate-50">
                {hourMarkers.map((hour, index) => {
                  const isFirst = index === 0;
                  const pct = ((hour - MIN_TIME) / TIME_RANGE) * 100;
                  return (
                    <div
                      key={hour}
                      className="absolute top-0 bottom-0 flex flex-col items-center justify-center"
                      style={{
                        left: `${pct}%`,
                        transform: isFirst ? 'translateX(4px)' : 'translateX(-50%)',
                      }}
                    >
                      <span className="text-xs font-bold text-[#0077B6] bg-white px-2 py-0.5 rounded-md border border-slate-200/80 shadow-sm whitespace-nowrap">
                        {hour}:00
                      </span>
                    </div>
                  );
                })}

                {showNowLine && (
                  <div
                    className="absolute top-1.5 z-30 -translate-x-1/2 pointer-events-none"
                    style={{ left: `${nowPercent}%` }}
                  >
                    <span className="bg-[#C8102E] text-white text-[11px] font-bold px-2 py-0.5 rounded-full whitespace-nowrap shadow-md">
                      Nu {formatTime(currentTime)}
                    </span>
                  </div>
                )}
              </div>
            </div>

            {/* Pool Rows */}
            <div className="relative">
              {pools.map((pool, poolIdx) => {
                const poolSessions = deduplicatedData.filter(d => d.bad === pool);
                if (poolSessions.length === 0) return null;

                const rowMap = assignRows(poolSessions);
                const maxRows = Math.max(...Array.from(rowMap.values()), 0) + 1;
                const barHeight = 42;
                const rowSpacing = 6;
                const rowHeight = maxRows * (barHeight + rowSpacing) + 18;
                const poolColor = getPoolColor(pool, poolIdx);

                return (
                  <div
                    key={pool}
                    className="flex border-b border-slate-100 last:border-0 hover:bg-sky-50/40 transition-colors"
                  >
                    {/* Sticky Pool Name */}
                    <div
                      className="w-40 md:w-48 flex-shrink-0 px-3.5 py-3 font-bold text-xs sm:text-sm flex items-start gap-2 sticky left-0 bg-white z-10 border-r border-slate-200/90"
                      style={{ minHeight: `${rowHeight}px` }}
                    >
                      <span
                        className="w-2.5 h-2.5 rounded-full flex-shrink-0 mt-1"
                        style={{ backgroundColor: poolColor }}
                      />
                      <span className="leading-snug text-slate-800">{pool}</span>
                    </div>

                    {/* Timeline Track */}
                    <div className="flex-1 relative" style={{ height: `${rowHeight}px` }}>
                      {hourMarkers.map(hour => (
                        <div
                          key={hour}
                          className="absolute top-0 bottom-0 w-px bg-slate-100"
                          style={{ left: `${((hour - MIN_TIME) / TIME_RANGE) * 100}%` }}
                        />
                      ))}

                      {showNowLine && (
                        <div
                          className="absolute top-0 bottom-0 w-0.5 bg-[#C8102E]/85 now-indicator z-20 pointer-events-none"
                          style={{ left: `${nowPercent}%` }}
                        />
                      )}

                      {poolSessions.map(session => {
                        const left = getBarPosition(session.start);
                        const width = getBarWidth(session.start, session.end);
                        const row = rowMap.get(session.id) || 0;
                        const top = row * (barHeight + rowSpacing) + 9;
                        const isNow = isSessionNow(session);
                        const category = getActivityCategory(session.activity);
                        const hasNote = hasImportantNote(session);
                        const isOther = category === 'other';

                        let color = isSingleDay
                          ? poolColor
                          : (DAY_COLORS[session.dag] || poolColor);
                        if (isOther) color = '#94A3B8';

                        const isNarrow = width < 8.5;
                        const isVeryNarrow = width < 4.5;
                        const showActivityInline = width >= 11;
                        const timeLabel = isVeryNarrow
                          ? formatTime(session.start)
                          : isNarrow
                            ? `${formatCompactTime(session.start)}-${formatCompactTime(session.end)}`
                            : `${formatTime(session.start)}-${formatTime(session.end)}`;

                        return (
                          <button
                            key={session.id}
                            type="button"
                            className={`session-bar absolute rounded-lg flex flex-col justify-center text-left text-white cursor-pointer border overflow-hidden ${
                              isNarrow ? 'px-1' : 'px-2'
                            } ${
                              isNow ? 'ring-2 ring-emerald-500 ring-offset-1 z-10' : ''
                            } ${isOther ? 'border-dashed border-slate-400' : 'border-white/25'}`}
                            style={{
                              left: `calc(${left}% + 1px)`,
                              width: `calc(${width}% - 2px)`,
                              top: `${top}px`,
                              height: `${barHeight}px`,
                              backgroundColor: color,
                            }}
                            onMouseEnter={e => {
                              const rect = e.currentTarget.getBoundingClientRect();
                              setTooltip({
                                session,
                                x: rect.left + rect.width / 2,
                                y: rect.bottom,
                                color,
                              });
                            }}
                            onMouseLeave={() => setTooltip(null)}
                            onClick={() => {
                              setTooltip(null);
                              onSessionClick(session, color);
                            }}
                          >
                            <div className="flex items-center justify-center w-full gap-0.5 leading-tight">
                              {!isSingleDay && !isNarrow && (
                                <span className="text-[10px] opacity-85 font-semibold flex-shrink-0 mr-0.5">
                                  {DAY_ABBREVIATIONS[session.dag]}
                                </span>
                              )}
                              <span className={`${isNarrow ? 'text-[10px]' : 'text-[11px]'} font-bold whitespace-nowrap drop-shadow-sm`}>
                                {timeLabel}
                              </span>
                              {hasNote && !isVeryNarrow && (
                                <span className="text-amber-200 font-black text-xs flex-shrink-0" title={session.extra}>
                                  *
                                </span>
                              )}
                            </div>
                            {showActivityInline && (
                              <span className="text-[10px] text-white/90 truncate w-full text-center leading-tight">
                                {session.activity}
                              </span>
                            )}
                          </button>
                        );
                      })}
                    </div>
                  </div>
                );
              })}
            </div>
            {/* Mirrored compact bottom hour axis when many pools are listed */}
            {pools.length >= 6 && (
              <div className="flex border-t border-slate-200 bg-slate-50">
                <div className="w-40 md:w-48 flex-shrink-0 px-3.5 py-2 bg-slate-100 font-bold text-[11px] uppercase tracking-wide text-slate-500 flex items-center sticky left-0 z-20 border-r border-slate-200">
                  Tijd
                </div>
                <div className="flex-1 relative h-9 bg-slate-50">
                  {hourMarkers.map((hour, index) => {
                    const isFirst = index === 0;
                    const pct = ((hour - MIN_TIME) / TIME_RANGE) * 100;
                    return (
                      <div
                        key={`bottom-${hour}`}
                        className="absolute top-0 bottom-0 flex items-center justify-center"
                        style={{
                          left: `${pct}%`,
                          transform: isFirst ? 'translateX(4px)' : 'translateX(-50%)',
                        }}
                      >
                        <span className="text-[11px] font-semibold text-slate-500 whitespace-nowrap">
                          {hour}:00
                        </span>
                      </div>
                    );
                  })}
                  {showNowLine && (
                    <div
                      className="absolute top-0 bottom-0 w-0.5 bg-[#C8102E]/75 pointer-events-none"
                      style={{ left: `${nowPercent}%` }}
                    />
                  )}
                </div>
              </div>
            )}
          </div>
        </div>

        {/* Legend */}
        <div className="px-4 py-3 bg-slate-50 border-t border-slate-200 flex flex-wrap items-center justify-between gap-3 text-xs">
          {isSingleDay ? (
            <div className="flex flex-wrap items-center gap-3">
              <span className="text-slate-500 font-semibold">Legenda:</span>
              <span className="inline-flex items-center gap-1.5 text-slate-600">
                <span className="w-3 h-3 rounded bg-emerald-500 ring-2 ring-emerald-300" />
                Nu open
              </span>
              <span className="inline-flex items-center gap-1.5 text-slate-600">
                <span className="w-3 h-3 rounded bg-slate-400 border border-dashed border-slate-500" />
                Wellness / overig
              </span>
              <span className="inline-flex items-center gap-1 text-slate-600">
                <span className="text-amber-600 font-black">*</span>
                Bijzonderheid / let op
              </span>
            </div>
          ) : (
            <div className="flex flex-wrap items-center gap-3">
              <span className="text-slate-500 font-semibold">Dagen:</span>
              {Object.entries(DAY_COLORS).map(([day, color]) => (
                <div key={day} className="flex items-center gap-1.5">
                  <div className="w-3 h-3 rounded-sm shadow-sm" style={{ backgroundColor: color }} />
                  <span className="text-slate-700 font-medium">{DAY_ABBREVIATIONS[day]}</span>
                </div>
              ))}
            </div>
          )}
          <span className="text-[11px] text-slate-400">Klik op een blok voor meer info</span>
        </div>
      </div>

      <ClosedPoolsStrip closedSessions={closedSessions} />

      {tooltip && (
        <Tooltip
          session={tooltip.session}
          x={tooltip.x}
          y={tooltip.y}
          poolColor={tooltip.color}
        />
      )}
    </>
  );
};

// ============================================================================
// Calendar View Component
// ============================================================================

interface CalendarViewProps {
  data: SwimmingSession[];
  closedSessions: SwimmingSession[];
  selectedDay: string;
  onSessionClick: (session: SwimmingSession, color: string) => void;
}

const CalendarView: React.FC<CalendarViewProps> = ({ data, closedSessions, selectedDay, onSessionClick }) => {
  const deduplicatedData = useMemo(
    () => deduplicateSessions(data).filter(session => !isClosedActivity(session.activity)),
    [data]
  );
  const pools = useMemo(
    () => Array.from(new Set(deduplicatedData.map(d => d.bad))).sort((a, b) => a.localeCompare(b, 'nl')),
    [deduplicatedData]
  );

  const hourSlots = Array.from({ length: Math.ceil(MAX_TIME) - MIN_TIME }, (_, i) => MIN_TIME + i);
  const currentTime = useCurrentTime();
  const todayISO = formatDateISO(new Date());
  const showNowLine =
    (selectedDay === 'Today' || selectedDay === todayISO) &&
    currentTime >= MIN_TIME &&
    currentTime < MAX_TIME;

  const HOUR_HEIGHT = 58;

  const getSessionLayout = (pool: string) => {
    const poolSessions = deduplicatedData.filter(s => s.bad === pool);
    const layout = new Map<number, { column: number; totalColumns: number }>();
    const sorted = [...poolSessions].sort((a, b) => a.start - b.start);

    sorted.forEach(session => {
      const overlapping = sorted.filter(
        s => s.id !== session.id && s.start < session.end && s.end > session.start
      );
      const usedColumns = new Set<number>();
      overlapping.forEach(s => {
        const sLayout = layout.get(s.id);
        if (sLayout) usedColumns.add(sLayout.column);
      });

      let column = 0;
      while (usedColumns.has(column)) column++;

      const totalColumns = Math.max(
        column + 1,
        ...overlapping.map(s => layout.get(s.id)?.totalColumns ?? 1)
      );

      layout.set(session.id, { column, totalColumns });

      overlapping.forEach(s => {
        const l = layout.get(s.id);
        if (l && l.totalColumns < totalColumns) {
          layout.set(s.id, { ...l, totalColumns });
        }
      });
    });

    return layout;
  };

  const [scrollMetrics, setScrollMetrics] = useState({ left: 0, maxScroll: 0, scrollWidth: 0, clientWidth: 0 });
  const scrollContainerRef = useRef<HTMLDivElement>(null);
  const headerScrollRef = useRef<HTMLDivElement>(null);

  const syncMetrics = useCallback(() => {
    const el = scrollContainerRef.current;
    if (!el) return;
    setScrollMetrics({
      left: el.scrollLeft,
      maxScroll: Math.max(0, el.scrollWidth - el.clientWidth),
      scrollWidth: el.scrollWidth,
      clientWidth: el.clientWidth,
    });
  }, []);

  useEffect(() => {
    syncMetrics();
    window.addEventListener('resize', syncMetrics);
    return () => window.removeEventListener('resize', syncMetrics);
  }, [syncMetrics, pools.length]);

  const handleScroll = (e: React.UIEvent<HTMLDivElement>) => {
    const target = e.currentTarget;
    if (headerScrollRef.current) {
      headerScrollRef.current.scrollLeft = target.scrollLeft;
    }
    setScrollMetrics({
      left: target.scrollLeft,
      maxScroll: Math.max(0, target.scrollWidth - target.clientWidth),
      scrollWidth: target.scrollWidth,
      clientWidth: target.clientWidth,
    });
  };

  const scrollToDirection = (direction: 'left' | 'right') => {
    const el = scrollContainerRef.current;
    if (!el) return;
    const scrollAmount = Math.max(240, Math.floor(el.clientWidth * 0.55));
    const newScroll = direction === 'left' ? el.scrollLeft - scrollAmount : el.scrollLeft + scrollAmount;
    el.scrollTo({ left: newScroll, behavior: 'smooth' });
  };

  if (pools.length === 0) return null;

  const showLeftArrow = scrollMetrics.left > 10;
  const showRightArrow = scrollMetrics.maxScroll > 0 && scrollMetrics.left < scrollMetrics.maxScroll - 10;
  const hasHorizontalOverflow = scrollMetrics.maxScroll > 10;
  const columnWidth = pools.length > 0 && scrollMetrics.scrollWidth > 0 ? scrollMetrics.scrollWidth / pools.length : 0;

  return (
    <>
      <div className="bg-white rounded-2xl shadow-lg overflow-hidden border border-slate-200 relative">
        {showLeftArrow && (
          <button
            type="button"
            onClick={() => scrollToDirection('left')}
            className="absolute left-[4.25rem] top-1/2 -translate-y-1/2 z-30 bg-white/95 border border-slate-200 text-slate-700 shadow-lg rounded-full p-2.5 hover:bg-sky-50 hover:text-[#0077B6] transition-all"
            aria-label="Scroll links"
            title="Scroll naar links"
          >
            <ChevronUp className="rotate-[-90deg]" size={18} />
          </button>
        )}

        {showRightArrow && (
          <button
            type="button"
            onClick={() => scrollToDirection('right')}
            className="absolute right-2.5 top-1/2 -translate-y-1/2 z-30 bg-white/95 border border-slate-200 text-slate-700 shadow-lg rounded-full p-2.5 hover:bg-sky-50 hover:text-[#0077B6] transition-all"
            aria-label="Scroll rechts"
            title="Scroll naar rechts"
          >
            <ChevronDown className="rotate-[-90deg]" size={18} />
          </button>
        )}

        {/* Header */}
        <div className="sticky top-0 z-20 bg-white border-b-2 border-sky-100">
          <div className="flex">
            <div className="w-16 flex-shrink-0 p-3 bg-slate-100 font-bold text-xs text-slate-600 border-r border-slate-200">
              Tijd
            </div>
            <div ref={headerScrollRef} className="flex flex-1 overflow-x-hidden">
              {pools.map((pool, idx) => (
                <div
                  key={pool}
                  className="flex-shrink-0 w-[calc((100vw-88px)/2)] sm:w-[calc((100vw-88px)/3)] md:flex-1 md:min-w-[130px] p-2 sm:p-3 font-bold text-center border-l border-slate-200"
                  style={{ backgroundColor: `${getPoolColor(pool, idx)}12` }}
                >
                  <div
                    className="w-2.5 h-2.5 rounded-full mx-auto mb-1"
                    style={{ backgroundColor: getPoolColor(pool, idx) }}
                  />
                  <span className="text-[11px] sm:text-xs leading-tight line-clamp-2 text-slate-800">{pool}</span>
                </div>
              ))}
            </div>
          </div>

          {hasHorizontalOverflow && pools.length > 2 && (
            <div className="flex items-center justify-center gap-2 py-2 px-3 bg-slate-50 border-t border-slate-200">
              <button
                type="button"
                onClick={() => scrollToDirection('left')}
                className={`p-1 rounded-full transition-all ${showLeftArrow ? 'text-[#0077B6] hover:bg-sky-100' : 'text-slate-300 cursor-default'}`}
                disabled={!showLeftArrow}
                aria-label="Vorige zwembaden"
              >
                <ChevronUp className="rotate-[-90deg]" size={15} />
              </button>

              <div className="flex gap-1.5 flex-wrap justify-center">
                {pools.map((pool, idx) => {
                  const colStart = idx * columnWidth;
                  const colEnd = colStart + columnWidth;
                  const isVisible =
                    columnWidth > 0 &&
                    colEnd > scrollMetrics.left + 10 &&
                    colStart < scrollMetrics.left + scrollMetrics.clientWidth - 10;

                  return (
                    <button
                      key={pool}
                      type="button"
                      onClick={() => {
                        if (scrollContainerRef.current && columnWidth > 0) {
                          scrollContainerRef.current.scrollTo({ left: colStart, behavior: 'smooth' });
                        }
                      }}
                      className={`w-2.5 h-2.5 rounded-full transition-all ${isVisible ? 'scale-110 ring-2 ring-[#0077B6]/40' : 'opacity-35 hover:opacity-75'}`}
                      style={{ backgroundColor: getPoolColor(pool, idx) }}
                      title={pool}
                      aria-label={`Ga naar ${pool}`}
                    />
                  );
                })}
              </div>

              <button
                type="button"
                onClick={() => scrollToDirection('right')}
                className={`p-1 rounded-full transition-all ${showRightArrow ? 'text-[#0077B6] hover:bg-sky-100' : 'text-slate-300 cursor-default'}`}
                disabled={!showRightArrow}
                aria-label="Volgende zwembaden"
              >
                <ChevronDown className="rotate-[-90deg]" size={15} />
              </button>
            </div>
          )}
        </div>

        {/* Time grid */}
        <div className="flex">
          <div className="w-16 flex-shrink-0 relative bg-slate-50">
            {showNowLine && (
              <div
                className="absolute left-0 right-0 h-0.5 bg-[#C8102E] z-20"
                style={{ top: `${(currentTime - MIN_TIME) * HOUR_HEIGHT}px` }}
              >
                <div className="absolute left-1 -top-2.5 bg-[#C8102E] text-white text-[10px] font-bold px-1.5 py-0.5 rounded-full shadow-md whitespace-nowrap">
                  {formatTime(currentTime)}
                </div>
              </div>
            )}
            {hourSlots.map(hour => (
              <div
                key={hour}
                className="border-b border-slate-200 last:border-0 p-2 text-xs font-bold text-slate-500 bg-slate-50 border-r border-slate-200"
                style={{ height: `${HOUR_HEIGHT}px` }}
              >
                {hour}:00
              </div>
            ))}
          </div>

          <div
            ref={scrollContainerRef}
            onScroll={handleScroll}
            className="flex flex-1 overflow-x-auto scroll-smooth snap-x snap-mandatory md:snap-none calendar-scroll"
          >
            {pools.map((pool, poolIdx) => {
              const poolColor = getPoolColor(pool, poolIdx);
              const poolSessions = deduplicatedData.filter(s => s.bad === pool);
              const layout = getSessionLayout(pool);

              return (
                <div
                  key={pool}
                  className="flex-shrink-0 w-[calc((100vw-88px)/2)] sm:w-[calc((100vw-88px)/3)] md:flex-1 md:w-auto md:min-w-[130px] border-l border-slate-200 relative snap-start"
                  style={{ height: `${hourSlots.length * HOUR_HEIGHT}px` }}
                >
                  {hourSlots.map(hour => (
                    <div
                      key={hour}
                      className="absolute left-0 right-0 border-b border-slate-100"
                      style={{ top: `${(hour - MIN_TIME) * HOUR_HEIGHT}px`, height: `${HOUR_HEIGHT}px` }}
                    />
                  ))}

                  {showNowLine && (
                    <div
                      className="absolute left-0 right-0 h-0.5 bg-[#C8102E]/85 z-20"
                      style={{ top: `${(currentTime - MIN_TIME) * HOUR_HEIGHT}px` }}
                    />
                  )}

                  {poolSessions.map(session => {
                    const sessionLayout = layout.get(session.id) || { column: 0, totalColumns: 1 };
                    const isNow = isSessionNow(session);
                    const isOther = getActivityCategory(session.activity) === 'other';
                    const hasNote = hasImportantNote(session);
                    const bgColor = isOther ? '#94A3B8' : poolColor;

                    const topPosition = Math.max(0, (session.start - MIN_TIME) * HOUR_HEIGHT);
                    const height = Math.max((session.end - session.start) * HOUR_HEIGHT - 2, 18);
                    const widthPercent = 100 / sessionLayout.totalColumns;
                    const leftPercent = sessionLayout.column * widthPercent;

                    return (
                      <button
                        key={session.id}
                        type="button"
                        className={`absolute rounded-lg text-left text-white text-xs cursor-pointer hover:z-30 hover:scale-[1.02] active:scale-[0.98] transition-transform shadow-sm ${
                          isNow ? 'ring-2 ring-emerald-500 ring-offset-1 z-10' : ''
                        } ${isOther ? 'border border-dashed border-slate-400' : 'border border-white/25'}`}
                        style={{
                          top: `${topPosition}px`,
                          height: `${height}px`,
                          left: `calc(${leftPercent}% + 2px)`,
                          width: `calc(${widthPercent}% - 4px)`,
                          backgroundColor: bgColor,
                        }}
                        onClick={() => onSessionClick(session, bgColor)}
                      >
                        <div className="p-1.5 h-full flex flex-col overflow-hidden">
                          <div className="font-bold flex items-center gap-1 flex-shrink-0 text-[11px] leading-tight">
                            <span>{formatTime(session.start)}-{formatTime(session.end)}</span>
                            {hasNote && <span className="text-amber-200">*</span>}
                          </div>
                          {height > 34 && (
                            <div className="opacity-90 truncate text-[10px] mt-0.5 leading-tight">
                              {session.activity}
                            </div>
                          )}
                        </div>
                      </button>
                    );
                  })}
                </div>
              );
            })}
          </div>
        </div>
      </div>

      <ClosedPoolsStrip closedSessions={closedSessions} />
    </>
  );
};

// ============================================================================
// List View Component
// ============================================================================

interface ListViewProps {
  data: SwimmingSession[];
  onSessionClick: (session: SwimmingSession, color: string) => void;
}

const ListView: React.FC<ListViewProps> = ({ data, onSessionClick }) => {
  const sortedData = useMemo(() => {
    const deduped = deduplicateSessions(data);
    return [...deduped].sort((a, b) => {
      const aClosed = isClosedActivity(a.activity) ? 1 : 0;
      const bClosed = isClosedActivity(b.activity) ? 1 : 0;
      if (aClosed !== bClosed) return aClosed - bClosed;
      const dateCmp = (a.date || '').localeCompare(b.date || '');
      if (dateCmp !== 0) return dateCmp;
      return a.start - b.start;
    });
  }, [data]);

  return (
    <div className="grid grid-cols-1 gap-3.5 md:grid-cols-2 lg:grid-cols-3 stagger-children">
      {sortedData.map((session, idx) => {
        const isNow = isSessionNow(session);
        const category = getActivityCategory(session.activity);
        const isClosed = category === 'closed';
        const isOther = category === 'other';
        const hasNote = hasImportantNote(session);

        let poolColor = getPoolColor(session.bad, idx);
        if (isClosed) poolColor = '#64748B';
        else if (isOther) poolColor = '#94A3B8';

        return (
          <div
            key={session.id}
            className={`bg-white rounded-2xl shadow-md hover:shadow-xl transition-all border border-slate-200 border-l-4 cursor-pointer active:scale-[0.99] ${
              isNow ? 'ring-2 ring-emerald-500' : ''
            } ${isClosed ? 'opacity-75' : ''} ${isOther ? 'border-dashed' : ''}`}
            style={{ borderLeftColor: poolColor }}
            onClick={() => onSessionClick(session, poolColor)}
          >
            <div className="p-4 flex flex-col gap-2">
              <div className="flex justify-between items-start gap-2">
                <h2 className="text-base font-bold text-slate-900 flex items-center gap-1.5 leading-snug">
                  {session.bad}
                  <a
                    href={getPoolMapLink(session.bad)}
                    target="_blank"
                    rel="noopener noreferrer"
                    onClick={e => e.stopPropagation()}
                    className="text-slate-400 hover:text-[#C8102E] transition-colors"
                    title="Open in Google Maps"
                  >
                    <MapPin size={14} />
                  </a>
                </h2>
                <div className="flex gap-1 flex-wrap justify-end flex-shrink-0">
                  {isClosed && <span className="px-2 py-0.5 rounded-full bg-slate-100 text-slate-600 text-[11px] font-semibold">Gesloten</span>}
                  {isOther && <span className="px-2 py-0.5 rounded-full bg-slate-100 text-slate-600 text-[11px] font-semibold">Overig</span>}
                  {isNow && <span className="px-2 py-0.5 rounded-full bg-emerald-600 text-white text-[11px] font-bold nu-open-badge">Nu open</span>}
                  <span className="px-2 py-0.5 rounded-full bg-slate-100 text-slate-600 text-[11px] font-semibold">
                    {session.date ? formatDateLabelFromISO(session.date) : DAY_ABBREVIATIONS[session.dag]}
                  </span>
                </div>
              </div>

              {!isClosed && (
                <div className="flex items-center gap-2 text-[#C8102E] font-bold text-sm">
                  <Clock size={15} />
                  <span>{formatTime(session.start)} - {formatTime(session.end)}</span>
                  {hasNote && <span className="text-amber-600">*</span>}
                </div>
              )}

              <div className="pt-2 border-t border-slate-100">
                <p className="font-semibold text-sm text-slate-800 flex items-center gap-1.5">
                  {isOther && <span className="text-slate-400">●</span>}
                  {session.activity}
                </p>
                <CrowdIndicator crowd={session.crowd} />
                {session.extra && (
                  <div className={`mt-2 text-xs p-2 rounded-lg ${hasNote ? 'bg-amber-50 border border-amber-200 text-amber-950' : 'bg-slate-50 text-slate-600 border border-slate-200/70'}`}>
                    {hasNote && <AlertTriangle size={12} className="inline mr-1 text-amber-600" />}
                    <span>{session.extra}</span>
                  </div>
                )}
              </div>

              <div className="mt-1 flex items-center justify-between text-xs">
                <span className="text-[#0891B2] font-semibold">Klik voor details →</span>
                <ExternalLink size={13} className="text-slate-400" />
              </div>
            </div>
          </div>
        );
      })}
    </div>
  );
};

// ============================================================================
// Empty / Holiday Closure State Component
// ============================================================================

interface EmptyStateProps {
  closedOutdoorPools: string[];
  closedDaySessions: SwimmingSession[];
  hasPoolFilter: boolean;
  isSpecificActivity: boolean;
  onlyOpenNow: boolean;
  canJumpTomorrow: boolean;
  onClearOpenNow: () => void;
  onJumpTomorrow: () => void;
  onShowAllActivities: () => void;
  onShowAllPools: () => void;
  onShowWholeWeek: () => void;
}

const EmptyState: React.FC<EmptyStateProps> = ({
  closedOutdoorPools,
  closedDaySessions,
  hasPoolFilter,
  isSpecificActivity,
  onlyOpenNow,
  canJumpTomorrow,
  onClearOpenNow,
  onJumpTomorrow,
  onShowAllActivities,
  onShowAllPools,
  onShowWholeWeek,
}) => {
  // Case 1: Only seasonally closed outdoor pools were selected
  if (closedOutdoorPools.length > 0 && closedDaySessions.length === 0) {
    const pool = closedOutdoorPools[0];
    const info = OUTDOOR_SEASONAL_POOLS[pool];
    const website = getPoolWebsite(pool);
    const domain = getDomainLabel(website);

    return (
      <div className="flex flex-col items-center justify-center p-10 text-center bg-white rounded-2xl shadow-lg border border-slate-200">
        <div className="bg-sky-100 p-5 rounded-full mb-4">
          <span className="text-4xl">❄️</span>
        </div>
        <h3 className="text-xl font-bold text-slate-900 mb-2">
          {closedOutdoorPools.length === 1
            ? `${pool} is buiten het seizoen gesloten`
            : 'Geselecteerde buitenbaden zijn gesloten'}
        </h3>
        <p className="text-sm text-slate-600 max-w-md mb-5">
          {closedOutdoorPools.length === 1 && info
            ? info.shortNote
            : 'Deze buitenbaden zijn alleen tijdens het zomerseizoen geopend.'}
        </p>
        <div className="flex flex-wrap justify-center gap-2">
          {closedOutdoorPools.length === 1 && website !== '#' && (
            <a href={website} target="_blank" rel="noopener noreferrer" className="inline-flex items-center gap-1.5 px-3.5 py-2 rounded-xl text-xs font-semibold bg-white text-slate-700 border border-slate-300 hover:bg-slate-50 transition-colors">
              <ExternalLink size={14} />
              Meer info op {domain}
            </a>
          )}
          {hasPoolFilter && (
            <button type="button" onClick={onShowAllPools} className="px-3.5 py-2 rounded-xl text-xs font-semibold bg-[#C8102E] hover:bg-[#a60d26] text-white shadow-sm transition-colors">
              Toon alle zwembaden
            </button>
          )}
        </div>
      </div>
    );
  }

  // Case 2: Holiday / closed day (e.g. Kerstdag, Nieuwjaarsdag)
  if (closedDaySessions.length > 0) {
    const uniqueClosed = Array.from(
      new Map(closedDaySessions.map(s => [s.bad, s])).values()
    ).sort((a, b) => a.bad.localeCompare(b.bad, 'nl'));

    return (
      <div className="flex flex-col items-center justify-center p-8 sm:p-10 text-center bg-white rounded-2xl shadow-lg border border-slate-200">
        <div className="bg-amber-100 p-4 rounded-full mb-3.5 text-amber-700">
          <Calendar size={34} />
        </div>
        <h3 className="text-xl font-bold text-slate-900 mb-1.5">Geen open sessies gevonden op deze dag</h3>
        <p className="text-sm text-slate-600 max-w-lg mb-5">
          Veel zwembaden zijn gesloten of hebben een aangepast feestdagenrooster voor deze filterselectie.
        </p>

        <div className="w-full max-w-xl grid grid-cols-1 sm:grid-cols-2 gap-2 text-left mb-6">
          {uniqueClosed.map(s => (
            <div key={s.bad} className="flex items-start gap-2 p-2.5 rounded-xl bg-slate-50 border border-slate-200/90 text-xs">
              <span className="w-2.5 h-2.5 rounded-full mt-1 flex-shrink-0" style={{ backgroundColor: getPoolColor(s.bad) }} />
              <div className="min-w-0">
                <p className="font-bold text-slate-800 truncate">{s.bad}</p>
                <p className="text-slate-500 truncate">{s.extra || s.activity}</p>
              </div>
            </div>
          ))}
        </div>

        <div className="flex flex-wrap justify-center gap-2">
          {canJumpTomorrow && (
            <button type="button" onClick={onJumpTomorrow} className="px-4 py-2 rounded-xl text-xs font-semibold bg-[#C8102E] hover:bg-[#a60d26] text-white shadow-sm transition-colors">
              Bekijk morgen
            </button>
          )}
          <button type="button" onClick={onShowWholeWeek} className="px-4 py-2 rounded-xl text-xs font-semibold bg-[#0077B6] hover:bg-[#005f92] text-white shadow-sm transition-colors">
            Bekijk hele week
          </button>
          {isSpecificActivity && (
            <button type="button" onClick={onShowAllActivities} className="px-4 py-2 rounded-xl text-xs font-semibold bg-white text-slate-700 border border-slate-300 hover:bg-slate-50 transition-colors">
              Alle activiteiten
            </button>
          )}
          {hasPoolFilter && (
            <button type="button" onClick={onShowAllPools} className="px-4 py-2 rounded-xl text-xs font-semibold bg-white text-slate-700 border border-slate-300 hover:bg-slate-50 transition-colors">
              Toon alle zwembaden
            </button>
          )}
        </div>
      </div>
    );
  }

  // Case 3: Generic no matching sessions
  return (
    <div className="flex flex-col items-center justify-center p-10 text-center bg-white rounded-2xl shadow-lg border border-slate-200">
      <div className="bg-sky-50 p-5 rounded-full mb-4">
        <Waves size={40} className="text-[#0077B6]" />
      </div>
      <h3 className="text-xl font-bold text-slate-900 mb-2">Geen zwemtijden gevonden</h3>
      <p className="text-sm text-slate-600 max-w-md mb-5">
        Er zijn geen sessies die overeenkomen met je huidige filters.
      </p>
      <div className="flex flex-wrap justify-center gap-2">
        {onlyOpenNow && (
          <button type="button" onClick={onClearOpenNow} className="px-4 py-2 rounded-xl text-xs font-semibold bg-[#C8102E] hover:bg-[#a60d26] text-white shadow-sm transition-colors">
            Toon hele dag
          </button>
        )}
        {canJumpTomorrow && (
          <button type="button" onClick={onJumpTomorrow} className="px-4 py-2 rounded-xl text-xs font-semibold bg-[#C8102E] hover:bg-[#a60d26] text-white shadow-sm transition-colors">
            Bekijk morgen
          </button>
        )}
        <button type="button" onClick={onShowWholeWeek} className="px-4 py-2 rounded-xl text-xs font-semibold bg-[#0077B6] hover:bg-[#005f92] text-white shadow-sm transition-colors">
          Hele week
        </button>
        {isSpecificActivity && (
          <button type="button" onClick={onShowAllActivities} className="px-4 py-2 rounded-xl text-xs font-semibold bg-white text-slate-700 border border-slate-300 hover:bg-slate-50 transition-colors">
            Alle activiteiten
          </button>
        )}
        {hasPoolFilter && (
          <button type="button" onClick={onShowAllPools} className="px-4 py-2 rounded-xl text-xs font-semibold bg-white text-slate-700 border border-slate-300 hover:bg-slate-50 transition-colors">
            Toon alle zwembaden
          </button>
        )}
      </div>
    </div>
  );
};

// ============================================================================
// Map View Component
// ============================================================================

interface MapViewProps {
  data: SwimmingSession[];
  noticesByPool: Map<string, PoolNotice>;
  onSessionClick: (session: SwimmingSession, color: string) => void;
}

const createPoolIcon = (color: string, isOpen: boolean) => {
  return L.divIcon({
    className: 'custom-pool-marker',
    html: `
      <div style="
        width: 36px;
        height: 36px;
        background: ${color};
        border: 3px solid white;
        border-radius: 50%;
        box-shadow: 0 2px 10px rgba(0,0,0,0.3);
        display: flex;
        align-items: center;
        justify-content: center;
        ${isOpen ? 'animation: pulse 2s infinite;' : 'opacity: 0.7;'}
      ">
        <svg width="18" height="18" viewBox="0 0 24 24" fill="white" stroke="none">
          <path d="M12 2.69l5.66 5.66a8 8 0 1 1-11.31 0z"/>
        </svg>
      </div>
    `,
    iconSize: [36, 36],
    iconAnchor: [18, 18],
    popupAnchor: [0, -20],
  });
};

const FitBounds: React.FC<{ pools: string[] }> = ({ pools }) => {
  const map = useMap();

  useEffect(() => {
    const validCoords = pools
      .map(pool => POOL_COORDINATES[pool])
      .filter(Boolean) as [number, number][];

    if (validCoords.length === 1) {
      map.setView(validCoords[0], 14);
    } else if (validCoords.length > 1) {
      const bounds = L.latLngBounds(validCoords.map(c => L.latLng(c[0], c[1])));
      map.fitBounds(bounds, { padding: [50, 50] });
    }
  }, [pools, map]);

  return null;
};

const MapView: React.FC<MapViewProps> = ({ data, noticesByPool, onSessionClick }) => {
  const deduplicatedData = useMemo(() => deduplicateSessions(data), [data]);
  const pools = useMemo(() => Array.from(new Set(deduplicatedData.map(s => s.bad))), [deduplicatedData]);

  const isPoolOpenNow = (poolName: string): boolean => {
    return deduplicatedData.some(s => s.bad === poolName && isSessionNow(s));
  };

  const getPoolSessions = (poolName: string): SwimmingSession[] => {
    return deduplicatedData
      .filter(s => s.bad === poolName)
      .sort((a, b) => (a.date || '').localeCompare(b.date || '') || a.start - b.start);
  };

  const center: [number, number] = [52.3676, 4.9041];

  return (
    <div className="bg-white rounded-2xl shadow-lg overflow-hidden border border-slate-200">
      <div className="h-[520px] md:h-[600px] relative">
        <MapContainer center={center} zoom={12} className="h-full w-full z-0" scrollWheelZoom={true}>
          <TileLayer
            attribution='&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a>'
            url="https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png"
          />
          <FitBounds pools={pools} />

          {pools.map((poolName, idx) => {
            const coords = POOL_COORDINATES[poolName];
            if (!coords) return null;

            const color = getPoolColor(poolName, idx);
            const isOpen = isPoolOpenNow(poolName);
            const sessions = getPoolSessions(poolName);
            const notice = noticesByPool.get(poolName);

            return (
              <Marker key={poolName} position={coords} icon={createPoolIcon(color, isOpen)}>
                <Popup className="pool-popup" maxWidth={300}>
                  <div className="p-1">
                    <div className="flex items-center gap-2 mb-2">
                      <div className="w-3.5 h-3.5 rounded-full flex-shrink-0" style={{ backgroundColor: color }} />
                      <h3 className="font-bold text-sm leading-tight">{poolName}</h3>
                      {isOpen && (
                        <span className="text-[10px] bg-emerald-600 text-white px-2 py-0.5 rounded-full font-semibold flex-shrink-0">
                          Nu open
                        </span>
                      )}
                    </div>

                    {notice && (
                      <div className="mb-2 p-2 rounded-lg bg-amber-50 border border-amber-200 text-[11px] text-amber-900">
                        <strong>⚠️ {notice.title}</strong>
                      </div>
                    )}

                    {sessions.length > 0 ? (
                      <div className="space-y-1 max-h-48 overflow-y-auto">
                        {sessions.slice(0, 6).map(session => {
                          const isClosed = isClosedActivity(session.activity);
                          const isNow = isSessionNow(session);
                          const dayAbbr = DAY_ABBREVIATIONS[session.dag] || session.dag.slice(0, 2);

                          return (
                            <button
                              key={session.id}
                              type="button"
                              onClick={() => onSessionClick(session, color)}
                              className={`w-full text-left p-2 rounded-lg text-xs transition-colors relative ${
                                isNow ? 'bg-emerald-50 border border-emerald-400' : 'bg-slate-100 hover:bg-slate-200'
                              } ${isClosed ? 'opacity-65' : ''}`}
                            >
                              <span className="absolute top-1.5 right-2 text-[10px] text-base-content/45 font-semibold uppercase">
                                {dayAbbr}
                              </span>
                              <div className="flex items-center gap-1.5">
                                <span className="font-bold">
                                  {isClosed ? 'Gesloten' : `${formatTime(session.start)} - ${formatTime(session.end)}`}
                                </span>
                                {isNow && <span className="text-emerald-600 text-[10px] font-black">NU</span>}
                              </div>
                              <div className="text-[11px] text-base-content/75 truncate pr-7">
                                {session.activity}
                              </div>
                            </button>
                          );
                        })}
                        {sessions.length > 6 && (
                          <p className="text-[11px] text-center text-base-content/50 pt-1">
                            +{sessions.length - 6} meer sessies
                          </p>
                        )}
                      </div>
                    ) : (
                      <p className="text-xs text-base-content/60">Geen sessies gevonden</p>
                    )}

                    <div className="flex gap-2 mt-2.5 pt-2 border-t border-base-200">
                      <a
                        href={getPoolMapLink(poolName)}
                        target="_blank"
                        rel="noopener noreferrer"
                        className="flex-1 btn btn-xs btn-ghost gap-1"
                      >
                        <Navigation size={12} />
                        Route
                      </a>
                      <a
                        href={getPoolWebsite(poolName)}
                        target="_blank"
                        rel="noopener noreferrer"
                        className="flex-1 btn btn-xs btn-ghost gap-1"
                      >
                        <ExternalLink size={12} />
                        Website
                      </a>
                    </div>
                  </div>
                </Popup>
              </Marker>
            );
          })}
        </MapContainer>

        <div className="absolute bottom-4 left-4 bg-white/95 backdrop-blur-sm rounded-xl shadow-lg p-3 z-10 border border-slate-200">
          <h4 className="text-[11px] font-bold mb-1.5 text-slate-500 uppercase tracking-wide">Legenda</h4>
          <div className="flex items-center gap-2 text-xs text-slate-700 mb-1">
            <div className="w-3 h-3 rounded-full bg-emerald-500 animate-pulse" />
            <span>Nu open</span>
          </div>
          <div className="flex items-center gap-2 text-xs text-slate-700">
            <div className="w-3 h-3 rounded-full bg-slate-300" />
            <span>Later open / gesloten</span>
          </div>
        </div>
      </div>
    </div>
  );
};

// ============================================================================
// Libsterdam-inspired Bottom Quick Favorites Bar
// ============================================================================

interface FavoritesQuickBarProps {
  totalPools: number;
  savedPools: string[];
  isShowAllOverride: boolean;
  onShowAll: () => void;
  onShowFavorites: () => void;
  onOpenMenu: () => void;
}

const FavoritesQuickBar: React.FC<FavoritesQuickBarProps> = ({
  totalPools,
  savedPools,
  isShowAllOverride,
  onShowAll,
  onShowFavorites,
  onOpenMenu,
}) => {
  const hasSaved = savedPools.length > 0;
  const isFilteringFavorites = hasSaved && !isShowAllOverride;

  return (
    <div className="mt-4 flex flex-wrap items-center justify-center gap-x-3 gap-y-1.5 text-xs text-base-content/60">
      {isFilteringFavorites ? (
        <>
          <span>
            Toont jouw <strong className="text-base-content">{savedPools.length}</strong> opgeslagen {savedPools.length === 1 ? 'zwembad' : 'zwembaden'}
          </span>
          <span className="text-base-300">·</span>
          <button
            type="button"
            onClick={onShowAll}
            className="font-semibold text-secondary hover:underline"
          >
            Toon alle {totalPools}
          </button>
          <span className="text-base-300">·</span>
          <button
            type="button"
            onClick={onOpenMenu}
            className="inline-flex items-center gap-1 font-semibold text-amber-700 hover:underline"
          >
            <Star size={12} className="fill-amber-400 text-amber-500" />
            Wijzig favorieten
          </button>
        </>
      ) : hasSaved && isShowAllOverride ? (
        <>
          <span>Toont tijdelijk alle {totalPools} zwembaden</span>
          <span className="text-base-300">·</span>
          <button
            type="button"
            onClick={onShowFavorites}
            className="inline-flex items-center gap-1 font-semibold text-amber-700 hover:underline"
          >
            <Star size={12} className="fill-amber-400 text-amber-500" />
            Toon mijn favorieten ({savedPools.length})
          </button>
          <span className="text-base-300">·</span>
          <button
            type="button"
            onClick={onOpenMenu}
            className="font-semibold text-secondary hover:underline"
          >
            Wijzig favorieten
          </button>
        </>
      ) : (
        <button
          type="button"
          onClick={onOpenMenu}
          className="inline-flex items-center gap-1.5 hover:text-base-content transition-colors"
        >
          <Star size={13} className="text-amber-500" />
          <span>
            Tip: bewaar je vaste zwembaden in <strong className="text-base-content/80">Favorieten</strong> om ze automatisch te filteren
          </span>
        </button>
      )}
    </div>
  );
};

// ============================================================================
// Main App Component
// ============================================================================

const App: React.FC = () => {
  const [rawData, setRawData] = useState<SwimmingSession[]>([]);
  const [metadata, setMetadata] = useState<Metadata | null>(null);
  const [loading, setLoading] = useState(true);

  const getViewFromPath = (): 'timeline' | 'calendar' | 'list' | 'map' => {
    if (typeof window === 'undefined') return 'timeline';

    const redirectPath = sessionStorage.getItem('spa-redirect');
    if (redirectPath) {
      sessionStorage.removeItem('spa-redirect');
      window.history.replaceState(null, '', redirectPath);
    }

    const path = window.location.pathname.toLowerCase();
    if (path === '/map' || path === '/kaart') return 'map';
    if (path === '/calendar' || path === '/kalender') return 'calendar';
    if (path === '/list' || path === '/lijst') return 'list';
    if (path === '/timeline' || path === '/tijdlijn') return 'timeline';
    return window.innerWidth < 768 ? 'calendar' : 'timeline';
  };

  const [viewMode, setViewMode] = useState<'timeline' | 'calendar' | 'list' | 'map'>(getViewFromPath);
  const [filtersExpanded, setFiltersExpandedState] = useState<boolean>(loadFiltersExpanded);
  const [favoritesMenuOpen, setFavoritesMenuOpen] = useState(false);

  const setFiltersExpanded = (next: boolean) => {
    setFiltersExpandedState(next);
    persistFiltersExpanded(next);
  };

  // Sync URL with viewMode
  useEffect(() => {
    const pathMap: Record<string, string> = {
      'timeline': '/',
      'calendar': '/calendar',
      'list': '/list',
      'map': '/map',
    };
    const newPath = pathMap[viewMode] || '/';
    if (window.location.pathname !== newPath) {
      window.history.pushState({ viewMode }, '', newPath);
    }
  }, [viewMode]);

  useEffect(() => {
    const handlePopState = () => {
      setViewMode(getViewFromPath());
    };
    window.addEventListener('popstate', handlePopState);
    return () => window.removeEventListener('popstate', handlePopState);
  }, []);

  // Modals
  const [selectedSession, setSelectedSession] = useState<{ session: SwimmingSession; color: string } | null>(null);
  const [showAbout, setShowAbout] = useState(false);

  // Persistent pool favorites (localStorage + cookie)
  const {
    savedPools,
    isShowAllOverride,
    activePools,
    togglePool,
    showAllTemporarily,
    showFavoritesOnly,
    clearFavorites,
  } = usePoolPreferences();

  // Filters — default to all lap swimming (category:lap matches BOTH "Banenzwemmen" and "Banen zwemmen"!)
  const [searchTerm, setSearchTerm] = useState('');
  const [selectedWeek, setSelectedWeek] = useState<'this' | 'next'>('this');
  const [selectedDay, setSelectedDay] = useState('Today');
  const [selectedActivity, setSelectedActivity] = useState('category:lap');
  const [onlyOpenNow, setOnlyOpenNow] = useState(false);

  // Load data and metadata
  useEffect(() => {
    const baseUrl = import.meta.env.BASE_URL || '/';
    Promise.all([
      fetch(`${baseUrl}data.json`).then(res => res.json()),
      fetch(`${baseUrl}metadata.json`).then(res => res.json()).catch(() => null),
    ])
      .then(([jsonData, jsonMeta]) => {
        setRawData(jsonData as SwimmingSession[]);
        setMetadata(jsonMeta as Metadata);
        setLoading(false);
      })
      .catch(err => {
        console.error('Error loading data:', err);
        setLoading(false);
      });
  }, []);

  // Dynamically detect seasonally closed outdoor pools (outdoor pools with 0 open sessions in dataset)
  const seasonallyClosedPools = useMemo(() => {
    const closed = new Set<string>();
    const openPools = new Set(
      rawData
        .filter(s => !isClosedActivity(s.activity))
        .map(s => s.bad)
    );
    Object.keys(OUTDOOR_SEASONAL_POOLS).forEach(pool => {
      if (!openPools.has(pool)) {
        closed.add(pool);
      }
    });
    return closed;
  }, [rawData]);

  // Exclude seasonally closed outdoor pools' repetitive winter "Gesloten" rows from general timetable data
  const data = useMemo(
    () => rawData.filter(session => !seasonallyClosedPools.has(session.bad)),
    [rawData, seasonallyClosedPools]
  );

  // All pools (active + known outdoor seasonal pools)
  const allPools = useMemo(() => {
    const set = new Set<string>(ALL_KNOWN_POOLS);
    rawData.forEach(item => set.add(item.bad));
    return Array.from(set).sort((a, b) => a.localeCompare(b, 'nl'));
  }, [rawData]);

  const availableDates = useMemo(
    () => Array.from(new Set(data.map(item => item.date).filter((d): d is string => !!d))).sort(),
    [data]
  );

  const availableActivities = useMemo(
    () => Array.from(new Set(data.map(item => item.activity))),
    [data]
  );

  // Filter by pool + date + search (before activity filter, so we still know which pools are closed on this day!)
  const dateAndPoolFiltered = useMemo(() => {
    let result = data;
    const todayDateStr = formatDateISO(new Date());
    const weekOffset = selectedWeek === 'this' ? 0 : 1;
    const weekInfo = getWeekInfo(weekOffset);

    if (activePools.length > 0) {
      result = result.filter(item => activePools.includes(item.bad));
    }

    if (selectedDay === 'All Days') {
      result = result.filter(item => {
        if (!item.date) return false;
        return item.date >= weekInfo.startISO && item.date <= weekInfo.endISO;
      });
    } else if (selectedDay === 'Today') {
      result = result.filter(item => item.date === todayDateStr);
    } else {
      result = result.filter(item => item.date === selectedDay);
    }

    if (searchTerm.trim()) {
      const term = searchTerm.trim().toLowerCase();
      result = result.filter(
        item =>
          item.bad.toLowerCase().includes(term) ||
          item.activity.toLowerCase().includes(term) ||
          (item.extra && item.extra.toLowerCase().includes(term))
      );
    }

    return result;
  }, [data, activePools, selectedWeek, selectedDay, searchTerm]);

  // Closed sessions for the selected date & pools (for holiday banner / closed strip)
  const closedDaySessions = useMemo(
    () => dateAndPoolFiltered.filter(item => isClosedActivity(item.activity)),
    [dateAndPoolFiltered]
  );

  // Count sessions open right now matching pool + search + activity filters
  const openNowCount = useMemo(() => {
    let result = data;
    if (activePools.length > 0) {
      result = result.filter(item => activePools.includes(item.bad));
    }
    if (searchTerm.trim()) {
      const term = searchTerm.trim().toLowerCase();
      result = result.filter(
        item =>
          item.bad.toLowerCase().includes(term) ||
          item.activity.toLowerCase().includes(term) ||
          (item.extra && item.extra.toLowerCase().includes(term))
      );
    }
    if (selectedActivity !== 'All Activities') {
      if (selectedActivity.startsWith('category:')) {
        const category = selectedActivity.replace('category:', '');
        result = result.filter(item => categorizeActivity(item.activity) === category);
      } else if (selectedActivity === 'Aqua') {
        result = result.filter(item => categorizeActivity(item.activity) === 'aqua');
      } else {
        const q = selectedActivity.toLowerCase();
        result = result.filter(item => item.activity.toLowerCase().includes(q));
      }
    }
    return deduplicateSessions(result).filter(s => isSessionNow(s)).length;
  }, [data, activePools, searchTerm, selectedActivity]);

  // Final filtered sessions including activity & "Nu open" filter
  const filteredData = useMemo(() => {
    let result = dateAndPoolFiltered;

    if (selectedActivity !== 'All Activities') {
      if (selectedActivity.startsWith('category:')) {
        const category = selectedActivity.replace('category:', '');
        result = result.filter(item => categorizeActivity(item.activity) === category);
      } else if (selectedActivity === 'Aqua') {
        result = result.filter(item => categorizeActivity(item.activity) === 'aqua');
      } else {
        const q = selectedActivity.toLowerCase();
        result = result.filter(item => item.activity.toLowerCase().includes(q));
      }
    }

    if (onlyOpenNow) {
      result = result.filter(item => isSessionNow(item));
    }

    return result;
  }, [dateAndPoolFiltered, selectedActivity, onlyOpenNow]);

  const openFilteredSessions = useMemo(
    () => filteredData.filter(s => !isClosedActivity(s.activity)),
    [filteredData]
  );

  const visibleOpenPoolCount = useMemo(
    () => new Set(openFilteredSessions.map(s => s.bad)).size,
    [openFilteredSessions]
  );

  // Relevant live pool notices
  const relevantNotices = useMemo(() => {
    const allNotices = metadata?.poolNotices || [];
    if (activePools.length === 0) return allNotices;
    return allNotices.filter(n => activePools.includes(n.pool));
  }, [metadata, activePools]);

  const noticesByPool = useMemo(() => {
    const map = new Map<string, PoolNotice>();
    (metadata?.poolNotices || []).forEach(n => {
      if (!map.has(n.pool)) map.set(n.pool, n);
    });
    return map;
  }, [metadata]);

  const handleSessionClick = (session: SwimmingSession, color: string) => {
    setSelectedSession({ session, color });
  };

  const handleJumpToNow = () => {
    setOnlyOpenNow(false);
    setSelectedWeek('this');
    setSelectedDay('Today');
  };

  const handleToggleOpenNow = () => {
    if (onlyOpenNow) {
      setOnlyOpenNow(false);
    } else {
      setSelectedWeek('this');
      setSelectedDay('Today');
      setOnlyOpenNow(true);
    }
  };

  const handleSelectDay = (day: string) => {
    setOnlyOpenNow(false);
    setSelectedDay(day);
  };

  const tomorrowDate = useMemo(() => {
    const d = new Date();
    d.setDate(d.getDate() + 1);
    return d;
  }, []);
  const tomorrowISO = formatDateISO(tomorrowDate);
  const canJumpTomorrow = availableDates.includes(tomorrowISO) && selectedDay !== tomorrowISO;

  const handleJumpTomorrow = () => {
    setOnlyOpenNow(false);
    const thisWeek = getWeekInfo(0);
    if (tomorrowISO >= thisWeek.startISO && tomorrowISO <= thisWeek.endISO) {
      setSelectedWeek('this');
    } else {
      setSelectedWeek('next');
    }
    setSelectedDay(tomorrowISO);
  };

  const openFavoritesMenuFromBottom = () => {
    window.scrollTo({ top: 0, behavior: 'smooth' });
    setFavoritesMenuOpen(true);
  };

  if (loading) {
    return (
      <div className="min-h-screen bg-water-gradient p-4 md:p-8">
        <header className="max-w-7xl mx-auto mb-8 flex items-center gap-3">
          <WaveXXXLogo size="lg" />
          <div>
            <h1 className="text-xl md:text-2xl font-black text-primary">ZWEMSTERDAM</h1>
            <p className="text-xs text-base-content/50">Alle zwemtijden op één plek</p>
          </div>
        </header>
        <div className="max-w-7xl mx-auto">
          <LoadingSkeleton />
        </div>
      </div>
    );
  }

  const selectedDayDisplay =
    selectedDay === 'Today'
      ? 'Vandaag'
      : selectedDay === 'All Days'
        ? 'Hele week'
        : formatDateLabelFromISO(selectedDay);

  const selectedActivityDisplay =
    selectedActivity === 'All Activities'
      ? 'Alle activiteiten'
      : selectedActivity.startsWith('category:')
        ? getCategoryName(selectedActivity.replace('category:', ''))
        : selectedActivity;

  const hasRenderableSessions =
    viewMode === 'list' || viewMode === 'map'
      ? filteredData.length > 0
      : openFilteredSessions.length > 0;

  return (
    <div className="min-h-screen bg-water-gradient pb-24 md:pb-10">
      {/* Header */}
      <header className="sticky top-0 z-30 bg-white shadow-sm border-b border-slate-200">
        <div className="max-w-7xl mx-auto px-3.5 sm:px-4 md:px-6 py-3">
          <div className="flex items-center justify-between gap-2 sm:gap-4">
            {/* LEFT: Logo + Title */}
            <div className="flex items-center gap-2.5 flex-shrink-0">
              <WaveXXXLogo size="md" />
              <div>
                <h1 className="text-base sm:text-xl font-black text-[#C8102E] tracking-tight leading-none">
                  ZWEMSTERDAM
                </h1>
                <p className="text-[10px] sm:text-xs text-slate-500 font-medium leading-tight mt-0.5 hidden sm:block">
                  Alle zwemtijden op één plek
                </p>
              </div>
            </div>

            {/* CENTER: View toggles (desktop) - clean flex layout, never collides */}
            <div className="hidden lg:flex items-center bg-slate-100 p-1 rounded-2xl border border-slate-200/90">
              {(
                [
                  { id: 'timeline', label: 'Tijdlijn', icon: BarChart3 },
                  { id: 'calendar', label: 'Kalender', icon: Calendar },
                  { id: 'list', label: 'Lijst', icon: List },
                  { id: 'map', label: 'Kaart', icon: MapIcon },
                ] as const
              ).map(({ id, label, icon: Icon }) => (
                <button
                  key={id}
                  type="button"
                  onClick={() => setViewMode(id)}
                  className={`flex items-center gap-1.5 px-3.5 py-2 rounded-xl text-sm font-semibold transition-all duration-150 ${
                    viewMode === id
                      ? 'bg-white text-[#0077B6] shadow-sm'
                      : 'text-slate-600 hover:text-slate-900 hover:bg-white/60'
                  }`}
                >
                  <Icon size={16} />
                  <span>{label}</span>
                </button>
              ))}
            </div>

            {/* RIGHT: Favorites + Search + Info */}
            <div className="flex items-center gap-2 flex-shrink-0">
              <FavoritesMenu
                allPools={allPools}
                savedPools={savedPools}
                isShowAllOverride={isShowAllOverride}
                seasonallyClosedPools={seasonallyClosedPools}
                isOpen={favoritesMenuOpen}
                onToggleOpen={setFavoritesMenuOpen}
                onTogglePool={togglePool}
                onShowAll={showAllTemporarily}
                onShowFavorites={showFavoritesOnly}
                onClearFavorites={clearFavorites}
              />

              {/* Search input */}
              <div className="relative">
                <input
                  type="text"
                  className="w-28 sm:w-44 xl:w-52 pl-8 pr-7 py-2 text-xs sm:text-sm bg-slate-100 border border-slate-200 rounded-xl focus:outline-none focus:bg-white focus:border-[#0077B6] focus:ring-2 focus:ring-sky-500/15 transition-all placeholder:text-slate-400"
                  placeholder="Zoeken..."
                  value={searchTerm}
                  onChange={e => setSearchTerm(e.target.value)}
                />
                <Search size={14} className="absolute left-2.5 top-1/2 -translate-y-1/2 text-slate-400 pointer-events-none" />
                {searchTerm && (
                  <button
                    type="button"
                    onClick={() => setSearchTerm('')}
                    className="absolute right-2 top-1/2 -translate-y-1/2 text-slate-400 hover:text-slate-700"
                    aria-label="Wis zoekopdracht"
                  >
                    <X size={13} />
                  </button>
                )}
              </div>

              <button
                type="button"
                onClick={() => setShowAbout(true)}
                className="hidden md:inline-flex p-2 rounded-xl hover:bg-slate-100 transition-colors text-slate-500 hover:text-[#0077B6]"
                title="Over Zwemsterdam"
                aria-label="Over Zwemsterdam"
              >
                <Info size={20} />
              </button>
            </div>
          </div>

          {/* Medium-screen (md..lg) view switcher bar so tablets get clean spacing */}
          <div className="hidden md:flex lg:hidden justify-center mt-2.5">
            <div className="inline-flex items-center bg-slate-100 p-1 rounded-xl border border-slate-200">
              {(
                [
                  { id: 'timeline', label: 'Tijdlijn', icon: BarChart3 },
                  { id: 'calendar', label: 'Kalender', icon: Calendar },
                  { id: 'list', label: 'Lijst', icon: List },
                  { id: 'map', label: 'Kaart', icon: MapIcon },
                ] as const
              ).map(({ id, label, icon: Icon }) => (
                <button
                  key={id}
                  type="button"
                  onClick={() => setViewMode(id)}
                  className={`flex items-center gap-1.5 px-3.5 py-1.5 rounded-lg text-xs font-semibold transition-all ${
                    viewMode === id ? 'bg-white text-[#0077B6] shadow-sm' : 'text-slate-600 hover:text-slate-900'
                  }`}
                >
                  <Icon size={15} />
                  <span>{label}</span>
                </button>
              ))}
            </div>
          </div>
        </div>
      </header>

      <div className="max-w-7xl mx-auto px-3.5 sm:px-4 md:px-6 pt-4 space-y-4">
        {/* Live Holiday / Special Schedule Notices */}
        <PoolNoticesBanner notices={relevantNotices} />

        {/* Filters Panel */}
        <section className="bg-white rounded-2xl shadow-md border border-slate-200 overflow-hidden">
          <button
            type="button"
            onClick={() => setFiltersExpanded(!filtersExpanded)}
            className="w-full flex items-center justify-between gap-2 px-4 py-3.5 hover:bg-slate-50 transition-colors text-left"
          >
            <div className="flex items-center gap-2 flex-wrap min-w-0">
              <span className="font-bold text-sm text-slate-900 flex items-center gap-1.5">
                <MapPin size={15} className="text-[#C8102E] flex-shrink-0" />
                Filters
              </span>
              <span className="px-2.5 py-0.5 rounded-full bg-slate-100 text-slate-700 text-xs font-semibold">{selectedDayDisplay}</span>
              {onlyOpenNow && (
                <span className="inline-flex items-center gap-1 px-2.5 py-0.5 rounded-full bg-emerald-100 text-emerald-900 text-xs font-semibold">
                  <span className="w-1.5 h-1.5 rounded-full bg-emerald-500 animate-pulse" />
                  Nu open
                </span>
              )}
              <span className="px-2.5 py-0.5 rounded-full bg-cyan-50 text-cyan-800 text-xs font-semibold">{selectedActivityDisplay}</span>
              {activePools.length > 0 && (
                <span className="inline-flex items-center gap-1 px-2.5 py-0.5 rounded-full bg-amber-100 text-amber-900 text-xs font-semibold">
                  <Star size={11} className="fill-amber-500 text-amber-600" />
                  {activePools.length} {activePools.length === 1 ? 'bad' : 'baden'}
                </span>
              )}
              {openFilteredSessions.length > 0 && (
                <span className="text-xs text-slate-500 hidden sm:inline">
                  {openFilteredSessions.length} {openFilteredSessions.length === 1 ? 'sessie' : 'sessies'} bij {visibleOpenPoolCount} {visibleOpenPoolCount === 1 ? 'zwembad' : 'zwembaden'}
                </span>
              )}
            </div>
            <div className="flex items-center gap-1.5 flex-shrink-0 text-xs text-slate-500 font-medium">
              <span className="hidden sm:inline">{filtersExpanded ? 'Verbergen' : 'Aanpassen'}</span>
              {filtersExpanded ? <ChevronUp size={18} /> : <ChevronDown size={18} />}
            </div>
          </button>

          {filtersExpanded && (
            <div className="px-4 pb-4 pt-3 space-y-4 border-t border-slate-100">
              <WeekSelector
                selectedWeek={selectedWeek}
                onSelectWeek={week => {
                  setOnlyOpenNow(false);
                  setSelectedWeek(week);
                  if (week === 'next' && selectedDay === 'Today') {
                    setSelectedDay('All Days');
                  } else if (week === 'this' && selectedDay !== 'Today' && selectedDay !== 'All Days') {
                    setSelectedDay('Today');
                  }
                }}
                availableDates={availableDates}
              />

              <div>
                <label className="text-[11px] font-bold text-slate-500 uppercase tracking-wider mb-2 block">
                  Dag
                </label>
                <DayPills
                  selectedDay={selectedDay}
                  onSelectDay={handleSelectDay}
                  selectedWeek={selectedWeek}
                  availableDates={availableDates}
                  onlyOpenNow={onlyOpenNow}
                  openNowCount={openNowCount}
                  onToggleOpenNow={handleToggleOpenNow}
                />
              </div>

              <div>
                <label className="text-[11px] font-bold text-base-content/55 uppercase tracking-wider mb-2 block">
                  Activiteit
                </label>
                <ActivityChips
                  selectedActivity={selectedActivity}
                  onSelectActivity={setSelectedActivity}
                  availableActivities={availableActivities}
                />
              </div>

              {/* Pool filter - synchronized with persistent favorites */}
              <div>
                <div className="flex flex-wrap items-center justify-between gap-2 mb-2">
                  <label className="text-[11px] font-bold text-base-content/55 uppercase tracking-wider flex items-center gap-1.5">
                    Zwembaden
                    {savedPools.length > 0 && (
                      <span className="inline-flex items-center gap-1 normal-case font-semibold text-amber-800 bg-amber-100/90 px-2 py-0.5 rounded-full text-[10px]">
                        <Star size={10} className="fill-amber-500 text-amber-600" />
                        {savedPools.length} bewaard in browser
                      </span>
                    )}
                  </label>
                  {savedPools.length > 0 && (
                    <div className="flex items-center gap-2 text-xs">
                      {isShowAllOverride ? (
                        <button
                          type="button"
                          onClick={showFavoritesOnly}
                          className="font-semibold text-amber-700 hover:underline flex items-center gap-1"
                        >
                          <Star size={11} className="fill-amber-400 text-amber-500" />
                          Alleen favorieten ({savedPools.length})
                        </button>
                      ) : (
                        <button
                          type="button"
                          onClick={showAllTemporarily}
                          className="font-semibold text-secondary hover:underline"
                        >
                          Tijdelijk alles tonen
                        </button>
                      )}
                      <span className="text-base-300">|</span>
                      <button
                        type="button"
                        onClick={clearFavorites}
                        className="text-base-content/55 hover:text-error font-medium"
                      >
                        Wis selectie
                      </button>
                    </div>
                  )}
                </div>

                <div className="flex flex-wrap gap-1.5">
                  <button
                    type="button"
                    onClick={() => {
                      if (savedPools.length > 0) {
                        showAllTemporarily();
                      }
                    }}
                    className={`px-3 py-1.5 rounded-full text-xs font-semibold transition-all border ${
                      activePools.length === 0
                        ? 'bg-[#0891B2] text-white border-[#0891B2] shadow-sm'
                        : 'bg-slate-100 text-slate-700 border-slate-200 hover:bg-slate-200'
                    }`}
                  >
                    🏊 Alles ({allPools.length})
                  </button>

                  {allPools.map(pool => {
                    const isSaved = savedPools.includes(pool);
                    const isActivelySelected = activePools.includes(pool);
                    const isSeasonClosed = seasonallyClosedPools.has(pool);
                    const outdoorInfo = OUTDOOR_SEASONAL_POOLS[pool];
                    const poolColor = getPoolColor(pool);

                    return (
                      <button
                        key={pool}
                        type="button"
                        onClick={() => togglePool(pool)}
                        className={`inline-flex items-center gap-1.5 px-3 py-1.5 rounded-full text-xs font-semibold transition-all border ${
                          isActivelySelected
                            ? 'bg-slate-900 text-white border-slate-900 shadow-sm'
                            : isSaved && isShowAllOverride
                              ? 'bg-amber-50 text-amber-950 border-amber-300 hover:bg-amber-100'
                              : isSeasonClosed
                                ? 'bg-slate-50 text-slate-400 border-slate-200/70 hover:bg-slate-100'
                                : 'bg-slate-100 text-slate-700 border-slate-200 hover:bg-slate-200'
                        }`}
                        title={
                          isSeasonClosed && outdoorInfo
                            ? outdoorInfo.shortNote
                            : isSaved
                              ? 'Opgeslagen als favoriet (klik om te verwijderen)'
                              : 'Klik om toe te voegen aan je favorieten'
                        }
                      >
                        <span
                          className="w-2 h-2 rounded-full flex-shrink-0"
                          style={{ backgroundColor: poolColor }}
                        />
                        <span>{pool}</span>
                        {isSaved && (
                          <Star
                            size={10}
                            className={isActivelySelected ? 'fill-amber-400 text-amber-400' : 'fill-amber-500 text-amber-500'}
                          />
                        )}
                        {isSeasonClosed && <span className="opacity-70">❄️</span>}
                      </button>
                    );
                  })}
                </div>
              </div>
            </div>
          )}
        </section>

        {/* Main Content */}
        <main>
          {!hasRenderableSessions ? (
            <EmptyState
              closedOutdoorPools={activePools.filter(p => seasonallyClosedPools.has(p))}
              closedDaySessions={closedDaySessions}
              hasPoolFilter={activePools.length > 0}
              isSpecificActivity={selectedActivity !== 'All Activities'}
              onlyOpenNow={onlyOpenNow}
              canJumpTomorrow={canJumpTomorrow}
              onClearOpenNow={() => setOnlyOpenNow(false)}
              onJumpTomorrow={handleJumpTomorrow}
              onShowAllActivities={() => setSelectedActivity('All Activities')}
              onShowAllPools={showAllTemporarily}
              onShowWholeWeek={() => {
                setOnlyOpenNow(false);
                setSelectedDay('All Days');
              }}
            />
          ) : viewMode === 'timeline' ? (
            <GanttView
              data={filteredData}
              closedSessions={closedDaySessions}
              selectedDay={selectedDay}
              onSessionClick={handleSessionClick}
            />
          ) : viewMode === 'calendar' ? (
            <CalendarView
              data={filteredData}
              closedSessions={closedDaySessions}
              selectedDay={selectedDay}
              onSessionClick={handleSessionClick}
            />
          ) : viewMode === 'map' ? (
            <MapView
              data={filteredData}
              noticesByPool={noticesByPool}
              onSessionClick={handleSessionClick}
            />
          ) : (
            <ListView data={filteredData} onSessionClick={handleSessionClick} />
          )}

          {/* Libsterdam-inspired Bottom Quick Bar */}
          <FavoritesQuickBar
            totalPools={allPools.length}
            savedPools={savedPools}
            isShowAllOverride={isShowAllOverride}
            onShowAll={showAllTemporarily}
            onShowFavorites={showFavoritesOnly}
            onOpenMenu={openFavoritesMenuFromBottom}
          />
        </main>
      </div>

      {/* Jump to Now FAB */}
      {selectedDay !== 'Today' && (
        <button
          type="button"
          onClick={handleJumpToNow}
          className="fixed bottom-24 md:bottom-8 right-4 md:right-8 w-12 h-12 rounded-full bg-[#C8102E] hover:bg-[#a60d26] text-white flex items-center justify-center shadow-lg hover:shadow-xl active:scale-95 transition-all z-40"
          title="Spring naar vandaag"
          aria-label="Spring naar vandaag"
        >
          <Navigation size={19} />
        </button>
      )}

      {/* Mobile bottom nav */}
      <nav className="fixed bottom-0 left-0 right-0 bg-white border-t border-slate-200 shadow-lg md:hidden mobile-bottom-nav z-30">
        <div className="flex justify-around py-1.5">
          {(
            [
              { id: 'timeline', label: 'Tijdlijn', icon: BarChart3 },
              { id: 'calendar', label: 'Kalender', icon: Calendar },
              { id: 'list', label: 'Lijst', icon: List },
              { id: 'map', label: 'Kaart', icon: MapIcon },
            ] as const
          ).map(({ id, label, icon: Icon }) => (
            <button
              key={id}
              type="button"
              onClick={() => setViewMode(id)}
              className={`flex flex-col items-center p-2 rounded-xl min-w-[54px] transition-colors ${
                viewMode === id ? 'text-[#0077B6] bg-sky-50' : 'text-slate-500'
              }`}
            >
              <Icon size={20} />
              <span className="text-[10px] mt-0.5 font-semibold">{label}</span>
            </button>
          ))}
          <button
            type="button"
            onClick={() => setShowAbout(true)}
            className="flex flex-col items-center p-2 rounded-xl min-w-[54px] text-slate-500"
          >
            <Info size={20} />
            <span className="text-[10px] mt-0.5 font-semibold">Info</span>
          </button>
        </div>
      </nav>

      {/* Footer */}
      <footer className="mt-10 px-4 md:px-6 py-5 border-t border-slate-200 bg-white/80">
        <div className="max-w-5xl mx-auto space-y-3">
          <div className="flex items-center gap-2 p-2.5 bg-amber-50 border border-amber-200/80 rounded-xl text-xs sm:text-sm">
            <AlertTriangle size={15} className="text-amber-600 flex-shrink-0" />
            <span className="text-slate-700">
              <strong className="text-amber-900">Let op:</strong> Controleer altijd{' '}
              <button type="button" onClick={() => setShowAbout(true)} className="text-[#0077B6] font-semibold hover:underline">
                officiële bronnen
              </button>
              , vooral tijdens feestdagen en vakanties.
            </span>
          </div>

          <div className="flex flex-col md:flex-row items-center justify-between gap-3">
            <div className="flex items-center gap-2">
              <WaveXXXLogo size="sm" />
              <div>
                <span className="font-bold text-sm text-base-content">Zwemsterdam</span>
                <span className="text-xs text-base-content/55 ml-1.5">
                  door{' '}
                  <a href="https://favstats.eu/" target="_blank" rel="noopener noreferrer" className="hover:text-primary font-medium">
                    Fabio Votta
                  </a>
                </span>
              </div>
            </div>

            <div className="flex items-center gap-2 text-xs">
              <Heart size={12} className="text-red-400" />
              <span className="text-base-content/55">Handig?</span>
              <a href="https://www.buymeacoffee.com/favstats" target="_blank" rel="noopener noreferrer" className="btn btn-xs btn-ghost gap-1 text-amber-600">
                <Coffee size={12} />
                Coffee
              </a>
              <a href="https://paypal.me/FVotta" target="_blank" rel="noopener noreferrer" className="btn btn-xs btn-ghost gap-1 text-blue-600">
                <Wallet size={12} />
                PayPal
              </a>
            </div>

            <div className="flex items-center flex-wrap justify-center gap-2 text-xs text-base-content/55">
              <div className="flex items-center gap-0.5">
                <a href="https://github.com/favstats/zwemsterdam" target="_blank" rel="noopener noreferrer" className="btn btn-ghost btn-xs btn-circle" title="GitHub">
                  <Github size={14} />
                </a>
                <a href="https://www.linkedin.com/in/dr-fabio-votta-81a862131/" target="_blank" rel="noopener noreferrer" className="btn btn-ghost btn-xs btn-circle text-blue-600" title="LinkedIn">
                  <Linkedin size={14} />
                </a>
                <a href="https://bsky.app/profile/favstats.eu" target="_blank" rel="noopener noreferrer" className="btn btn-ghost btn-xs btn-circle text-sky-500" title="Bluesky">
                  <BlueskyIcon size={14} />
                </a>
              </div>
              <span className="text-base-300">|</span>
              <button type="button" onClick={() => setShowAbout(true)} className="hover:text-secondary flex items-center gap-1 font-medium">
                <Info size={12} />
                Info
              </button>
              {metadata && (
                <>
                  <span className="text-base-300">|</span>
                  <span className="flex items-center gap-1">
                    <Database size={12} />
                    {formatLastUpdated(metadata.lastUpdated)}
                  </span>
                </>
              )}
            </div>
          </div>
        </div>
      </footer>

      {selectedSession && (
        <SessionModal
          session={selectedSession.session}
          poolColor={selectedSession.color}
          poolNotice={noticesByPool.get(selectedSession.session.bad)}
          onClose={() => setSelectedSession(null)}
        />
      )}

      {showAbout && <AboutModal metadata={metadata} onClose={() => setShowAbout(false)} />}
    </div>
  );
};

export default App;
