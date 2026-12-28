# Reusable word lists and replacement rules for clean_data.R.
# The main script loads this file after defining KEEP_EXTRA_WORDS.
# If opened independently, use the same default setting.
if (!exists("KEEP_EXTRA_WORDS", inherits = TRUE)) KEEP_EXTRA_WORDS <- TRUE

# Wrap regex patterns so slang such as "op" does not match inside "shop".
whole_words <- function(map) {
  names(map) <- paste0("(?<![\\w'])", names(map), "(?![\\w'])")
  map
}

# WORD LISTS  ->
#blindspot/edge case - as not is not necessarily the only negative word, we will keep a list of other negative words that are not in the stopword list
protected_words <- c("not",
  if (KEEP_EXTRA_WORDS) c("no", "never", "nor", "neither", "without", "none",
  "nothing", "nobody", "very", "really", "extremely", "absolutely", "so", "too",
  "slightly", "somewhat", "barely", "hardly", "less", "but", "however",
  "although", "yet", "more", "most", "better", "worse", "only", "just", "even",
  "maybe", "perhaps", "possibly", "still", "again", "anymore"))


#verified gaming words from https://www.reddit.com/r/pathofexile/comments/15x8j7y/poe_gaming_terms_glossary/
gaming_words <- c(
  "arpg", "arpgs", "rpg", "rpgs", "mmorpg", "mmorpgs", "poe", "poe1", "poe2",
  "gg", "ggg", "gggs", "diablo", "gameplay", "dev", "devs", "wasd", "lol",
  "lmao", "rofl", "ok", "okay", "fps", "qol", "rng", "dps", "npc", "npcs",
  "afk", "mtx", "dlc", "dlcs", "p2w", "f2p", "op", "aaa", "nerf", "nerfs",
  "nerfed", "nerfing", "buff", "buffs", "buffed", "buffing", "grind", "grinds",
  "grinding", "lag", "lags", "laggy", "lagging", "noob", "noobs", "newbie",
  "endgame", "crafting", "loot", "looting", "lootfilter", "microtransaction",
  "microtransactions", "skilltree", "buildcrafting", "minmax", "minmaxing",
  "hardcore", "softcore", "ssf", "hc", "sc", "pvp", "pve", "aoe", "dot", "crit",
  "criticals", "attackers", "bossing", "bossfight", "bossfights", "grindy",
  "respec", "respeccing", "reroll", "rerolling", "multiplayer", "singleplayer",
  "metagame", "meta", "patch", "patches", "crash", "crashes", "disconnect",
  "disconnects", "desync", "desynced", "stutter", "stuttering", "hitbox",
  "hitboxes", "oneshot", "oneshots", "one-shot", "unplayable", "playable",
  "pathfinder", "ascendancy", "ascendancies", "exarch", "maven", "sirus",
  "shaper", "elder", "atziri", "kitava", "wraeclast", "oriath", "karui", "vaal",
  "rhoa", "rheas", "syndicate", "delve", "delirium", "harbinger", "legion",
  "heist", "expedition", "sanctum", "betrayal", "necropolis", "affliction",
  "chayula", "breach", "bestiary", "synth", "t16", "t17", "div", "divines",
  "chaos", "exalt", "exalts", "exalted", "mirror", "mirrors", "orb", "orbs",
  "socket", "sockets", "sixlink", "map", "maps", "mapping", "atlas",
  "templar", "marauder", "duelist", "scion", "witch", "ranger", "shadow",
  "supportgem", "skillgem", "gem", "gems", "totem", "totems", "minion",
  "minions", "summoner", "trickster", "deadeye", "juggernaut", "berserker",
  "hierophant", "inquisitor", "chieftain", "elementalist", "necromancer",
  "occultist", "champion", "gladiator", "slayer", "assassin", "saboteur",
  "skillshot", "cooldown", "mana", "leech", "ailment", "ailments", "proc",
  "procs", "procced", "proccing", "tooltip", "tooltips", "stacking",
  "tradeable", "tradable", "untradeable", "untradable", "hotfix", "hotfixes",
  "keybind", "keybinds", "keybinding", "keybindings", "frametime",
  "framerate", "framerates", "fullscreen", "ultrawide", "vulkan", "directx",
  "steam", "steamdeck", "controller", "gamepad", "usability", "mod", "mods")


  # Contractions. ORDER MATTERS: special cases come before the general "n't", as specified in the assignment.
# Ambiguous endings such as 's and 'd are removed after the known expansions.
contraction_rules <- c(
  "\\b(would|could|should)n't've\\b" = "$1 not have",
  "\\bcan'?t\\b" = "can not",     # "cant" without apostrophe: 
  "\\bwon'?t\\b" = "will not",    # "wont" without apostrophe,
  "\\bshan't\\b" = "shall not",
  "\\bain'?t\\b" = "is not",
  "\\bcannot\\b" = "can not",
  "n't\\b"       = " not",
  "\\b(do|does|did|is|are|was|were|could|should|would|has|have|had|must|need)nt\\b" = "$1 not",
  "\\bdont\\b"   = "do not",
  "\\bi'?m\\b" = "i am",
  "\\bive\\b" = "i have",
  "\\b(i|you|we|they|he|she|it|that)'ll\\b"    = "$1 will",
  "\\b(i|you|we|they)'ve\\b"                   = "$1 have",
  "\\b(you|we|they)'re\\b"                     = "$1 are",
  "\\blet's\\b"  = "let us",
  "\\by'all\\b"  = "you all")

# Gaming slang and internet language. In general (include): nerf, buff, grind,
# lag, lol and lmao stay as they are, no proper expansion i would think off for this words
slang_rules <- whole_words(c(
  "p2w" = "pay to win", "f2p" = "free to play", "qol" = "quality of life",
  "rng" = "random number generation", "gg" = "good game", "op" = "overpowered",
  "dps" = "damage per second", "npc" = "non player character",
  "afk" = "away from keyboard", "mtx" = "microtransactions",
  "dlc" = "downloadable content",
  "path\\s+of\\s+exile\\s*2" = "path of exile two",
  "path\\s+of\\s+exile\\s*1" = "path of exile one",
  "diablo\\s*2" = "diablo two", "diablo\\s*3" = "diablo three",
  "diablo\\s*4" = "diablo four",
  "poe\\s*2" = "path of exile two",
  "poe\\s*1" = "path of exile one", "poe" = "path of exile",
  "arpg" = "action role playing game", "noob" = "inexperienced player",
  "gr8" = "great", "pls" = "please", "thx" = "thanks", "u" = "you",
  "ur" = "your", "rly" = "really", "kinda" = "kind of", "gonna" = "going to",
  "wanna" = "want to", "gotta" = "got to", "idk" = "i do not know",
  "tbh" = "to be honest", "imo" = "in my opinion", "imho" = "in my humble opinion",
  "ngl" = "not going to lie"))

# Only recognisable censored words; other masks are not guessed.
profanity_rules <- c(
  "\\bbullsh\\*+t\\b" = "bullshit", "\\bsh\\*+t\\b" = "shit",
  "\\bf\\*+c?k?ing\\b" = "fucking", "\\bf\\*+c?k\\b|\\bf\\*{3}" = "fuck",
  "\\ba\\$\\$(?!\\w)" = "ass", "\\bfkn\\b" = "fucking",
  "\\bwtf\\b" = "what the fuck", "\\bstfu\\b" = "shut the fuck up")

# Only frequent, unambiguous misspellings. The whole_words() wrapper ensures that only whole words are matched.
spelling_rules <- whole_words(c(
  "amazng" = "amazing", "awsome" = "awesome", "recomend" = "recommend",
  "teribble" = "terrible", "terible" = "terrible",
  "disapointing" = "disappointing", "borring" = "boring",
  "unplayble" = "unplayable", "alot" = "a lot", "ive" = "i have"))

hyphen_rules <- c("\\bun-playable\\b" = "unplayable", "\\bre-install" = "reinstall",
                  "\\bend-game\\b" = "endgame", "(?<=\\w)-(?=\\w)" = " ")

# Emoticons. Capital-letter ones (XD, :D, T_T) are matched before lowercasing.
emoticon_positive <- c("(?<!\\w)[:;]-?[)D](?!\\w)", "(?<!\\w)[xX]D(?!\\w)", "<3(?!\\d)")
emoticon_negative <- c("(?<!\\w)>?:-?\\((?![\\w)])", "(?<!\\w):'\\((?!\\w)",
                       "(?<!\\w):-?/(?![\\w/])", "-_-", "(?<!\\w)T_T(?!\\w)")
emoticon_neutral  <- c("(?<!\\w):-?\\(\\)(?!\\w)", "(?<!\\w):-?[PO](?!\\w)", "\u00af\\\\_\\(\u30c4\\)_/\u00af")
emoticon_rules <- c(setNames(rep(" happy ", length(emoticon_positive)), emoticon_positive),
                    setNames(rep(" sad ", length(emoticon_negative)), emoticon_negative),
                    setNames(rep(" ", length(emoticon_neutral)), emoticon_neutral))

# first i extracted all emojis in the dataset - and tried to put meanings to them - 
#however, i could not find meanings for all of them. So i decided to just keep the ones that are more common and have a clear meaning. The rest will be replaced with "unknown" label.
# The optional CSV in 01_data/dictionaries/ overrides these fallback labels.
#unicodes derived from https://unicode.org/emoji/charts/full-emoji-list.html, optionally
#had AI also generate excel file with unicodes and meanings and the image , in dictionaries folder
emoji_labels <- c( #unicode emojis and their meanings
  "\u261d" = "unknown",
  "\u2605" = "unknown",
  "\u2661" = "love",
  "\u2665\ufe0f" = "love",
  "\u2665" = "unknown",
  "\u2714" = "unknown",
  "\u2764\ufe0f" = "love",
  "\u2705" = "right",
  "\u2728" = "unknown",
  "\u274c" = "no/false",
  "\u26a0\ufe0f" = "hazard/stop",
  "\u26a1" = "unknown",
  "\u2694\ufe0f" = "unknown",
  "\u2b50" = "unknown",
  "\U0001f300" = "unknown",
  "\U0001f30c" = "unknown",
  "\U0001f310" = "unknown",
  "\U0001f319" = "unknown",
  "\U0001f31f" = "unknown",
  "\U0001f333" = "unknown",
  "\U0001f338" = "unknown",
  "\U0001f346" = "unknown",
  "\U0001f377" = "unknown",
  "\U0001f3ae" = "unknown",
  "\U0001f3e6" = "unknown",
  "\U0001f410" = "unknown",
  "\U0001f423" = "unknown",
  "\U0001f427" = "unknown",
  "\U0001f440" = "unknown",
  "\U0001f441\ufe0f" = "unknown",
  "\U0001f44d" = "like",
  "\U0001f44d\U0001f3ff" = "like",
  "\U0001f44e" = "disapprove",
  "\U0001f479" = "unknown",
  "\U0001f480" = "unknown",
  "\U0001f481" = "unknown",
  "\U0001f489" = "unknown",
  "\U0001f48e" = "unknown",
  "\U0001f494" = "heart-break",
  "\U0001f498" = "unknown",
  "\U0001f4a2" = "unknown",
  "\U0001f4a3" = "unknown",
  "\U0001f4a4" = "unknown",
  "\U0001f4a5" = "unknown",
  "\U0001f4af" = "unknown",
  "\U0001f4b0" = "unknown",
  "\U0001f4bc" = "unknown",
  "\U0001f4c8" = "unknown",
  "\U0001f4ca" = "unknown",
  "\U0001f4d8" = "unknown",
  "\U0001f4da" = "unknown",
  "\U0001f4dc" = "unknown",
  "\U0001f4fa" = "unknown",
  "\U0001f504" = "unknown",
  "\U0001f510" = "unknown",
  "\U0001f525" = "fire",
  "\U0001f52e" = "unknown",
  "\U0001f5bc\ufe0f" = "unknown",
  "\U0001f5fa\ufe0f" = "unknown",
  "\U0001f601" = "happy",
  "\U0001f602" = "laugh",
  "\U0001f604" = "happy",
  "\U0001f605" = "unknown",
  "\U0001f606" = "laugh",
  "\U0001f60d" = "love",
  "\U0001f60f" = "unknown",
  "\U0001f610" = "unknown",
  "\U0001f612" = "unknown",
  "\U0001f622" = "sad",
  "\U0001f624" = "unknown",
  "\U0001f629" = "unknown",
  "\U0001f62c" = "unknown",
  "\U0001f62d" = "sad",
  "\U0001f635" = "unknown",
  "\U0001f6e0\ufe0f" = "unknown",
  "\U0001f6f8" = "unknown",
  "\U0001f7e9" = "unknown",
  "\U0001f911" = "unknown",
  "\U0001f913" = "unknown",
  "\U0001f916" = "unknown",
  "\U0001f91d" = "unknown",
  "\U0001f921" = "unknown",
  "\U0001f929" = "unknown",
  "\U0001f92f" = "unknown",
  "\U0001f937\u200d\u2640\ufe0f" = "unknown",
  "\U0001f937\u200d\u2642\ufe0f" = "unknown",
  "\U0001f940" = "unknown",
  "\U0001f972" = "unknown",
  "\U0001f979" = "unknown",
  "\U0001f9d8\u200d\u2642\ufe0f" = "unknown",
  "\U0001f9d9\u200d\u2642\ufe0f" = "unknown",
  "\U0001f9e0" = "unknown",
  "\U0001f9e4" = "unknown",
  "\U0001f9e9" = "unknown",
  "\U0001f9ea" = "unknown",
  "\U0001f9ed" = "unknown",
  "\U0001f9f1" = "unknown",
  "\U0001f9f3" = "unknown",
  "\U0001fa99" = "unknown")

  # alternative unicode emojis for different types of emojis but similar meanings eg love uses 3 different unicodes roughly.
emoji_groups <- list(
  love = "\U0001F970\u2764\U0001F496\U0001F495",
  happy = "\U0001F60A\U0001F642\U0001F600",
  laugh = "\U0001F923",
  angry = "\U0001F621\U0001F92C\U0001F620",
  sad = "\U0001F61E\U0001F641",
  fear = "\U0001F631\U0001F628\U0001F630",
  disgust = "\U0001F92E\U0001F922")

  #counter common word elongations ,eg sooo etc, to a single letter, eg so. This is done to reduce noise in the text and improve the accuracy of the sentiment analysis.
  known_words <- unique(c("so", "no", "yes", "please", "good", "bad", "too", "game",
  "love", "boring", "amazing", "stop", "go", "great", "fun", "cool", "free",
  "still", gaming_words))
