context("parse_lyrics")

# Pages with the structure of Genius' lyrics pages and invented lyrics, so these
# tests need neither internet nor an access token.
lyrics_page <- function(lyrics, title = "The Testers (Ft.\u00a0A\u00a0Guest) \u2013 Mock Song") {

  xml2::read_html(paste0(
    '<html><head><title>The Testers \u2013 Mock Song Lyrics | Genius Lyrics</title>',
    '<meta property="og:title" content="', title, '"/></head><body>',
    '<h1><span class="SongHeader-desktop__HiddenMask-sc-1">Mock Song</span></h1>',
    lyrics, '</body></html>'
  ), encoding = "UTF-8")
}

lyrics_header <- paste0(
  '<div data-exclude-from-selection="true" class="LyricsHeader__Container-sc-1">',
  '<button>3 Contributors</button><h2>Mock Song Lyrics</h2></div>'
)

container <- function(...) {
  paste0('<div data-lyrics-container="true" class="Lyrics__Container-sc-1">', ..., '</div>')
}

test_that("lyrics, sections and names are read from a page", {

  output <- get_lyrics(lyrics_page(paste0(
    container(lyrics_header, "[Verse 1]<br/>Assert the true<br/><a><span>Mock <i>the</i> new</span></a>"),
    container("[Chorus: A Guest]<br/>Green light bright")
  )))

  expect_equal(output$line, c("Assert the true", "Mock the new", "Green light bright"))
  expect_equal(output$section_name, c("Verse 1", "Verse 1", "Chorus"))
  expect_equal(output$section_artist, c("The Testers", "The Testers", "A Guest"))
  expect_equal(unique(output$song_name), "Mock Song")
  expect_equal(unique(output$artist_name), "The Testers")
})

test_that("lines before the first section tag have no section", {

  untagged <- get_lyrics(lyrics_page(container("First line<br/>Second line")))
  expect_equal(untagged$section_name, c(NA_character_, NA_character_))
  expect_equal(untagged$section_artist, c("The Testers", "The Testers"))

  partly_tagged <- get_lyrics(lyrics_page(container("First line<br/>[Outro]<br/>Last line")))
  expect_equal(partly_tagged$section_name, c(NA, "Outro"))
})

test_that("songs without lyrics return one row with the song's names", {

  output <- get_lyrics(lyrics_page(""))
  expect_equal(nrow(output), 1)
  expect_true(is.na(output$line))
  expect_equal(output$song_name, "Mock Song")
  expect_equal(output$artist_name, "The Testers")
})

test_that("names fall back to the page's title, then to missing values", {

  expect_equal(get_page_names(lyrics_page("", title = "")),
               list(song = "Mock Song", artist = "The Testers"))

  no_names <- get_lyrics(xml2::read_html(paste0("<html><body>", container("A line"), "</body></html>")))
  expect_equal(no_names$line, "A line")
  expect_true(is.na(no_names$song_name))
  expect_true(is.na(no_names$artist_name))
})

test_that("only the first dash separates artist and song", {

  names <- get_page_names(lyrics_page("", title = "The Testers \u2013 Part 1 \u2013 Intro (Live)"))
  expect_equal(names, list(song = "Part 1 \u2013 Intro (Live)", artist = "The Testers"))
})

test_that("names from the API take precedence over the page", {

  output <- get_lyrics(lyrics_page(container("A line")), song = "API song", artist = "API artist")
  expect_equal(output$song_name, "API song")
  expect_equal(output$artist_name, "API artist")
  expect_equal(output$section_artist, "API artist")
})
