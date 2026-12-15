library(dplyr)
library(ggplot2)
library(ggimage)
library(ggtext)
library(magick)

# Read in songs
songs <- read.csv("~/Downloads/song_coordinates.csv")

# Pull songs with high popularity
songs_popular <- songs |> filter(track_popularity > 80) |> mutate(total_score = x_A + y_A)

# Groove vs Vitality chart (of all songs, the above was just to find them) ------------------------------------------------

# The same track shows up once per playlist it's on, so keep one row per track
songs_unique <- songs |> distinct(track_id, .keep_all = TRUE) |> mutate(total_score = x_A + y_A)

# Color each background song by how crowded its neighborhood is, so the cloud glows where songs cluster
dens <- MASS::kde2d(songs_unique$x_A, songs_unique$y_A, n = 200, lims = c(0, 1, 0, 1))
songs_unique <- songs_unique |>
  mutate(density = dens$z[cbind(findInterval(x_A, dens$x, all.inside = TRUE),
                                findInterval(y_A, dens$y, all.inside = TRUE))]) |>
  arrange(density) # arranges it so the white sits on top (makes it look more dense there)

# I had AI recommend a colorblind palette for the examples!
# It doesn't blend into the green song cloud. Each song also gets its own point shape.
cover_dir <- "~/Documents/STSCI 5954/album_covers"
# Create a table of things with the downloaded jpgs (included in the github itself)
highlight <- tibble::tribble(
  ~track_id,                ~song,                    ~artist,           ~img,                 ~col,      ~shape, ~img_x, ~img_y, ~lab_x, ~lab_y, ~hjust, ~vjust,
  "5ChkMS8OtdzJeqyybCc9R5", "Billie Jean",            "Michael Jackson", "billie_jean.jpg",    "#E69F00", 21,     0.96,   0.97,   0.885,  0.97,   1,      0.5,
  "0u2P5u6lvoDfwTYjAADbn4", "lovely (with Khalid)",   "Billie Eilish",   "lovely.jpg",         "#56B4E9", 22,     0.38,   0.07,   0.455,  0.07,   0,      0.5,
  "2nLtzopw4rPReszdYBJU6h", "Numb",                   "Linkin Park",     "numb.jpg",           "#F0E442", 23,     0.07,   0.97,   0.07,   0.895,  0.5,    1  ,
  "50kpGaPAhYJ3sGmk6vplg0", "Love Yourself",          "Justin Bieber",   "love_yourself.jpg",  "#D55E00", 24,     0.96,   0.10,   0.885,  0.08,   1,      0.5,
  "2fuCquhmrzHpu5xcA1ci9x", "Under Pressure",         "Queen",           "under_pressure.jpg", "#CC79A7", 25,     0.30,   0.66,   0.225,  0.66,   1,      0.5
) |>
  left_join(songs_unique |> select(track_id, x_A, y_A, total_score), by = "track_id") |>
  mutate(caption = paste0(
    "<b style='font-size:13pt;color:white'>", song, "</b><br>",
    "<span style='font-size:10pt;color:#D9D9D9'>", artist, "</span><br>",
    "<span style='font-size:11pt;color:", col, "'>Total ", sprintf("%.2f", total_score), "</span>"
  ))

# Rounded covers 
round_cover <- function(path, ring_col, px = 400, ring = 14, radius = 40) {
  rounded_mask <- function(size, r) {
    idx <- seq_len(size) - 0.5
    dx <- pmax(r - idx, idx - (size - r), 0)
    inside <- outer(dx, dx, function(a, b) a^2 + b^2 <= r^2)
    image_read(as.raster(ifelse(inside, "#FFFFFFFF", "#FFFFFF00")))
  }
  art <- image_read(path) |> image_resize(paste0(px - 2 * ring, "x", px - 2 * ring, "!"))
  art <- image_composite(art, rounded_mask(px - 2 * ring, radius - ring / 2), operator = "CopyOpacity")
  ring_img <- image_composite(image_blank(px, px, ring_col), rounded_mask(px, radius), operator = "CopyOpacity")
  out <- image_composite(ring_img, art, offset = paste0("+", ring, "+", ring))
  out_path <- tempfile(fileext = ".png")
  image_write(out, out_path, format = "png")
  out_path
}
highlight$cover <- mapply(round_cover, file.path(path.expand(cover_dir), highlight$img), highlight$col)

# Uses the same colors as the slideshow!
# Font also comes from the slideshow 
font <- "Avenir Next"
bg_col <- "#000000"      # pure black background
green <- "#59B762"       # slide title green
text_grey <- "#D9D9D9"
faint <- "#8C8C8C"
grid_col <- "#363636"

# Just shading of the cloud
cloud_scale <- scale_color_gradientn(colors = c("#3B5E40", "#4E8A56", green, "#C6F2CA"), guide = "none")

groove_vitality_plot <- ggplot() +
  # Lines of equal total score (x_A + y_A)
  geom_abline(intercept = c(0.5, 1, 1.5), slope = -1, color = "black", linewidth = 0.4, linetype = "22") +
  annotate("text", x = c(0.04, 0.56, 0.56), y = c(0.46, 0.44, 0.94),
           label = paste("TOTAL", c("0.5", "1.0", "1.5")), angle = -45, size = 2.8,
           color = faint, family = font, fontface = "bold") +
  geom_point(data = songs_unique, aes(x_A, y_A, color = density), size = 0.65, alpha = 0.7, stroke = 0) +
  cloud_scale +
  # Connecting line from the song cover to the dot
  geom_segment(data = highlight, aes(x = x_A, y = y_A, xend = img_x, yend = img_y), color = I(highlight$col),
               linewidth = 0.7, alpha = 0.9) +
  geom_image(data = highlight, aes(img_x, img_y, image = cover), size = 0.12, by = "width", asp = 1) +
  # The different-shaped markers for each song and a halo around them to accentuate even more
  geom_point(data = highlight, aes(x_A, y_A), color = I(highlight$col), size = 11, alpha = 0.25) +
  geom_point(data = highlight, aes(x_A, y_A), shape = I(highlight$shape), fill = I(highlight$col),
             color = "white", size = 4.2, stroke = 1) +
  geom_richtext(data = highlight, aes(lab_x, lab_y, label = caption, hjust = hjust, vjust = vjust),
                fill = NA, label.color = NA, family = font, lineheight = 1.15,
                label.padding = grid::unit(0, "pt")) +
  scale_x_continuous(breaks = seq(0, 1, 0.25), labels = c("0", ".25", ".50", ".75", "1")) +
  scale_y_continuous(breaks = seq(0, 1, 0.25), labels = c("0", ".25", ".50", ".75", "1")) +
  coord_equal(xlim = c(-0.02, 1.04), ylim = c(-0.02, 1.05), expand = FALSE, clip = "off") +
  labs(
    title = "Groove × Vitality",
    subtitle = "Examples of popular (>80) songs mapped by groove and vitality",
    x = "GROOVE",
    y = "VITALITY",
    caption = "Total = groove + vitality  ·  Album art: Spotify"
  ) +
  theme_minimal(base_size = 12, base_family = font) +
  theme(
    plot.background = element_rect(fill = bg_col, color = NA),
    panel.background = element_rect(fill = bg_col, color = NA),
    panel.grid.major = element_line(color = grid_col, linewidth = 0.4),
    panel.grid.minor = element_blank(),
    plot.title = element_text(color = green, face = "bold", size = 30, hjust = 0.5),
    plot.subtitle = element_text(color = text_grey, size = 17, hjust = 0.5),
    plot.caption = element_text(color = faint, size = 13),
    plot.title.position = "plot",
    plot.caption.position = "plot",
    axis.title = element_text(color = green, face = "bold", size = 11),
    axis.title.x = element_text(hjust = 0, size = 20),
    axis.title.y = element_text(hjust = 0, size = 20),
    axis.text = element_text(color = faint, size = 20),
    plot.margin = ggplot2::margin(20, 20, 14, 14)
  )

# Save the plot
groove_vitality_plot
ggsave("~/Documents/STSCI 5954/groove_vs_vitality.png", groove_vitality_plot,
       width = 10, height = 10.6, dpi = 300)
