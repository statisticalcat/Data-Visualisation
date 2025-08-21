install.packages("tidyverse")
install.packages("cowplot")
library(tidyverse)
library(cowplot)
library(showtext)
library(png)
install.packages('ggblur')
library(ggblur)

## ggplot theme
theme_set(theme_minimal(base_family = "Roboto Mono"))

theme_update(plot.background = element_rect(fill = "#fafaf5", color = "#fafaf5"),
             panel.background = element_rect(fill = NA, color = NA),
             panel.border = element_rect(fill = NA, color = NA),
             panel.grid.major.x = element_blank(),
             panel.grid.minor = element_blank(),
             axis.text.x = element_blank(),
             axis.text.y = element_text(size = 10),
             axis.ticks = element_blank(),
             axis.title.y = element_text(size = 13, 
                                         margin = margin(r = 10)),
             legend.position = "none",
             # legend.title = element_text(size = 9),
             plot.caption = element_text(family = "Special Elite",
                                         size = 10,
                                         color = "#393130",
                                         face = "bold",
                                         hjust = .5,
                                         margin = margin(5, 0, 20, 0)),
             plot.margin = margin(10, 25, 10, 25))

# hex to RGB and color viewer
# https://www.rapidtables.com/convert/color/hex-to-rgb.html



df_got_avg <-
  got_df %>% 
  arrange(Book, Chapter) %>% 
  mutate(Chapter_id = row_number()) %>% 
  group_by(Book) %>% 
  mutate(
    avg = mean(Word_Count),
    Chapter_mod = Chapter_id + (5 * Book),
    mid = mean(Chapter_mod)
  ) %>% 
  ungroup() %>% 
  mutate(Book = factor(Book))
df_lines <-
  df_got_avg %>% 
  group_by(Book) %>% 
  summarize(
    start_x = min(Chapter_mod) - 5,
    end_x = max(Chapter_mod) + 5,
    y = unique(avg)
  ) %>% 
  pivot_longer(
    cols = c(start_x, end_x),
    names_to = "type",
    values_to = "x"
  ) %>% 
  mutate(
    x_group = if_else(type == "start_x", x + .1, x - .1),
    x_group = if_else(type == "start_x" & x == min(x), x_group - .1, x_group),
    x_group = if_else(type == "end_x" & x == max(x), x_group + .1, x_group)
  )


# Load necessary libraries
library(ggplot2)
library(ggfx) # For the blur effect

# ggplot
p <- df_got_avg %>%
  # x and y axis
  ggplot(aes(Chapter_mod, Word_Count)) +
  
  # Drawing horizontal lines
  geom_hline(data = tibble(y = seq(1500, 9500, 1000)),
             aes(yintercept = y),
             color = "grey82",
             linewidth = 0.5) + # Use linewidth instead of size
  
  # Drawing segments
  geom_segment(aes(xend = Chapter_mod,
                   yend = avg,
                   color = Book)) +
  
  # Drawing the average line
  geom_line(data = df_lines,
            aes(x_group, y, color = Book),
            linewidth = 2.5) + # Use linewidth instead of size
  
  # Applying blur to the points
  with_blur(
    geom_point(aes(color = Book, shape = Book)),
    sigma = 2 # Control the amount of blur here
  ) +
  
  scale_shape_manual(values = c(16, 16, 16, 16, 16, 16, 16)) +
  
  # Adding book title labels
  geom_label(aes(mid, 9300, # Corrected y-value
                 label = glue::glue(" ASOIAF {Book} "),
                 color = Book),
             fill = NA,
             family = "Special Elite",
             fontface = "bold",
             label.padding = unit(0.2, "lines"),
             label.r = unit(0.25, "lines"),
             label.size = 0.5) +
  
  scale_x_continuous(expand = c(0.015, 0.015)) +
  scale_y_continuous(expand = c(0.05, 0.05),
                     limits = c(1000, 9500),
                     breaks = seq(1000, 9500, by = 1000),
                     sec.axis = dup_axis(name = NULL)) +
  labs(x = NULL,
       y = "Total words count",
       caption = "Visualization by Ebenezer R  •  A Sing Of Ice and Fire verse")

# Print the plot
print(p)

ggsave("ASOIAF_plot.pdf", plot = p, width = 12, height = 8, units = "in")

# Note embedding fonts
# Locate ghostscript .exe
# Sys.setenv(R_GSCMD = "C:/Program Files (x86)/gs/gs9.02/bin/gswin32.exe")
# embed_fonts("newfont.pdf")
# cairo initializes a new graphics device that uses the cairo graphics library for rendering.
# The current implementation produces high-quality PNG, JPEG, TIFF bitmap files,
# high resolution PDF files with embedded fonts, SVG graphics and PostScript files.

# It also provides X11 and Windows interactive graphics devices
# Unlike other devices it supports all graphics features including alpha blending,
# anti-aliasing etc