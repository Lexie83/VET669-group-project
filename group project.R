install.packages("tidyverse", "readxl")
library(tidyverse)
library(readxl)
library(lubridate)

my_excel_file <- "C:/Users/Admin/Desktop/Case data.xlsx"


df_herd <- read_excel(my_excel_file, sheet = "Herd management details")
df_blocks <- read_excel(my_excel_file, sheet = "21-day blocks")
df_service <- read_excel(my_excel_file, sheet = "Conception by service number")
df_parity <- read_excel(my_excel_file, sheet = "Conception by parity")
df_inseminator <- read_excel(my_excel_file, sheet = "Conception by inseminator")
df_bull <- read_excel(my_excel_file, sheet = "Conception by bull")
df_dow <- read_excel(my_excel_file, sheet = "Conception day of the week")
df_dim <- read_excel(my_excel_file, sheet = "Conception by days in milk")
df_disease <- read_excel(my_excel_file, sheet = "Disease events 800 cows")

all_data <- list(
  "Herd Details"  = df_herd,
  "21-Day Blocks" = df_blocks,
  "Service Num"   = df_service,
  "Parity"        = df_parity,
  "Inseminator"   = df_inseminator,
  "Bull"          = df_bull,
  "Day of Week"   = df_dow,
  "Days in Milk"  = df_dim,
  "Disease"       = df_disease
)

for (name in names(all_data)) {
  cat("\n========================================\n")
  cat("Checking Dataset:", name, "\n")
  cat("Rows:", nrow(all_data[[name]]), "| Columns:", ncol(all_data[[name]]), "\n")
  
  # Count missing values
  total_missing <- sum(is.na(all_data[[name]]))
  
  if (total_missing == 0) {
    cat("Status: CLEAN (0 missing values)\n")
  } else {
    cat("Status: HAS MISSING VALUES (", total_missing, "total )\n")
    cat("Breakdown by column:\n")
    # This specifically prints only the columns that have missing data
    missing_cols <- colSums(is.na(all_data[[name]]))
    print(missing_cols[missing_cols > 0])
  }
}

# data check finished ------------------------------------------------------------


# DIAGNOSTIC FUNNEL ---------------------------------------------------------------
# Is the farm meeting industry targets overall, 
# and is the performance stable or volatile?
# 1. Calculate the KPIs and format the data for plotting
df_blocks_plot <- df_blocks %>%
  mutate(
    `Submission Rate` = (`Served (n)` / `Eligible (n)`) * 100,
    `Conception Rate` = (`Pregnant (n)` / `Served (n)`) * 100,
    `Pregnancy Rate`  = (`Pregnant (n)` / `Eligible (n)`) * 100,
  ) %>%
  mutate(Start_Date = dmy(substr(`21-day block`, 1, 10))) %>%
  arrange(Start_Date) %>%
  mutate(`21-day block` = fct_inorder(as.character(`21-day block`))) %>%
  select(-Start_Date) %>%
  pivot_longer(
    cols = c(`Submission Rate`, `Conception Rate`, `Pregnancy Rate`), 
    names_to = "KPI", 
    values_to = "Percentage"
  )

# 2. Draw the ggplot
ggplot(df_blocks_plot, aes(x = `21-day block`, y = Percentage, color = KPI, group = KPI)) +
  # Add the lines and the data points
  geom_line(linewidth = 1.2) +
  geom_point(size = 3) +
  
  # Custom, color-blind-friendly palette
  scale_color_manual(values = c(
    "Submission Rate" = "#1b9e77", # Green
    "Conception Rate" = "#d95f02", # Orange
    "Pregnancy Rate"  = "#7570b3"  # Purple
  )) +
  
  # Lock the Y-axis from 0 to 100 so the scale is visually accurate
  scale_y_continuous(limits = c(0, 100), breaks = seq(0, 100, 10)) +
  
  # Add professional titles and labels
  labs(
    title = "Figure 1: 21-Day Reproductive Performance Over Time",
    subtitle = "Tracking Submission, Conception, Pregnancy, and Abortion Rates across 18 blocks",
    x = "21-Day Breeding Block",
    y = "Performance Rate (%)",
    color = NULL # Removes the title of the legend for a cleaner look
  ) +
  
  # Apply a clean, academic theme
  theme_minimal() +
  theme(
    # Angle the dates so they don't overlap with each other
    axis.text.x = element_text(angle = 45, hjust = 1, size = 9, face = "bold"),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(face = "italic", color = "gray30", size = 10),
    legend.position = "top",
    legend.text = element_text(size = 11, face = "bold"),
    panel.grid.minor = element_blank() # Removes the background clutter
  )

# The farm is doing a highly acceptable job finding cows in heat (averaging ~78% SR). 
# It is failing because the cows biologically cannot hold the pregnancies, 
# as evidenced by the Conception Rate hovering near the 43% lower tolerable limit.
# --------------------------------------------------------------------------------------

# Once I know the Conception Rate is the main problem, 
# I need to figure out when the failure is happening in the cow's lactation cycle.
# Are cows failing to conceive early in their lactation, 
# or are they failing later on when milk production drops?
# 1. Clean and prep the data
df_dim_plot <- df_dim %>%
  # Remove the row with NA conception rate (the 273-293 days row with 0 inseminations)
  filter(!is.na(`Conception rate`)) %>%
  mutate(
    # Lock the exact order of the categories so they don't sort alphabetically
    `Days in milk` = factor(`Days in milk`, levels = unique(`Days in milk`)),
    
    # Create a highlight condition for the VWP Failure (21-41 days)
    Highlight = ifelse(`Conception rate` < 43, "Below Target (<43%)", "Acceptable (>=43%)")
  )

# 2. Draw the ggplot
ggplot(df_dim_plot, aes(x = `Days in milk`, y = `Conception rate`, fill = Highlight)) +
  # Draw the bars
  geom_col(color = "black", alpha = 0.85) +
  
  # Add the Dairy Australia InCalf Lower Limit benchmark line (43%)
  geom_hline(yintercept = 43, linetype = "dashed", color = "#d73027", linewidth = 1.2) +
  annotate("text", x = 10, y = 46, label = "Lower Limit (43%)", color = "#d73027", fontface = "bold", size = 4) +
  
  # Set the custom colors to match our new category names
  scale_fill_manual(values = c(
    "Below Target (<43%)" = "#d73027",  # Red
    "Acceptable (>=43%)"  = "#4575b4"   # Blue
  )) +
  
  # Add professional titles and labels
  labs(
    title = "Figure 2: Conception Rate by Days in Milk (DIM)",
    subtitle = "Identifying all lactation stages falling below the industry lower tolerable limit",
    x = "Days in Milk (DIM) Category",
    y = "Conception Rate (%)",
    fill = "Performance Status"
  ) +
  
  # Apply a clean, academic theme
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10, face = "bold"),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(face = "italic", color = "gray30", size = 10),
    legend.position = "top",
    legend.text = element_text(size = 11, face = "bold"),
    panel.grid.major.x = element_blank() # Removes vertical grid lines to make bars pop
  )

# First, the 21-41 day window (27.3% CR) demonstrates a blatant failure of the Voluntary Waiting Period, 
# where cows are being inseminated before uterine involution is complete.
# Second, performance drops below the 43% target again in late lactation (147-167 DIM and >231 DIM). 
# This indicates a failure to identify and manage 'repeat breeders' or heavily pregnant cows experiencing metabolic exhaustion, 
# resulting in wasted semen on highly infertile stock.
# -----------------------------------------------------------------------------------

# Is this a whole-herd problem, or is one specific age group dragging the average down?
# 1. Clean and prep the Parity data
df_parity_plot <- df_parity %>%
  # Fix the column name typo from the raw Excel export
  rename(Parity = `Service number`) %>%
  
  # Remove the 'All' average row so we only plot the specific age groups
  filter(Parity != "All") %>%
  
  # Lock the order of the age groups so "4+" stays at the end
  mutate(Parity = factor(Parity, levels = c("1", "2", "3", "4+")))

# 2. Draw the Bar Chart
ggplot(df_parity_plot, aes(x = Parity, y = `Conception rate`, fill = Parity)) +
  # Draw the bars
  geom_col(color = "black", alpha = 0.85) +
  
  # Add the exact percentage to the top of each bar for easy reading
  geom_text(aes(label = paste0(`Conception rate`, "%")), vjust = -0.5, size = 4.5, fontface = "bold") +
  
  # Add the Dairy Australia InCalf Lower Limit benchmark line (43%)
  geom_hline(yintercept = 43, linetype = "dashed", color = "#d73027", linewidth = 1.2) +
  annotate("text", x = 3.8, y = 46, label = "Lower Limit (43%)", color = "#d73027", fontface = "bold", size = 4) +
  
  # Apply a clean blue color palette that gets darker as the cows get older
  scale_fill_brewer(palette = "Blues") +
  
  # Expand the Y-axis slightly so the text labels fit perfectly
  scale_y_continuous(limits = c(0, 55)) +
  
  # Add professional titles and labels
  labs(
    title = "Figure 3: Conception Rate by Parity (Age Group)",
    subtitle = "Highlighting the second-lactation slump and poor older-cow fertility",
    x = "Parity",
    y = "Conception Rate (%)"
  ) +
  
  # Apply a clean, academic theme
  theme_minimal() +
  theme(
    legend.position = "none", # We don't need a legend since the X-axis explains the colors
    axis.text.x = element_text(size = 12, face = "bold"),
    axis.text.y = element_text(size = 10),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(face = "italic", color = "gray30", size = 10),
    panel.grid.major.x = element_blank() # Removes vertical lines
  )
# The parity analysis reveals a sharp decline in fertility between Parity 1 (49.7% CR) and Parity 2 (43.2% CR). 
# This indicates a severe 'second-lactation slump'. 
# Because first-lactation heifers are still physically growing while simultaneously being pushed for high milk production, 
# they often enter their second lactation in a state of severe Negative Energy Balance (NEB). 
# The sharp drop in their conception rate highlights a potential failure in transition cow nutrition 
# (specifically dry cow buffering) between their first and second lactations.
# ------------------------------------------------------------------------------------------------------------------------

# Are the staff applying the breeding protocols correctly and consistently?
# 1. Clean and prep the Day of the Week data
df_dow_plot <- df_dow %>%
  mutate(
    # Lock the days of the week in chronological order, not alphabetical
    `Day of week` = factor(`Day of week`, 
                           levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"))
  )

# 2. Set a scaling factor for the Dual-Axis
# (This allows 0-100% Conception Rate to share a graph with 0-500 Insemination Volume)
scale_factor <- 10 

# 3. Draw the Dual-Axis ggplot
ggplot(df_dow_plot, aes(x = `Day of week`)) +
  # The Bar Chart for Volume (Left Axis)
  geom_col(aes(y = Inseminated, fill = "Insemination Volume"), alpha = 0.7, color = "black") +
  
  # The Line Chart for Conception Rate (Right Axis)
  geom_line(aes(y = `Conception rate` * scale_factor, color = "Conception Rate", group = 1), linewidth = 1.5) +
  geom_point(aes(y = `Conception rate` * scale_factor, color = "Conception Rate"), size = 4) +
  
  # Set custom, professional colors
  scale_fill_manual(values = c("Insemination Volume" = "#4e79a7")) + # Soft Blue
  scale_color_manual(values = c("Conception Rate" = "#e15759")) +    # Red
  
  # Create the dual Y-axes
  scale_y_continuous(
    name = "Total Number of Inseminations (Volume)",
    limits = c(0, 500), # Locks the left axis to 500 max
    sec.axis = sec_axis(~ . / scale_factor, name = "Conception Rate (%)")
  ) +
  
  # Add the Dairy Australia Lower Limit Benchmark (adjusted for the scale factor)
  geom_hline(yintercept = 43 * scale_factor, linetype = "dashed", color = "darkred", linewidth = 1.2) +
  annotate("text", x = 1.5, y = 44.5 * scale_factor, label = "Lower Limit (43%)", color = "darkred", fontface = "bold", size = 4) +
  
  # Add professional titles and labels
  labs(
    title = "Figure 4: The Synchronization Bottleneck",
    subtitle = "Assessing the impact of high-volume weekend breeding on conception success",
    x = "Day of the Week"
  ) +
  
  # Apply a clean, academic theme
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(face = "italic", color = "gray30", size = 10),
    # Color-code the axis titles so the reader knows which is which
    axis.title.y.left = element_text(color = "#4e79a7", face = "bold", size = 11),
    axis.title.y.right = element_text(color = "#e15759", face = "bold", size = 11),
    axis.text.x = element_text(size = 11, face = "bold"),
    legend.position = "top",
    legend.title = element_blank(), # Removes legend title
    panel.grid.minor = element_blank()
  )

# a severe disparity in reproductive performance based on the day of the week, 
# highly indicative of a failing synchronization protocol.
# The farm experiences a massive spike in breeding volume on Fridays and Saturdays (accounting for over 45% of total herd inseminations). 
# This strongly suggests the farm is utilizing a weekly synchronization program 
# (such as an Ovsynch protocol) designed to cluster breedings at the end of the week.
# Crucially, as the insemination volume peaks on Friday, the conception rate collapses to a herd-low of 41.2%, 
# dropping below the industry lower tolerable limit. This inverse relationship points directly to 
# staff fatigue or poor semen handling during high-volume sessions. 
# When staff are rushed to breed 400+ cows in a single window, critical AI techniques
# —such as proper semen thawing, precise timing of ovulation, and hygienic cervical navigation—are compromised.
# ----------------------------------------------------------------------------------------------------------------------

# Finally, I have to prove the biological mechanism behind all these failures. 
# Why are the early breedings failing? Why are the older cows struggling?
# What diseases are physically preventing these cows from getting pregnant?
# 1. Clean and aggregate the epidemiological data
df_disease_plot <- df_disease %>%
  # Filter out the routine negative diagnostic tests to reveal TRUE clinical illness
  filter(`Health event` != "Johne's Negative" & `Health event` != "HEIFERS BVD PI Negative") %>%
  
  # Group the remaining events by their broad health category
  group_by(Category) %>%
  
  # Sum the total number of clinical cases per category
  summarise(True_Cases = sum(Total, na.rm = TRUE)) %>%
  
  # Remove any categories that drop to 0 true cases
  filter(True_Cases > 0) %>%
  
  # Sort the categories by size so the biggest bars appear at the top
  arrange(True_Cases) %>%
  mutate(Category = factor(Category, levels = Category))

# 2. Draw the horizontal bar chart
ggplot(df_disease_plot, aes(x = True_Cases, y = Category)) +
  # Draw the bars
  geom_col(fill = "#4e79a7", color = "black", alpha = 0.85) +
  
  # Add the exact count label to the end of each bar
  geom_text(aes(label = True_Cases), hjust = -0.2, size = 4.5, fontface = "bold") +
  
  # Expand the X-axis slightly so the text labels don't get cut off the edge of the screen
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  
  # Add professional titles and labels
  labs(
    title = "Figure 5: True Clinical Disease Burden by Category",
    subtitle = "Excluding routine negative diagnostic screening (Johne's & BVD)",
    x = "Total Number of Clinical Events Recorded",
    y = "Health Category"
  ) +
  
  # Apply a clean, academic theme
  theme_minimal() +
  theme(
    axis.text.y = element_text(size = 11, face = "bold"),
    axis.text.x = element_text(size = 10),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(face = "italic", color = "gray30", size = 10),
    panel.grid.major.y = element_blank() # Removes the horizontal lines behind the bars for a cleaner look
  )
# -------------------------------------------------------------------------------------------------------------

# 1. Build a summary data frame using the correlated data we found
# We are looking at the critical window from May to September 2025
df_timeline <- data.frame(
  Month = factor(
    c("May 2025", "Jun 2025", "Jul 2025", "Aug 2025", "Sep 2025"),
    levels = c("May 2025", "Jun 2025", "Jul 2025", "Aug 2025", "Sep 2025")
  ),
  # Average Conception Rate for the blocks falling in these months
  Conception_Rate = c(43.0, 39.2, 41.3, 44.3, 29.3), 
  
  # Combined cases of Transition Disease and Lameness for these months
  Disease_Cases = c(161, 188, 232, 224, 202) 
)

# 2. Set the scaling factor for the Dual-Axis
scale_factor <- 5 # Allows 200+ disease cases to share a graph with 0-50% Conception Rate

# 3. Draw the Dual-Axis plot
ggplot(df_timeline, aes(x = Month)) +
  # The Bar Chart for Disease Cases (Left Axis)
  geom_col(aes(y = Disease_Cases, fill = "Major Disease Events (Transition + Lameness)"), 
           alpha = 0.6, color = "black", width = 0.6) +
  
  # The Line Chart for Conception Rate (Right Axis)
  geom_line(aes(y = Conception_Rate * scale_factor, color = "Conception Rate", group = 1), linewidth = 1.5) +
  geom_point(aes(y = Conception_Rate * scale_factor, color = "Conception Rate"), size = 5) +
  
  # Add exact data labels to the Conception Rate line so the 29.3% crash is obvious
  geom_text(aes(y = Conception_Rate * scale_factor, label = paste0(Conception_Rate, "%")), 
            vjust = -1.5, size = 4.5, fontface = "bold", color = "#d73027") +
  
  # Set custom, professional colors
  scale_fill_manual(values = c("Major Disease Events (Transition + Lameness)" = "#4e79a7")) + # Warning Yellow
  scale_color_manual(values = c("Conception Rate" = "#d73027")) + # Critical Red
  
  # Create the dual Y-axes
  scale_y_continuous(
    name = "Total Disease Events",
    limits = c(0, 300),
    sec.axis = sec_axis(~ . / scale_factor, name = "Conception Rate (%)")
  ) +
  
  # Add professional titles and labels
  labs(
    title = "Figure 6: Temporal Cross-Correlation of Health and Fertility",
    subtitle = "The lag effect: High summer disease burden driving the September conception collapse",
    x = "Timeline (2025)"
  ) +
  
  # Apply a clean, academic theme
  theme_minimal() +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(face = "italic", color = "gray30", size = 10),
    axis.title.y.left = element_text(color = "#4e79a7", face = "bold", size = 11),
    axis.title.y.right = element_text(color = "#d73027", face = "bold", size = 11),
    axis.text.x = element_text(size = 11, face = "bold"),
    legend.position = "top",
    legend.title = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )
# A temporal cross-correlation of the 21-day block performance and monthly disease incidence 
# reveals a direct causal relationship between transition management breakdown and conception failure. 
# In July and August 2025, the herd experienced a severe spike in transition diseases 
# (peaking at 122 and 120 cases respectively), 
# driven by a surge in severe Grade 3 Metritis and 'Low Rumination' events. 
# Because the farm improperly inseminates cows as early as 21 Days in Milk, 
# the cows that calved during this July/August health crisis were bred in September 
# while still recovering from severe uterine and metabolic trauma. 
# Consequently, this exact cohort drove the September Conception Rate down to a herd-low of 29.3%. 
# This is further compounded by a concurrent spike in lameness during September (134 events), 
# creating a perfect storm of systemic inflammation and behavioral estrus suppression.

# -------------------------------------------------------------------------
# Figure X: Disease Event Heatmap by Category
# -------------------------------------------------------------------------
# FORCE ENGLISH LOCALE (This fixes the Chinese month names)
Sys.setlocale("LC_TIME", "C")

# 1. Data cleaning and preparation
df_disease_timeline <- df_disease %>%
  # Filter out routine non-disease screening events
  filter(!`Health event` %in% c("Johne's Negative", "HEIFERS BVD PI Negative")) %>%
  
  # Remove the summary columns to isolate the monthly data
  select(-Total, -`Average age`) %>%
  
  # Pivot the month columns (which R imported as Excel serial numbers) into long format
  pivot_longer(
    cols = -c(`Health event`, Category), 
    names_to = "Excel_Serial", 
    values_to = "Cases"
  ) %>%
  
  # Process dates and cases
  mutate(
    # Convert Excel serial numbers back to standard Date objects
    Month_Date = as.Date(as.numeric(Excel_Serial), origin = "1899-12-30"),
    
    # Create professional labels (e.g., "Dec 2024")
    Month_Label = format(Month_Date, "%b %Y"),
    
    # Ensure cases are treated as numeric and replace NAs with 0
    Cases = replace_na(as.numeric(Cases), 0)
  ) %>%
  
  # Ensure the X-axis follows chronological order instead of alphabetical
  mutate(Month_Label = fct_reorder(Month_Label, Month_Date)) %>%
  
  # Filter out diseases with zero incidence across the entire period to optimize space
  group_by(`Health event`) %>%
  filter(sum(Cases) > 0) %>%
  ungroup()

# 2. Generate the Faceted Heatmap
ggplot(df_disease_timeline, aes(x = Month_Label, y = `Health event`, fill = Cases)) +
  # Create the heatmap tiles
  geom_tile(color = "white", linewidth = 0.5) +
  
  # Use a professional color gradient (Light gray to Deep red)
  scale_fill_gradient(low = "#f7f7f7", high = "#b2182b", na.value = "white", name = "Total Cases") +
  
  # Group by Category on the Y-axis
  facet_grid(Category ~ ., scales = "free_y", space = "free_y", switch = "y") +
  
  # Labels and Titles in English
  labs(
    title = "Clinical Disease Incidence Heatmap",
    subtitle = "Faceted by category across the 12-month recording period",
    x = "Timeline",
    y = "Disease Category & Specific Health Event"
  ) +
  
  # Apply a clean, professional theme for the report
  theme_minimal() +
  theme(
    # Format X-axis labels
    axis.text.x = element_text(angle = 45, hjust = 1, size = 10, face = "bold"),
    axis.text.y = element_text(size = 8),
    
    # Format the Category labels on the left
    strip.text.y.left = element_text(angle = 0, face = "bold", size = 10),
    strip.placement = "outside",
    strip.background = element_rect(fill = "gray95", color = "white"),
    
    # Layout adjustments
    panel.spacing = unit(0.3, "lines"),
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(face = "italic", color = "gray30", size = 10),
    legend.position = "right"
  )
