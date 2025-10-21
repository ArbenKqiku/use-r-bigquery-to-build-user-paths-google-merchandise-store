# Load libraries
library(tidyverse) # data wrangling and visualization
library(ggrepel) # data viz package
library(scales) # data viz package

# Read clean data ----
paths_enriched <- readRDS("clean_paths_enriched.RDS")

# Where do users drop off most frequently? ----
paths_enriched %>% 
  
  # Keep only last step
  mutate(last_step = str_extract(path, "[^>]+$") %>% str_trim()) %>%
  
  # Sum occurence of last step  
  group_by(last_step) %>% 
  reframe(count = sum(count)) %>% 
  ungroup() %>% 
  
  arrange(desc(count))

  # paths that contain home
paths_enriched %>% 
  
  # Create last step column
  mutate(last_step = str_extract(path, "[^>]+$") %>% str_trim()) %>%
  
  # Filter paths that end in the home
  filter(last_step == "home")

# What are the most common entry points? ----
paths_enriched %>% 
  
  # Extract everything before " >>> "
  mutate(landing_page = path %>% str_extract(".* >>>") %>% str_replace_all(" >>>.*", "")) %>%
  
  # If there is only one node, use the path as the landing page
  mutate(landing_page = ifelse(is.na(landing_page), path, landing_page)) %>% 
  
  # Count of landing pages
  group_by(landing_page) %>% 
  reframe(count = sum(count)) %>% 
  ungroup() %>% 
  
  arrange(desc(count)) 

# Are some landing pages “dead ends”? ----
paths_enriched %>% 
  
  # Extract everything before " >>> "
  mutate(landing_page = path %>% str_extract(".* >>>") %>% str_replace_all(" >>>.*", "")) %>%
  
  # If there is only one node, use the path as the landing page
  mutate(landing_page = ifelse(is.na(landing_page), path, landing_page)) %>% 
  
  # Calculate average weighted node length
  group_by(landing_page) %>% 
  reframe(weighted_avg_nodes = weighted.mean(number_of_nodes, count),
          count = sum(count)) %>% 
  ungroup() %>% 
  
  arrange(desc(count))

# Funnel analysis by landing pages ----
paths_with_funnel_steps <- paths_enriched %>% 
  
  # Extract everything before " >>> "
  mutate(landing_page = path %>% str_extract(".* >>>") %>% str_replace_all(" >>>.*", "")) %>%
  
  # If there is only one node, use the path as the landing page
  mutate(landing_page = ifelse(is.na(landing_page), path, landing_page)) %>% 
  
  # Label paths based on view_item event
  mutate(view_item = case_when(
    path %>% str_detect("view_item") ~ "yes",
    TRUE ~ "no"
  )) %>% 
  
  # Label paths based on add_to_cart event
  mutate(add_to_cart = case_when(
    path %>% str_detect("add_to_cart") ~ "yes",
    TRUE ~ "no"
  )) %>% 
  
  # Label paths based on purchase event
  mutate(purchase = case_when(
    path %>% str_detect("purchase") ~ "yes",
    TRUE ~ "no"
  )) 

  # VIEW ITEM
view_item_conv_rate <- 
  
  paths_with_funnel_steps %>% 
  
  # Count combinations of landing page and view_item
  group_by(landing_page, view_item) %>% 
  reframe(count = sum(count)) %>% 
  ungroup() %>% 
  
  pivot_wider(names_from = view_item, values_from = count, names_prefix = "view_item_") %>% 
  
  replace(is.na(.), 0) %>% 
  
  # Keep only pages with a significant amount of view item events
  filter(view_item_no > 100) %>% 
  
  # Calculate view item conversion rate
  mutate(view_item_conv_rate = view_item_yes / (view_item_yes + view_item_no)) %>% 
  
  # Sum view item events to get an idea of the importance of each page
  mutate(count = view_item_no + view_item_yes) %>% 
  
  # Select only landing page and view item conversion rate columns
  select(landing_page, count, view_item_conv_rate)

  # ADD TO CART
# landing pages present in view_item table
unique_pages_view_item <- view_item_conv_rate %>% pull(landing_page) %>% unique()

# add to cart conversion rate by landing page
add_to_cart_conv_rate <- paths_with_funnel_steps %>% 
  
  filter(landing_page %in% unique_pages_view_item) %>% 
  
  # Count combinations of landing page and add_to_cart
  group_by(landing_page, add_to_cart) %>% 
  reframe(count = sum(count)) %>% 
  ungroup() %>%
  
  pivot_wider(names_from = add_to_cart, values_from = count, names_prefix = "add_to_cart_") %>% 
  
  replace(is.na(.), 0) %>% 
  
  # Keep only pages with a significant amount of add to cart events
  filter(add_to_cart_no > 100) %>% 
  
  # Calculate add to cart conversion rate
  mutate(add_to_cart_conv_rate = add_to_cart_yes / (add_to_cart_yes + add_to_cart_no)) %>%
  
  # Select only landing page and add to cart conversion rate columns
  select(landing_page, add_to_cart_conv_rate)

  # PURCHASE
purchase_conv_rate <- paths_with_funnel_steps %>% 
  
  filter(landing_page %in% unique_pages_view_item) %>% 
  
  group_by(landing_page, purchase) %>% 
  reframe(count = sum(count)) %>% 
  ungroup() %>%
  
  pivot_wider(names_from = purchase, values_from = count, names_prefix = "purchase_") %>% 
  
  replace(is.na(.), 0) %>% 
  
  filter(purchase_no > 100) %>% 
  
  mutate(purchase_conv_rate = purchase_yes / (purchase_yes + purchase_no)) %>%
  
  select(landing_page, purchase_conv_rate)

  # JOIN DATA
funnel_steps_joined <- view_item_conv_rate %>% 
  
  left_join(add_to_cart_conv_rate) %>% 
  
  left_join(purchase_conv_rate)

  # Data viz add_to_cart and purchase rate
funnel_steps_joined %>% 
  
  arrange(desc(count)) %>% 
  
  # Get top 15 landing pages
  slice(1:15) %>%
  
  # Remove basket page
  filter(landing_page != "/basket.html") %>%
  
  # Remove /Google Redesign/ from pages, so that text is more readable
  mutate(landing_page = landing_page %>% str_remove_all("\\/Google\\+Redesign\\/|\\/Google\\ Redesign\\/")) %>% 
  
  # select variables to plot
  ggplot(aes(add_to_cart_conv_rate, purchase_conv_rate)) +
  
  # add coordinates with size based on landing pages count
  geom_point(aes(size = count)) +
  
  # add landing pages to graph
  geom_text_repel(aes(label = landing_page),
                  size = 3) +
  
  # add diagonal line that cuts the plot in 2
  geom_abline(intercept = 0, slope = 0.33, linetype = "dashed", color = "red")+
  
  # change axis labels to percentages
  scale_y_continuous(labels = percent_format()) +
  scale_x_continuous(labels = percent_format()) +
  
  # modify label names
  labs(
    x = "Add to cart conv. rate",
    y = "Purchase rate",
    size = "Count of LPs",
    caption = "Author: Arben Kqiku",
    title = "Conversion rates of top 15 landing pages"
  )

# How do promotion views affect conversions? ----
paths_enriched %>% 
  
  # Label paths based on view_promotion event
  mutate(paths_with_view_promotion = case_when(
    path %>% str_detect("view_promotion") ~ "view_promotion",
    TRUE ~ "no view_promotion"
  )) %>% 
  
  # Label paths based on purchase event
  mutate(paths_with_purchase = case_when(
    path %>% str_detect("purchase") ~ "purchase",
    TRUE ~ "no purchase"
  )) %>% 
  
  # Calculate combined count of view_promotion and purchase events
  group_by(paths_with_view_promotion, paths_with_purchase) %>% 
  reframe(count = sum(count)) %>% 
  ungroup() %>% 
  
  # Calculate conversion rate
  group_by(paths_with_view_promotion) %>% 
  mutate(conv_rate = count / sum(count)) %>% 
  ungroup() %>% 
  
  # Extract conv. rate of view promotion Vs. no view promotion
  filter(paths_with_purchase == "purchase") %>% 
  
  select(paths_with_view_promotion, conv_rate)

# What happens after users sign in? ----
  # CLEAN DATA
sign_in_clean <- paths_enriched %>% 
  
  # Filter paths that contain a sign in
  filter(path %>% str_detect("signin")) %>% 
  
  # Label paths based on whether they start with sign in or not
  mutate(start_with_sign_in = case_when(
    path %>% str_detect("^\\/signin") ~ "yes",
    TRUE ~ "no"
  )) %>% 
  
  # Label paths based on purchase event
  mutate(purchase = case_when(
    path %>% str_detect("purchase") ~ "yes",
    TRUE ~ "no"
  )) %>% 
  
  # Remove the sign in
  mutate(after_sign_in = path %>% str_remove_all(".*\\/signin\\.html")) %>% 
  
  # Keep only the first step after sign in
  mutate(after_sign_in = after_sign_in %>% str_remove_all("^ >>> ") %>% str_remove_all(" >>> .*")) %>% 
  
  # If there is nothing after sign in, label it as an exit
  mutate(after_sign_in = ifelse(after_sign_in == "", "exit", after_sign_in))

  # WHAT HAPPENS AFTERWARDS
sign_in_clean %>%  
  
  group_by(after_sign_in) %>% 
  reframe(count = sum(count)) %>% 
  ungroup() %>%
  
  mutate(pct_count = count / sum(count)) %>% 
  
  arrange(desc(count))

  # PATHS THAT START WITH A SIGN IN
sign_in_clean %>% 
  
  group_by(start_with_sign_in) %>% 
  reframe(count = sum(count)) %>% 
  ungroup() %>% 
  
  mutate(pct_count = count / sum(count)) %>% 
  
  arrange(desc(count))

  # SIGN-IN AND PURCHASE
sign_in_clean %>% 
  
  # Count user paths that start with a sign in even with purchases
  group_by(start_with_sign_in, purchase) %>% 
  reframe(count = sum(count)) %>% 
  ungroup() %>% 
  
  # Calculate percentage of combination
  group_by(start_with_sign_in) %>% 
  mutate(pct_count = count / sum(count)) %>% 
  ungroup() %>% 
  
  arrange(desc(count)) %>% 
  
  # Remove count column
  select(-count) %>% 
  
  # Turn pct_count into a percentage column
  mutate(pct_count = percent(pct_count, accuracy = 0.1)) %>% 
  
  pivot_wider(names_from = purchase, values_from = pct_count, names_prefix = "purchase_")

