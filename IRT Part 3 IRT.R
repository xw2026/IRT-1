#### Country Specific Models ####

## Models

# Morocco
mor_fit = mirt(data = na.omit(mor_wide) %>% select(R1S:V4S), 
               model = 3,
               method = "MHRM")

# Tanzania
tz_fit = mirt(data = na.omit(tz_wide) %>% select(R1S:V4S), 
              model = 3,
              guess = 0,
              method = "MHRM")
# Tunisia
tun_fit = mirt(data = na.omit(tun_wide) %>% select(R1S:V4S), 
               model = 3,
               guess = 0,
               method = "MHRM")

## Parameters

bind_cols(
  item = levels(combo_long$item),
  mor_disc = MDISC(mor_fit),
  mor_diff = MDIFF(mor_fit) %>% as.numeric(),
  tz_disc = MDISC(tz_fit),
  tz_diff = MDIFF(tz_fit) %>% as.numeric(),
  tun_disc = MDISC(tun_fit),
  tun_diff = MDIFF(tun_fit) %>% as.numeric()
)

#### Item Characteristic Curves from Multidimensional Difficulty and Discrim ####

icc_dat = tibble(
  item = rep(levels(combo_long$item), times = 3),
  country = rep(c("Morocco", "Tanzania", "Tunisia"), 
                each = length(levels(combo_long$item))),
  difficulty = c(MDIFF(mor_fit) %>% as.numeric(),
                 MDIFF(tz_fit) %>% as.numeric(),
                 MDIFF(tun_fit) %>% as.numeric()),
  discrimination = c(MDISC(mor_fit) %>% as.numeric(),
                     MDISC(tz_fit) %>% as.numeric(),
                     MDISC(tun_fit) %>% as.numeric())
) %>%
  expand(nesting(difficulty, discrimination, item, country),
         theta = seq(from = -6, to = 6, length.out = 100)) %>%
  mutate(p = brms::inv_logit_scaled(discrimination * (theta - difficulty)),
         item = factor(item, levels = levels(combo_long$item)))

icc_dat %>%
  ggplot(aes(x = theta, y = p, color = country)) +
  geom_line() +
  facet_wrap(~item, nrow = 4) +
  scale_color_manual(values = c("#a6cee3", "#1f78b4", "#b2df8a")) +
  labs(x = expression(theta~('trafficking victimization on logit scale')),
       y = expression(italic(p)(y==1))) +
  theme_classic() +
  theme(legend.position = "bottom",
        text = element_text(color = "black", size = 12, family = "serif"),
        legend.title = element_blank(),
        legend.text = element_text(size = 12),
        axis.text = element_text(size = 10, color = "black"),
        strip.text = element_text(face = "bold"))

ggsave("PRIF MIRT Item Response Characteristic Curves.png",
       height = 8, width = 6, units = "in")

### Specific Plots for CPE Brownbag

icc_dat %>%
  filter(item %in% c("PL1S", "PL3S", "V3S", "V4S")) %>%
  ggplot(aes(x = theta, y = p, color = country)) +
  geom_line() +
  facet_wrap(~item, nrow = 2) +
  scale_color_manual(values = c("#a6cee3", "#1f78b4", "#b2df8a")) +
  labs(x = expression(theta~('trafficking victimization on logit scale')),
       y = expression(italic(p)(y==1))) +
  theme_classic() +
  theme(legend.position = "bottom",
        text = element_text(color = "black", size = 12, family = "serif"),
        legend.title = element_blank(),
        legend.text = element_text(size = 12),
        axis.text = element_text(size = 10, color = "black"),
        strip.text = element_text(face = "bold")) + xlim(-4, 4)

ggsave("Brownbag Dimension 1.png", width = 4, height = 4, units = "in")

icc_dat %>%
  filter(item %in% c("R1S", "R2S", "EP2S")) %>%
  ggplot(aes(x = theta, y = p, color = country)) +
  geom_line() +
  facet_wrap(~item, nrow = 2) +
  scale_color_manual(values = c("#a6cee3", "#1f78b4", "#b2df8a")) +
  labs(x = expression(theta~('trafficking victimization on logit scale')),
       y = expression(italic(p)(y==1))) +
  theme_classic() +
  theme(legend.position = "bottom",
        text = element_text(color = "black", size = 12, family = "serif"),
        legend.title = element_blank(),
        legend.text = element_text(size = 12),
        axis.text = element_text(size = 10, color = "black"),
        strip.text = element_text(face = "bold")) + xlim(-4, 4)

ggsave("Brownbag Dimension 2.png", width = 4, height = 4, units = "in")

icc_dat %>%
  filter(item %in% c("DC1S", "FM1S", "FM3S", "DD1S")) %>%
  ggplot(aes(x = theta, y = p, color = country)) +
  geom_line() +
  facet_wrap(~item, nrow = 2) +
  scale_color_manual(values = c("#a6cee3", "#1f78b4", "#b2df8a")) +
  labs(x = expression(theta~('trafficking victimization on logit scale')),
       y = expression(italic(p)(y==1))) +
  theme_classic() +
  theme(legend.position = "bottom",
        text = element_text(color = "black", size = 12, family = "serif"),
        legend.title = element_blank(),
        legend.text = element_text(size = 12),
        axis.text = element_text(size = 10, color = "black"),
        strip.text = element_text(face = "bold")) + xlim(-4, 4)

ggsave("Brownbag Dimension 3.png", width = 4, height = 4, units = "in")
