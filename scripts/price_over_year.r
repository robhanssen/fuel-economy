source("defaults.r")

load("Rdata/fuel.Rdata")


time_averaged_price_plot <- function(dat, min_year = 2014) {
    dat <- filter(dat, year >= min_year) %>%
        rename(gas_price = price) %>%
        mutate(year = year(date), x = 1) %>%
        mutate(
            av_price_gas = cumsum(gas_price) / cumsum(x),
            .by = year
        )

    price_col <- "av_price_gas"
    weekly_price_col <- "gas_price"
    price_label <- "Gas price (in $/gallon)"

    last_by_year <-
        slice_max(dat, date, by = year, n = 1) %>%
        filter(year >= min_year)

    max_by_year <-
        slice_max(dat, !!sym(price_col), by = year, n = 1) %>%
        filter(year >= min_year)

    min_max_data <-
        bind_rows(
            fuel %>%
                slice_min(price, by = year, n = 1) %>% mutate(type = "min"),
            fuel %>%
                slice_max(price, by = year, n = 1) %>% mutate(type = "max")
        ) %>%
        mutate(gas_price = price) %>%
        filter(year >= min_year)

    dat %>%
        filter(year >= min_year) %>%
        ggplot(aes(x = date, y = !!sym(price_col), group = year)) +
        geom_line() +
        geom_point(
            aes(y = !!sym(weekly_price_col)),
            size = .05, alpha = .4, color = "darkgreen"
        ) +
        geom_point(
            data = min_max_data,
            aes(y = !!sym(weekly_price_col), color = type),
            size = 3, alpha = 1, shape = 10
        ) +
        geom_text(data = last_by_year, aes(label = scales::dollar(!!sym(price_col))), hjust = 0.5, vjust = 2) +
        geom_point(data = last_by_year) +
        geom_point(data = max_by_year, color = "red") +
        geom_text(
            data = max_by_year,
            color = "red", aes(label = scales::dollar(!!sym(price_col))),
            hjust = 0.5, vjust = -1
        ) +
        scale_y_continuous(labels = scales::label_dollar(accuracy = 0.01)) +
        labs(
            x = NULL,
            y = price_label
        )
}

year_g <- time_averaged_price_plot(fuel, min_year = 2016) +
    labs(
        title = "Time-weighed average gas prices over the years"
    )

ggsave("graphs/time_averaged_gas_prices.png", plot = year_g, width = 12, height = 6)
