# data/raw

The original files from NOAA, exactly as we downloaded them on November 6, 2026. Please do not edit these by hand. Everything we change is done in `scripts/01_clean_data.R`, which writes the cleaned file to `data/arizona_weather.csv`.

The file has daily high (`TMAX`) and low (`TMIN`) temperatures in degrees Fahrenheit for four stations: Phoenix, Tucson, Flagstaff and Yuma. Yuma is removed during cleaning because its record ends in 1996.
