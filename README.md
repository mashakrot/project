# Renewable Energy Plant System

An application for monitoring and managing renewable energy sources, built using functional programming principles.

It tracks energy production from solar panels, wind turbines and hydropower plants. It collects sensor data, stores it to CSV, analyzes it statistically and alerts operators when something goes wrong.

## Features

- **Monitoring** - simulated sensors for solar, wind, and hydro sources with real-time status tracking
- **Data storage** - reads and writes energy records to CSV files
- **Analysis** - calculates mean, median, mode, range, and midrange; filters data by hour, day, week, or month; supports search and sorting
- **Alerts** - detects low output, equipment malfunctions, and maintenance needs with severity levels

## Running

install sbt and then

```bash
sbt compile
sbt run
```

Sample data is included in `src/main/resources/energy_data.csv`.

## Project structure

```
src/main/scala/reps/
├── models/       # EnergySource, EnergyData, AlertType
├── analysis/     # Statistics, Filter, Search
├── io/           # FileHandler, DataParser
├── monitoring/   # Sensor, AlertSystem, SystemMonitor
├── errors/       # ErrorHandling utilities
└── Main.scala    # CLI entry point
```


## FP concepts used

Tail recursion with @tailrec, higher-order functions, currying, immutable case classes, sealed traits with pattern matching, and Option/Try error handling.
