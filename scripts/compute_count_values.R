# Count values from COUNT_VALUE_SEASONS -> data/count_values.csv (R/04_decompose.R).
# Run from the project root.
for (f in sort(list.files("R", pattern = "^[0-9]{2}_.*[.]R$", full.names = TRUE))) source(f)
print(run_count_values(), digits = 3)
