
# Number of tables is set and used to get a vector containing the number of the tables

cop_no_tables <- 4
cop_no_tables_seq <- seq(cop_no_tables)
cop_table_numbers <- glue('Table {cop_no_tables_seq}')

# Creates a list of notes that correspond to a particular table

cop_notes_list <- map(cop_no_tables_seq, ~ notes_select(cop_notes_import, .x))
names(cop_notes_list) <- glue('t{cop_no_tables_seq}')

cop_table_sources_reg <- c("CRIS",
                           "CRIS",
                           "CRIS",
                           "CRIS"
)

#blank revision for function to work
blank_revision <- rep(list(NULL), cop_no_tables)

# notes added to regular tables
cop_reg_notes <- pmap(list(cop_notes_list, cop_table_sources_reg, blank_revision),make_reg_notes)
names(cop_reg_notes) <- glue('cop_notes{cop_no_tables_seq}')

#Binding to use variable names instead of having to refer to the list
rlang::env_bind(rlang::current_env(), !!!cop_reg_notes)