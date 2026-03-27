
# Number of tables is set and used to get a vector containing the number of the tables

cop_no_tables <- 4
cop_no_tables_seq <- seq(no_tables)
table_numbers <- glue('Table {cop_no_tables_seq}')

# Creates a list of notes that correspond to a particular table

#Removing revision notices for now. Will handle later
notes_rev <- cop_notes_import %>% filter(str_detect(Lookup, "Revision"))
notes_no_rev <- cop_notes_import %>% filter(!str_detect(Lookup, "Revision"))

rev_notes_list <- map(cop_no_tables_seq, ~ notes_select(notes_rev, .x))
names(rev_notes_list) <- glue('t{cop_no_tables_seq}')
notes_list <- map(cop_no_tables_seq, ~ notes_select(notes_no_rev, .x))

table_sources_reg <- c("CRIS",
                       "CRIS",
                       "CRIS",
                       "CRIS"
                      )

# notes added to regular tables
reg_notes <- pmap(list(notes_list, table_sources_reg, rev_notes_list), make_reg_notes)
names(reg_notes) <- glue('cop_notes{cop_no_tables_seq}')

#Binding to use variable names instead of having to refer to the list
rlang::env_bind(rlang::current_env(), !!!reg_notes)