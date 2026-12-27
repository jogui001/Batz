#' One ARU list from the Survey123 forms, log files and vetting sheets
#'
#' Merges all the Survey123 forms of the ARU site visits (habitat assessment /
#' deployment, quadrant, maintenance and retrieval) into one Excel workbook
#' per project with the Batz headers, then loads the project's ARU list from
#' an earlier session, if there is one, and adds what is new: first from the
#' forms, then from the Song Meter log files and vetting sheets, which are
#' also used to find missing forms, log files and vetting sheets. In the
#' earlier list only blank cells are filled and \code{$date.end} moved later;
#' nothing else is replaced.
#'
#' @param aru.list (optional, default = \code{NULL}) The ARU list to update.
#'   \code{NULL}: the newest file of the project matching
#'   \code{load.pattern_aru.list} in \code{dir.load} or \code{dir.save}
#'   (Details, "Which ARU list"); without one, a new list is made. The path
#'   of a file, a data frame (or a list holding one): that list is used.
#'   \code{FALSE}: a new list is made, earlier files are not looked at. With
#'   several projects, a list given here needs \code{$project.name}.
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. The projects placed
#'   into the output files: one or more project names (a vector, or one text
#'   with names separated by ";"), matched to \code{$project.name} ignoring
#'   case and spaces. Records of other projects are left out. Blank = every
#'   project in the files (including \code{"unknown.check"}). A name not in
#'   the files stops the run, listing the projects found.
#'   The log files and vetting sheets have no project name: they belong to
#'   this project. Blank with no forms = \code{"unknown.check"} (NOTE).
#' @param dir.load (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder searched for the
#'   Survey123 exports, log files, vetting sheets and earlier ARU lists.
#'   \code{dir.load} may be one folder or several (e.g. \code{c(wd.in, wd.out)});
#'   every folder must exist, and a file found more than once is read once.
#' @param dir.sub (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Also search sub-folders of
#'   \code{dir.load}.
#' @param load.pattern (optional, default = \code{c("*aruHabitat*.xlsx", "*aruRetrieval*.xlsx", "*aruDeployment*.xlsx", "*aruMaintenance*.xlsx", "*aruHabitat*.csv", "*aruRetrieval*.csv", "*aruDeployment*.csv", "*aruMaintenance*.csv")}) Character vector of file-name patterns (wildcards
#'   \code{*} and \code{?}), default \code{c("*aruHabitat*.xlsx",
#'   "*aruRetrieval*.xlsx", "*aruDeployment*.xlsx", "*aruMaintenance*.xlsx",
#'   "*aruHabitat*.csv", "*aruRetrieval*.csv", "*aruDeployment*.csv",
#'   "*aruMaintenance*.csv")}. A file is read when its name matches any of
#'   them (case ignored) and ends in \code{.xlsx}, \code{.xls} or
#'   \code{.csv}. Excel lock files (\code{~$...}) are skipped. Each sheet of
#'   a workbook, and each CSV file, is one table.
#'   These are the Survey123 forms; \code{NULL}: no forms are read.
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Folder the workbooks
#'   and ARU lists are written to (created if needed).
#' @param date.buffer (optional, default = \code{"1 month"}) \code{"1 month"} (default), \code{"none"},
#'   \code{"<N> month"} (e.g. \code{"2 month"}; \code{"month"} = \code{"1
#'   month"}) or \code{"year"}. Sets \code{$sunregion_date.start} and
#'   \code{$sunregion_date.end} of a new
#'   list, and of rows added with a sun region of their own. \code{"none"}: the site's
#'   own \code{$date.start} and \code{$date.end}. \code{"1 month"}: the
#'   first day of the month of the project's earliest \code{$date.start}, and
#'   the last day of the month of its latest \code{$date.end}. \code{"<N>
#'   month"}: as \code{"1 month"}, extended by N - 1 more months at each end.
#'   \code{"year"}: January 1 of the year of the project's earliest
#'   \code{$date.start} and December 31 of the year of its latest
#'   \code{$date.end}.
#' @param generate.arulist (optional, default = \code{TRUE}) Logical, default
#'   \code{TRUE}. \code{FALSE}: only the Survey123 workbook is made.
#' @param header.combo (optional, default = \code{c("project.name", "aru.name")}) Character, default \code{c("project.name", "aru.name")}.
#'   Headers whose unique combinations define a site: used for the
#'   deployment date (Details) and passed to
#'   \code{\link{batz.prep_consolidate.globalID}}.
#' @param header.dates (optional, default = \code{c("date.habitat.assessment", "date.deployment", "date")}) Character, default \code{c("date.habitat.assessment",
#'   "date.deployment", "date")}. Passed to
#'   \code{batz.prep_consolidate.globalID()}: date headers used to find
#'   each site's earliest record (also for the deployment date, Details).
#' @param header.uniqueid (optional, default = \code{c("globalid")}) Character, default \code{c("globalid")}. Passed to
#'   \code{batz.prep_consolidate.globalID()}: the unique-ID header.
#' @param load.pattern_aru.list (optional, default = \code{c("*arulist.xlsx", "*arulist.csv")}) File-name
#'   pattern(s) of earlier ARU lists, used when \code{aru.list = NULL}.
#' @param load.pattern_sm.logs (optional, default = \code{c("*A_Summary.txt", "*B_Summary.txt")}) File-name
#'   pattern(s) of the Song Meter log files; each must end in \code{.txt}.
#'   \code{NULL}: log files are not read.
#' @param load.pattern_vett.sheets (optional, default = \code{"*_FinalVetted.csv"}) File-name
#'   pattern(s) of the vetting sheets; each must end in \code{.csv}.
#'   \code{NULL}: vetting sheets are not read.
#' @param netting_aru.names (optional, default = \code{NULL}) Character vector, default \code{NULL}. The
#'   \code{$aru.name}s of ARUs set up at the nets while capturing bats and
#'   taken down when capture finishes, e.g. \code{c("NET-LUNK-E",
#'   "NET-LUNK-W")} (case and outer spaces ignored). Their
#'   \code{$aru.schedule} is \code{"net.monitoring"}. A name not found in
#'   the files gives a NOTE.
#' @param netting_sheets (optional, default = \code{NULL}) Character vector, default \code{NULL}. File-name
#'   pattern(s) (wildcards \code{*} and \code{?}) of the vetting sheets that
#'   hold the net ARUs, e.g. \code{"*Acoustics_Net_*"}. Every ARU name in
#'   those sheets is added to \code{netting_aru.names}. Only files that also
#'   match \code{load.pattern_vett.sheets} are looked at.
#' @param project.merged (optional, default = \code{FALSE}) \code{FALSE} (default), \code{TRUE} or
#'   \code{"BOTH"}. \code{FALSE}: one workbook for each project.
#'   \code{TRUE}: one workbook with all the projects.
#'   \code{"BOTH"}: one workbook for each project and one with all the
#'   projects. In file names, a project's name is spelled as in the data,
#'   with spaces as "-" and characters Windows does not allow removed.
#' @param save.name (optional, default = \code{NULL}) Character, default \code{NULL}: each workbook is named
#'   \verb{<project.name>_aru.site.metadata_<YYYYMMDDHHMMSS>.xlsx}, and the
#'   all-projects workbook \verb{Multipleprojects_aru.site.metadata_<YYYYMMDDHHMMSS>.xlsx}
#'   (\verb{<YYYYMMDDHHMMSS>} = time of the run). A name given here replaces
#'   the \verb{aru.site.metadata_<YYYYMMDDHHMMSS>} part:
#'   \verb{<project.name>_<save.name>.xlsx} and
#'   \verb{Multipleprojects_<save.name>.xlsx} (a name without an
#'   \code{.xlsx} ending gets \code{.xlsx} in place of its extension).
#' @param sunregion (optional, default = \code{"discrete"}) \code{"discrete"} (default) or \code{"pooled"}: the
#'   sun regions of a new list. \code{"discrete"}: \code{$sunregion} is the
#'   \code{$aru.name}, at the coordinates of its first deployment.
#'   \code{"pooled"}: the project name, at the central point (mean longitude
#'   and latitude) of all the ARU names. A list being updated keeps its own
#'   (Details, "Updating").
#' @param survey123.forms_new.headers (optional, default = \code{NA}) \code{NA} (default), the path to a workbook laid out like
#'   \code{Survey123_aruforms all headers.xlsx}, a data frame, or a named list
#'   of data frames. New form versions / tabs / choices to add to the internal
#'   Survey123 forms database for this run (see
#'   Details, "Adding forms").
#' @param time.zone (optional, default = \code{"America/New_York"}) Character, default \code{"America/New_York"}.
#'   \code{$time.zone} of the rows added.
#' @param beep.finished (optional, default = \code{"FALSE"}) Sounds played when
#'   the function finishes (needs the beepr package). A vector of 1 or 3
#'   elements, each \code{"TRUE"} / \code{"T"}, \code{"FALSE"} / \code{"F"} or a
#'   number from 0 to 11. The 3 positions are, in order: success (no
#'   problems), mixed (finished, but an R warning, a \code{WARNING} line or a
#'   \code{NOTE} that something was skipped, dropped, not read, not found,
#'   not made or missing) and failure (stopped with an error; for the plot
#'   functions also when no plot is made). \code{"TRUE"} plays the default
#'   sound (success 4 "complete", mixed 6 "ready", failure 9 "wilhelm");
#'   \code{"FALSE"} or \code{0} plays nothing; 1 to 11 plays that beepr sound.
#'   One element sets all three: \code{"FALSE"} no sounds, \code{"TRUE"} the
#'   default sounds, a number that sound for all three. E.g.
#'   \code{c("FALSE", "TRUE", 7)}: nothing on success, 6 on mixed, 7 on
#'   failure. Quote \code{"TRUE"} / \code{"FALSE"} when mixing them with
#'   numbers (\code{c(TRUE, 7, FALSE)} is read by R as \code{c(1, 7, 0)}).
#'   Any other value stops the function with "beep.finished requires a
#'   vector with either 1 element or 3 elements made up of "T"/"F" and/or
#'   "TRUE"/"FALSE" and/or numbers between 0 to 11".
#'
#' @return Invisibly, a list. From the forms: one data frame per form type
#'   (\code{$quad}, \code{$habitat}, \code{$service}, plus any tab added
#'   through \code{survey123.forms_new.headers}), \code{$deployment.history},
#'   \code{$aru.scheduals}, \code{$log} (one row per sheet read:
#'   \code{$file}, \code{$sheet}, \code{$tab}, \code{$form.version},
#'   \code{$rows}, \code{$headers.matched}, \code{$headers.not.used}),
#'   \code{$headers.db} (the Survey123 forms database used) and \code{$file}
#'   (the workbooks written, named by project); left out when no form was
#'   read. Then \code{$arulist} (the updated ARU list of every project,
#'   \code{$project.name} first), \code{$deployment.check} (Details, "What is
#'   missing"), \code{$records.log} (one row per deployment in the log files
#'   and vetting sheets) and \code{$file.arulist} (the ARU list files
#'   written, named by project).
#'
#' @details
#' \strong{Workflow.} start: \code{batz.prep_survey123.aru.list()} ->
#' \code{\link{batz.generate_suntimes.arulist}()} /
#' \code{\link{batz.merge_vetted.acoustics}()} ->
#' \code{\link{batz.generate.pltfr_bat.calls}()} -> \code{batz.plot.*}. Its
#' Survey123 workbook is also the input of
#' \code{\link{batz.generate_aru.appendix}()} and
#' \code{\link{batz.generate.pltfr_sm4}()}. It replaces
#' \code{batz.merge_sitevisit.acoustics()} and
#' \code{batz.generate.aru.list_log.vettsheets()}.
#'
#' \strong{Steps.}
#' \enumerate{
#'   \item The Survey123 forms are merged and the project workbooks written.
#'   \item The project's ARU list is loaded ("Which ARU list").
#'   \item It is updated from the forms.
#'   \item It is then updated from the log files and vetting sheets:
#'     deployments with no form are added, and what is missing is reported.
#'   \item The updated list is saved as a new file; the earlier file is not
#'     changed.
#' }
#' Any of the inputs may be missing: with no forms the list comes from the
#' log files and vetting sheets, with no log files or vetting sheets from the
#' forms.
#'
#' \strong{Which ARU list.} A file belongs to the project its name starts
#' with (\verb{KAWW_<YYYYMMDDHHMMSS>.arulist.xlsx}). The newest is used, by
#' the date-time in its name, else the time it was saved. When one project
#' is run and no file has its name, the newest file listing one of the same
#' ARUs is used. The file used is printed.
#' \verb{Multipleprojects_*} files are not picked up.
#'
#' \strong{Updating.} A deployment found in the forms, log files or vetting
#' sheets is in the list when a row of the same \code{$aru.name} (case and
#' spaces ignored) has dates that overlap it.
#' \itemize{
#'   \item In the list: only its blank cells are filled. A blank
#'     \code{$date.end} is filled from a retrieval form, not from recordings:
#'     the ARU may still be out.
#'   \item In the list, but running past its \code{$date.end}: the
#'     coordinates are compared. Within 50 m (or with none to compare) it is
#'     the same record and \code{$date.end} moves. Over 50 m the ARU was
#'     moved: the days after the listed \code{$date.end} become a new record.
#'     When the row's \code{$date.end} is blank, it is filled with the day the
#'     ARU was at the other place. Recordings that carry on from the day a row
#'     ends, within 50 m, continue that row.
#'   \item Over 50 m away during all the listed dates: the ARU did not move,
#'     the coordinates disagree. The row is kept (\code{$date.end} still
#'     moves) and the distance reported.
#'   \item Not in the list (a new ARU, or new dates of a listed ARU): a row
#'     is added. New dates of a listed ARU take its sun region, and its
#'     \code{$aru.label} and \code{$aru.site} when within 50 m; at a new place
#'     \code{$aru.label} = \code{$aru.name}, as for a new ARU. A new ARU
#'     takes the list's sun region when all its rows share one, else its own.
#'   \item Every date moved and record added is in the \code{log} tab
#'     (\code{DATE MOVED}, \code{DATE FILLED}, \code{NEW RECORD}, with the
#'     distance) and in \code{$changes} of the \code{deployment.check} tab.
#'   \item \code{$aru.label}, \code{$aru.site}, \code{$sunregion}, the
#'     coordinates, \code{$date.start} and every other value in the list, extra
#'     columns included, are never replaced. Forms or recordings before
#'     \code{$date.start} are reported. A NOTE names deployments outside their
#'     \code{$sunregion_date.start} to \code{$sunregion_date.end}.
#'   \item A row deleted from the list by hand is added again while its form,
#'     log file or vetting sheet is still in \code{dir.load}.
#' }
#'
#' \strong{Deployments in the forms.} A habitat record starts a deployment
#' (\code{$date.deployment}) and the last retrieval before the next one ends
#' it. Another habitat record while the ARU is still out is the same
#' deployment within 50 m; farther away the ARU was moved, and a new
#' deployment starts.
#'
#' \strong{ARU list columns.} \code{$aru.name}, \code{$aru.label},
#' \code{$aru.site}, \code{$longitude}, \code{$latitude},
#' \code{$date.start}, \code{$date.end}, \code{$aru.schedule},
#' \code{$time.zone}, \code{$sunregion}, \code{$sunregion.longitude},
#' \code{$sunregion.latitude}, \code{$sunregion_date.start},
#' \code{$sunregion_date.end}, then any other column of the earlier list.
#' Dates are m/d/Y, e.g. \code{6/26/2026}. From the forms,
#' \code{$aru.site} is the form's \code{$site} when it has one, and
#' \code{$aru.schedule} the schedule(s) of the deployment history, separated
#' by "; ". From recordings, \code{$date.start} is the first monitoring night
#' (noon to noon) and \code{$date.end} the calendar date of the last record.
#'
#' \strong{What is missing (\code{deployment.check}).} One row per row of the
#' ARU list: \code{$status} (\code{"in aru.list"} or \code{"new from ..."}),
#' \code{$changes} (blank cells filled, dates moved, records added),
#' \code{$form.deployment}, \code{$form.retrieval}, \code{$log.file},
#' \code{$vetting.sheet} (\code{"yes"}, \code{"MISSING"}, or \code{"not
#' checked"} when no file of that kind was read), \code{$record.start},
#' \code{$record.end}, \code{$nights.count} (monitoring nights recorded) and
#' \code{$check} (dates that differ; a recorded ARU without a form at the
#' place and dates of a form without recordings, often a misspelled name).
#' \code{"MISSING"} means not in the folders read this time. NOTEs list them.
#'
#' \strong{Files.}
#' \verb{<project.name>_aru.site.metadata_<YYYYMMDDHHMMSS>.xlsx}: tabs
#' \code{quad}, \code{habitat}, \code{service}, \code{deployment history},
#' \code{aru.scheduals}, \code{function.inputs}, \code{log}.
#' \verb{<project.name>_<YYYYMMDDHHMMSS>.arulist.xlsx}: tabs \code{data} (the
#' ARU list), \code{deployment.check}, \code{previous.list} (the list that
#' was updated), \code{function.inputs}, \code{log}.
#'
#' \strong{Deployments in the log files and vetting sheets.} Log files show every night an ARU ran, so
#' they decide the deployments:
#' \itemize{
#'   \item Two log files of one name are the same deployment when no night is
#'     missing between them and they are within 50 m (e.g. the A and B card,
#'     or a card change). Otherwise they are separate deployments.
#'   \item Within one log file, a new deployment starts after more than 7
#'     nights without a record, or when the coordinates move over 50 m. A
#'     shorter gap is taken as the ARU not running.
#'   \item Vetted recordings on the night before or after a deployment
#'     lengthen it. Vetted recordings on other nights without a log file are
#'     deployments of their own, split at gaps of more than 7 nights or moves
#'     over 50 m, and are named in a NOTE: a vetting sheet only shows nights
#'     with recordings, so their real dates may be wider.
#' }
#' Every row of one \code{$aru.name} has the same \code{$sunregion.longitude}
#' and \code{$sunregion.latitude} (its first deployment's), so
#' \code{\link{batz.generate_suntimes.arulist}} gives its deployments the
#' same sun times each night.
#' A NOTE names ARUs whose deployments are more than 1 km apart.
#'
#' \strong{Shared sites (\code{$aru.site}).} ARU names that were at the same
#' place at different times get the same \code{$aru.site}; each keeps its own
#' \code{$aru.label}. They must be within 100 m of each other, never deployed
#' at the same time, and have names starting with the same 3 characters; net
#' ARUs (\code{netting_aru.names}, \code{netting_sheets}) are left out. The
#' site is the first deployment's name without its ending number (e.g.
#' \code{VVIEW003} and \code{VVIEW013} = \code{VVIEW}), or its whole name when
#' an ARU at another place would give the same text. A NOTE lists them.
#'
#' \strong{Recording schedule (\code{$aru.schedule}).}
#' \itemize{
#'   \item Net ARUs (\code{netting_aru.names}, \code{netting_sheets}):
#'     \code{"net.monitoring"}.
#'   \item Other ARUs: the times in the deployment's log files are compared,
#'     night by night, with every schedule of the \code{aru.scheduals} tab of
#'     Batz_reference_db. A night fits a schedule when at least 90% of the
#'     minutes recorded or scheduled are in both. With 3 nights or more the
#'     first and last are left out (put out late, batteries running down). The
#'     schedule with the most fitting nights is used when it fits at least
#'     80% of them.
#'   \item Blank, with a NOTE, when no schedule fits, or when there is no log
#'     file: a vetting sheet shows when bats were recorded, not when the ARU
#'     was on.
#' }
#'
#' \strong{Survey123 forms.} The Survey123 forms database (a list of data
#' frames, one per tab; kept in Batz_reference_db, tabs
#' \code{DB_s123.forms.quad}, \code{DB_s123.forms.habitat},
#' \code{DB_s123.forms.service}, \code{DB_s123.forms.Choices}) holds the same
#' content as \code{Survey123_aruforms all
#' headers.xlsx}: for tabs \code{quad}, \code{habitat}, \code{service}, the
#' Batz header (\code{batz.headers}), the tab-qualified header
#' (\code{aru.<tab>_batz.headers}, e.g. \code{aru.quad$aru.name}, since some
#' tabs share a header that different functions such as
#' \code{batz.generate_aru.appendix()} use at different times) and one column
#' per form version (e.g. \code{forest_2026}, \code{inland_2026},
#' \code{service_2026}) giving that version's Survey123 header. Tab
#' \code{Choices}: \code{$list_name}, \code{$name} (the Survey123 code) and
#' \code{$label} (the cleaned-up text). Output Batz headers are lower case
#' (e.g. \code{objectid}, \code{globalid}, \code{parentglobalid},
#' \code{vegetation.tree_tree1.dbh}). A sheet that already has Batz headers
#' may use the old spellings \code{measurment.units} /
#' \code{microphone.callibration_value} (and the others in
#' \code{survey123.ref.renamed()}); they are read as the corrected headers.
#'
#' \strong{Adding forms (\code{survey123.forms_new.headers}).} Each tab given is merged into the
#' database for this run: tabs \code{quad}, \code{habitat}, \code{service} and
#' \code{Choices} add their versions / choices to the existing ones (a version
#' already in the database is replaced), and any other tab becomes a new form
#' type (and a new tab in the output). Every header tab needs at least three
#' columns: \code{batz.headers}, \code{aru.<tabname>_batz.headers} (any column
#' whose name starts with \code{aru.} and contains \code{_batz.headers}, case
#' ignored; it is renamed to \code{aru.<tabname>_batz.headers}) and one or
#' more form-version columns. The tab name comes from the sheet / list-element
#' name, else from the \code{aru.<tab>$} prefix of the tab-qualified headers.
#' A \code{Choices} tab needs \code{list_name}, \code{name} and \code{label}.
#' The package's own copy is not changed.
#'
#' \strong{How each form is read.}
#' \enumerate{
#'   \item One empty data frame per form type, with \code{$form.version}
#'     first, then each Batz header once (in the database's order).
#'   \item Every sheet of every matching workbook, and every matching CSV
#'     file, is compared with each form
#'     version's Survey123 headers (and with the Batz headers themselves),
#'     ignoring case, spaces and punctuation. Survey123's own system fields
#'     (ObjectID, GlobalID, ParentGlobalID, CreationDate, Creator, EditDate,
#'     Editor, x, y) are in every form and are not counted. The version with
#'     the most matching headers is used, when at least 3 headers and at
#'     least half of the sheet's other headers match; other sheets (e.g.
#'     \code{repeat_photo_1}) are skipped with a NOTE.
#'   \item Headers missing from a sheet are left blank (versions gain and
#'     retire headers). Columns the database doesn't list are not carried
#'     over; they are named in a NOTE and in \code{$log$headers.not.used}.
#'     When two Survey123 columns share a Batz header (e.g. \code{Site Name}
#'     and \code{Specify Other Site} both give \code{aru.name}) the first
#'     non-blank value is used, and \code{"other"} is replaced by the
#'     "specify" value. When a sheet's headers include both \code{aru.name}
#'     and \code{site} (case, spaces and punctuation ignored), both are kept:
#'     \code{$aru.name} from the \code{aru.name} column and \code{$site}
#'     from the \code{site} column, and that tab gets a \code{$site} column
#'     just after \code{$aru.name} (blank for sheets without it).
#'   \item The sheet's rows are appended to that form type's data frame with
#'     \code{$form.version} = the version name (e.g. \code{inland_2026}); a
#'     sheet that already has Batz headers keeps its own \code{$form.version}
#'     (else \code{"batz.headers"}).
#'   \item Project names are filled in; with \code{project.name}, records of
#'     other projects (including \code{"unknown.check"}) are left out (a line
#'     per tab gives how many), and a name not in the files stops the run
#'     listing the projects found. Blank deployment dates are filled,
#'     the habitat \code{$date} is set and the consolidated GlobalID is
#'     added (below). A column whose type differs between files becomes text.
#'   \item DBH of trees and snags with more than one trunk (below).
#'   \item \code{"_other"} values go into their base header (below).
#'   \item The deployment history and recording schedules are added
#'     (below).
#'   \item The workbooks set by \code{project.merged} are written, one tab
#'     per form type, with the \code{openxlsx} package.
#' }
#' Values are copied as they are; Survey123 codes are not changed to their
#' Choices labels.
#'
#' \strong{CSV files.} A CSV file is read as text (UTF-8, with a Latin-1
#' fallback) and treated like one sheet; its \code{$log$sheet} is the file
#' name without \code{.csv}. A column whose values are all dates or
#' date-times (e.g. \code{6/26/2026 3:45:12 PM}, \code{2026-06-26 15:45:12})
#' is read as a date-time, like the same column in a workbook. For the
#' project name (below), the CSV files in one folder count as one file, so a
#' quadrant CSV finds its project name in the habitat CSV beside it.
#'
#' \strong{Workbooks that can't be opened.} Each file is checked before it is
#' read, and the run stops with a plain message when it is:
#' \itemize{
#'   \item open in Excel (its \code{~$} lock file is in the folder, or the
#'     file can't be read): "<file> is open in another program and cannot be
#'     loaded. Close it and re-run code.";
#'   \item 0 bytes (e.g. a OneDrive file that hasn't finished downloading);
#'   \item password-protected (or an old \code{.xls} saved with an
#'     \code{.xlsx} ending);
#'   \item not a real \code{.xlsx} (damaged, or another file type renamed).
#' }
#' A workbook that passes these checks but still can't be unzipped gets the
#' "open in another program" message plus a note that it may be damaged.
#'
#' \strong{Project name from the same file.} Every tab gets
#' \code{$project.name} (added just before \code{$aru.name} where a tab has
#' none, e.g. \code{quad}). A record with no project name takes it from a
#' record in another tab (sheet) of the same input file that shares, in this
#' order: a GlobalID (any header containing "globalid", so a quadrant's
#' \code{parentglobalid} finds its habitat record's \code{globalid}), a site
#' (\code{site} / \code{site.name}), or an \code{aru.name}. When several
#' project names match, the most common is used. Records with no match get
#' \code{"unknown.check"}, and the run prints how many there are.
#'
#' \strong{Deployment date.} A record with \code{$date.habitat.assessment}
#' but a blank \code{$date.deployment} gets \code{$date.deployment} =
#' \code{$date.habitat.assessment} when no other record of the same site
#' (the \code{header.combo} headers, e.g. project and ARU, in any tab) has an
#' earlier date (the first non-blank of \code{header.dates}). A NOTE gives
#' the number of records filled. This is done before the consolidated
#' GlobalID, so the copied date counts there.
#'
#' \strong{Habitat date.} In the \code{habitat} tab, \code{$date} is
#' always set to the earlier of \code{$date.habitat.assessment} and
#' \code{$date.deployment} (after the deployment date above is filled),
#' with the time removed, as text \code{"YYYY-MM-DD"} (e.g.
#' \code{"2026-05-10"}); blank when both are blank. Any value from the
#' Survey123 field \code{Date_YYYYMMDD} is replaced.
#'
#' \strong{Consolidated GlobalID.} After the merge,
#' \code{batz.prep_consolidate.globalID()} is run on the merged tabs
#' that have rows, with \code{header.combo}, \code{header.uniqueid} and
#' \code{header.dates}: the GlobalID of each site's earliest record (across
#' all tabs) is added to every record of that site as
#' \code{$globalid_consolidate}, just after \code{$globalid}. A tab without all
#' the \code{header.combo} headers is left unchanged (NOTE).
#'
#' \strong{"_other" headers.} For every header ending in \code{"_other"}
#' (e.g. \code{$equipment.replace_other}, \code{$action.performed_other}),
#' its value goes into the base header: the name without \code{"_other"}, or
#' one differing only by a plural "s" (\code{$action.performed_other} goes
#' into \code{$actions.performed}). An \code{"other"} entry in the base
#' value is replaced by it; a blank base takes it; otherwise it is added
#' after \code{"; "} (or \code{","} when the base list uses commas). The
#' \code{"_other"} column is then removed. A NOTE names the headers merged.
#'
#' \strong{Deployment history.} Each workbook gets two more tabs:
#' \itemize{
#'   \item \code{deployment history} (\code{$deployment.history} in R): one
#'     row per deployment (each habitat record: \code{$visit.reason}
#'     \code{"deployment"}, \code{$date} = \code{$date.deployment},
#'     \code{$actions.performed} \code{"Deployment; Habitat Assessment"}) and
#'     per site visit (each service record; a blank
#'     \code{$actions.performed} takes \code{$visit.reason}), ordered by
#'     project, site and date, with the headers \code{$form.version},
#'     \code{$objectid}, \code{$globalid}, \code{$globalid_consolidate},
#'     \code{$date}, \code{$time}, \code{$project.name},
#'     \code{$aru.name}, \code{$site} (\code{$aru.name} when the form has
#'     no site), \code{$longitude}, \code{$latitude}, \code{$state},
#'     \code{$visit.reason}, \code{$personnel.bri}, \code{$notes},
#'     \code{$aru.serial}, \code{$microphone.serial},
#'     \code{$aru.schedule}, \code{$power.serial}, \code{$hobo.serial},
#'     \code{$actions.performed}, \code{$equipment.replace},
#'     \code{$aru.serial_new}, \code{$microphone.serial_new},
#'     \code{$aru.schedule_new}, \code{$aru.moved},
#'     \code{$hobo.serial_new}, \code{$microphone.calibration_value},
#'     \code{$power.serial_new}, \code{$personnel.other},
#'     \code{$creationdate}, \code{$creator}, \code{$editdate},
#'     \code{$editor}. Headers a form doesn't have are blank.
#'   \item \code{aru.scheduals}: the rows of the \code{aru.scheduals} tab of
#'     Batz_reference_db for the schedules in the deployment history (the
#'     project's own, in a project's workbook): \code{$survey123.name},
#'     \code{$header.name}, \code{$header.value}, \code{$aru.schedule},
#'     \code{$aru.schedule_divisions}, \code{$frequencey},
#'     \code{$time.on}, \code{$time.off}, \code{$recording.type},
#'     \code{$recording.interval}.
#' }
#' A record's schedule comes from the \code{aru.scheduals} tab: a row
#' applies when its \code{$survey123.name} (without the
#' \code{"survey123."} / \code{"survey123_"} start) is the tab name (e.g.
#' \code{habitat}) or the record's \code{$form.version}, its
#' \code{$header.name} is one of the record's headers, and its
#' \code{$header.value} is the record's value (or one entry of a list),
#' ignoring case, spaces and dash type (so \code{"Summer - Acoustic"} gives
#' \code{USFWS.compliance}). A record's own \code{$aru.schedule} naming a
#' schedule is used when no row matches. \code{$aru.schedule} of every row
#' is the schedule in effect at the site (set at deployment); a site visit
#' whose own schedule differs gives the new one in \code{$aru.schedule_new}.
#' Rows with no schedule are named in a NOTE.
#'
#' \strong{DBH of trees and snags.} For \code{$vegetation.tree_tree1.dbh},
#' \code{$vegetation.tree_tree2.dbh}, \code{$vegetation.tree_tree3.dbh},
#' \code{$vegetation.snag_snag1.dbh}, \code{$vegetation.snag_snag2.dbh} and
#' \code{$vegetation.snag_snag3.dbh}, any column with the same name plus a
#' number (e.g. \code{$vegetation.tree_tree1.dbh2},
#' \code{$vegetation.tree_tree1.dbh3}) or \code{_other}
#' (\code{$vegetation.tree_tree1.dbh_other}) is merged into it: the
#' non-blank values, in the order dbh, dbh2, dbh3, ..., dbh_other, separated
#' by ";" (e.g. \code{"6;8;10"}), and the extra columns are removed. A new
#' column \code{<name>.overall} (e.g. \code{$vegetation.tree_tree1.dbh.overall})
#' is placed right after each one: the square root of the sum of the squared
#' DBH values, to 3 decimals (6, 8 and 10 give
#' \eqn{\sqrt{6^2 + 8^2 + 10^2}} = 14.142; one value gives that value).
#' Values that are not numbers are left out of \code{.overall}.
#' Survey123's own average columns (\code{$vegetation.tree_tree1.dbh_average},
#' \code{tree2}, \code{tree3}) are removed.
#'
#' \strong{Survey123 field names.} Batz headers for some long Survey123
#' fields: \code{tree.1/2/3.average.dbh} become
#' \code{vegetation.tree_tree1/2/3.dbh_average} (removed from the output,
#' see "DBH of trees and snags");
#' \code{identify.the.species.of.the.3.saplings.closest.to.the.center.mic.point.}
#' becomes \code{vegetation.sapling_species};
#' \code{select.any.equipment.that.needs.to.be.replaced.} becomes
#' \code{equipment.replace}; \code{specify.other.equipment.} becomes
#' \code{equipment.replace_other}; \code{specify.other.action.performed}
#' becomes \code{action.performed_other}.
#'
#' @seealso \code{\link{batz.generate_suntimes.arulist}},
#'   \code{\link{batz.prep_consolidate.globalID}},
#'   \code{\link{batz.merge_vetted.acoustics}}
#'
#' @examples
#' \dontrun{
#' ## first run, and every later run after new forms, cards or vetting sheets
#' m <- batz.prep_survey123.aru.list(
#'   project.name = "KAWW",
#'   dir.load = c("C:/data/1Raw", "C:/data/2Summary"),
#'   dir.save = "C:/data/2Summary",
#'   netting_sheets = "*Acoustics_Net_*",
#'   sunregion = "pooled")
#' m$arulist
#' m$deployment.check
#' }
#'
#' @export
batz.prep_survey123.aru.list <- function(aru.list = NULL,
                                         project.name = batz.util_session.default("project.name", ""),
                                         dir.load = getwd(),
                                         dir.sub = TRUE,
                                         load.pattern = c("*aruHabitat*.xlsx",
                                                          "*aruRetrieval*.xlsx",
                                                          "*aruDeployment*.xlsx",
                                                          "*aruMaintenance*.xlsx",
                                                          "*aruHabitat*.csv",
                                                          "*aruRetrieval*.csv",
                                                          "*aruDeployment*.csv",
                                                          "*aruMaintenance*.csv"),
                                         save.auto = TRUE,
                                         dir.save = getwd(),
                                         date.buffer = "1 month",
                                         generate.arulist = TRUE,
                                         header.combo = c("project.name", "aru.name"),
                                         header.dates = c("date.habitat.assessment", "date.deployment", "date"),
                                         header.uniqueid = c("globalid"),
                                         load.pattern_aru.list = c("*arulist.xlsx", "*arulist.csv"),
                                         load.pattern_sm.logs = c("*A_Summary.txt", "*B_Summary.txt"),
                                         load.pattern_vett.sheets = "*_FinalVetted.csv",
                                         netting_aru.names = NULL,
                                         netting_sheets = NULL,
                                         project.merged = FALSE,
                                         save.name = NULL,
                                         sunregion = "discrete",
                                         survey123.forms_new.headers = NA,
                                         time.zone = "America/New_York",
                                         beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  FN <- "batz.prep_survey123.aru.list"
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "BOTH" / "print" / "generate <n>"
  if (!requireNamespace("readxl", quietly = TRUE)) stop("The readxl package is needed: install.packages(\"readxl\")", call. = FALSE)

  ## --- 1. inputs (unusable values stop here, before any work) ------------------
  pm <- if (length(project.merged) == 1 && !is.na(project.merged)) toupper(trimws(as.character(project.merged))) else ""
  if (!pm %in% c("FALSE", "TRUE", "BOTH")) stop('project.merged must be FALSE, TRUE or "BOTH".', call. = FALSE)
  if (!isTRUE(generate.arulist) && !isFALSE(generate.arulist)) stop("generate.arulist must be TRUE or FALSE.", call. = FALSE)
  sunregion <- tolower(trimws(as.character(sunregion[1])))
  if (!sunregion %in% c("discrete", "pooled")) stop('sunregion must be "discrete" or "pooled".', call. = FALSE)
  nb <- sitevisit.date.buffer(date.buffer)
  given <- function(x) { x <- trimws(as.character(unlist(x))); x[!is.na(x) & nzchar(x)] }
  load.pattern <- given(load.pattern); pt.logs <- given(load.pattern_sm.logs); pt.vet <- given(load.pattern_vett.sheets)
  if (any(!grepl("\\.txt\\*?$", pt.logs, ignore.case = TRUE))) stop(FN, ": every load.pattern_sm.logs must end in .txt.", call. = FALSE)
  if (any(!grepl("\\.csv\\*?$", pt.vet, ignore.case = TRUE))) stop(FN, ": every load.pattern_vett.sheets must end in .csv.", call. = FALSE)
  if (!generate.arulist) pt.logs <- pt.vet <- character(0)
  pk <- arulist.key
  pj.want <- if (length(project.name)) given(strsplit(as.character(project.name), ";")) else character(0)
  stamp <- format(Sys.time(), "%Y%m%d%H%M%S")
  own.name <- if (length(given(save.name))) sub("\\.[^.]*$", "", given(save.name)[1]) else ""
  clean <- function(x) gsub("\\s+", "-", gsub('[\\\\/:*?"<>|]+', "", trimws(x)))
  make.dir <- function() if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)

  ## --- 2. Survey123 forms: merged, one workbook per project ----------------------
  fm <- if (length(load.pattern)) sitevisit.forms.merge(project.name, dir.load, dir.sub, load.pattern, header.combo, header.dates, header.uniqueid,
                                                         survey123.forms_new.headers, FN) else NULL
  res <- list()
  if (is.null(fm)) {
    txt <- paste0("no Survey123 forms in ", util_dir.label(dir.load), " match load.pattern: ", paste(load.pattern, collapse = ", "))
    if (!generate.arulist) stop("No files in ", util_dir.label(dir.load), " match load.pattern: ", paste(load.pattern, collapse = ", "), call. = FALSE)
    if (length(load.pattern)) cat("NOTE: ", txt, "\n", sep = "")
  } else {
    out <- fm$out; tabs <- fm$tabs; tabs.w <- c(tabs, "deployment.history", "aru.scheduals")
    pj.all <- given(lapply(tabs, function(t) if ("project.name" %in% names(out[[t]])) as.character(out[[t]]$project.name)))
    pj.all <- pj.all[!duplicated(pk(pj.all))]; pj.all <- pj.all[order(tolower(pj.all))]        # spelled as first found
    make.dir()
    write.one <- function(tabs.out, lead) {
      path <- file.path(dir.save, paste0(clean(lead), "_", if (nzchar(own.name)) own.name else paste0("aru.site.metadata_", stamp), ".xlsx"))
      sheets <- tabs.out; names(sheets)[names(sheets) == "deployment.history"] <- "deployment history"
      path <- sv$xlsx(sheets, path, main = NA)                  # site-form tabs keep their names (read by name)
      if (sv$save) for (t in names(sheets)) cat("  ", t, ": ", nrow(sheets[[t]]), " row(s)\n", sep = "")
      path
    }
    path <- character(0)
    if (pm %in% c("FALSE", "BOTH")) {
      if (length(pj.all) == 0) cat("NOTE: no project names in the files - no per-project workbook written.\n")
      for (p in pj.all) {
        one <- lapply(out[tabs.w], function(d) {
          if (!"project.name" %in% names(d)) return(d[0, , drop = FALSE])
          d <- d[pk(d$project.name) %in% pk(p), , drop = FALSE]; rownames(d) <- NULL; d
        })
        dh.p <- one$deployment.history                       # schedules used by this project
        one$aru.scheduals <- out$aru.scheduals[out$aru.scheduals$aru.schedule %in% c(dh.p$aru.schedule, dh.p$aru.schedule_new), , drop = FALSE]
        path[p] <- write.one(one, p)
      }
    }
    if (pm %in% c("TRUE", "BOTH") || length(pj.all) == 0) path["Multipleprojects"] <- write.one(out[tabs.w], "Multipleprojects")
    if (fm$n.unknown > 0) cat(fm$n.unknown, ' have no associated project name, the value  "unknown.check"\n', sep = "")
    res <- c(out, list(log = fm$log, headers.db = fm$db, file = path))
  }
  if (!generate.arulist) return(invisible(res))

  ## --- 3. log files and vetting sheets --------------------------------------------
  lg <- if (length(pt.logs)) arulist.read.logs(dir.load, dir.sub, pt.logs, FN) else arulist.no.records()
  vt <- if (length(pt.vet)) arulist.read.vetted(dir.load, dir.sub, pt.vet, FN) else arulist.no.records()
  forms <- if (is.null(fm)) NULL else arulist.from.forms(fm$out)
  if (!is.null(forms) && !nrow(forms)) forms <- NULL
  if (is.null(forms) && !nrow(lg) && !nrow(vt))
    stop(FN, ": no usable Survey123 form, log file or vetting sheet in ", util_dir.label(dir.load), " for load.pattern / load.pattern_sm.logs / load.pattern_vett.sheets: ",
         paste(c(load.pattern, pt.logs, pt.vet), collapse = ", "), call. = FALSE)
  had <- c(forms = !is.null(forms), logs = nrow(lg) > 0, vetted = nrow(vt) > 0)

  ## net ARUs: the names given, plus every name in the netting_sheets
  netting_aru.names <- given(netting_aru.names); netting_sheets <- given(netting_sheets)
  if (length(netting_sheets)) {
    vf <- unique(vt$filepath)
    hit <- vf[grepl(paste(utils::glob2rx(netting_sheets), collapse = "|"), basename(vf), ignore.case = TRUE)]
    if (length(hit)) {
      add <- unique(vt$aru.name[vt$filepath %in% hit])
      cat("Netting sheets: ", paste(basename(hit), collapse = "; "), " - ", length(add), " ARU name(s): ", paste(sort(add), collapse = ", "), "\n", sep = "")
      netting_aru.names <- c(netting_aru.names, add)
    } else cat("NOTE: no vetting sheet read matches netting_sheets (", paste(netting_sheets, collapse = ", "), ").\n", sep = "")
  }
  net <- unique(pk(netting_aru.names))
  lost <- netting_aru.names[!pk(netting_aru.names) %in% pk(c(lg$aru.name, vt$aru.name, forms$aru.name))]
  if (length(lost)) cat("NOTE: netting_aru.names not found in the files: ", paste(unique(lost), collapse = ", "), "\n", sep = "")
  recs <- arulist.from.records(lg, vt, net, time.zone[1])

  ## --- 4. projects and their earlier ARU lists -------------------------------------
  projects <- if (length(pj.want)) pj.want else unique(forms$project.name[nzchar(forms$project.name)])
  if (!length(projects)) { projects <- "unknown.check"; cat("NOTE: ", FN, ' - no project.name given, "unknown.check" used.\n', sep = "") }
  if (length(pj.want) && !is.null(forms)) { i <- match(pk(projects), pk(forms$project.name)); projects[!is.na(i)] <- forms$project.name[i[!is.na(i)]] }   # spelled as in the forms
  projects <- projects[!duplicated(pk(projects))]
  prev <- stats::setNames(vector("list", length(projects)), projects); used <- rep("", length(projects))
  if (is.null(aru.list)) {
    dirs <- unique(c(dir.load, if (dir.exists(dir.save)) dir.save))
    f <- arulist.find(projects, dirs, dir.sub, given(load.pattern_aru.list), unique(pk(c(forms$aru.name, recs$aru.name))), FN)
    for (i in which(!is.na(f))) { prev[[i]] <- arulist.read(f[[i]], FN); used[i] <- f[[i]] }
  } else if (!isFALSE(aru.list)) {
    x <- arulist.read(aru.list, FN)
    lab <- if (is.character(aru.list)) aru.list[1] else "aru.list (R object)"
    if ("project.name" %in% names(x)) {
      for (i in seq_along(projects)) { y <- x[pk(x$project.name) %in% pk(projects[i]), , drop = FALSE]; rownames(y) <- NULL
        if (nrow(y)) { prev[[i]] <- y; used[i] <- lab } }
      off <- !pk(x$project.name) %in% pk(projects)
      if (any(off)) cat("NOTE: ", sum(off), " row(s) of aru.list are of other projects and are left out: ", paste(unique(x$project.name[off]), collapse = ", "), "\n", sep = "")
    } else if (length(projects) == 1) { prev[[1]] <- x; used[1] <- lab
    } else stop(FN, ": aru.list has no $project.name, needed with several projects (", paste(projects, collapse = ", "), ") - run one project at a time.", call. = FALSE)
  }
  for (i in seq_along(projects)) cat("ARU list, ", projects[i], ": ", if (nzchar(used[i])) paste0(nrow(prev[[i]]), " row(s) loaded from ", used[i]) else "none found - a new list is made", "\n", sep = "")
  aru.list <- if (any(nzchar(used))) paste("updated:", paste(used[nzchar(used)], collapse = "; ")) else "none: new list"      # shown in function.inputs

  ## the project of each recorded ARU: the only one, else the one whose forms or list name it
  if (!is.null(recs)) {
    recs$project.name <- if (length(projects) == 1) projects else vapply(pk(recs$aru.name), function(k) {
      p <- projects[vapply(projects, function(q) k %in% pk(c(forms$aru.name[pk(forms$project.name) == pk(q)], prev[[q]]$aru.name)), logical(1))]
      if (length(p) == 1) p else NA_character_ }, character(1), USE.NAMES = FALSE)
    no <- is.na(recs$project.name)
    if (any(no)) cat("NOTE: recordings of ", length(unique(recs$aru.name[no])), " ARU name(s) not added - in no form or ARU list, or in several projects' (run one project at a time): ",
                     paste(unique(recs$aru.name[no]), collapse = ", "), "\n", sep = "")
  }

  ## --- 5. update each project's list: forms first, then log files and vetting sheets ----
  done <- lapply(stats::setNames(projects, projects), function(p) {
    f.p <- forms[pk(forms$project.name) == pk(p), , drop = FALSE]; r.p <- recs[recs$project.name %in% p, , drop = FALSE]
    al <- prev[[p]]; old <- !is.null(al)
    if (!old) { al <- as.data.frame(matrix(character(0), 0, 14, dimnames = list(NULL, arulist.headers())), stringsAsFactors = FALSE)
      for (h in c("longitude", "latitude", "sunregion.longitude", "sunregion.latitude")) al[[h]] <- numeric(0) }
    al$project.name <- NULL
    al$.d0 <- sitevisit.to.date(al$date.start); al$.d1 <- sitevisit.to.date(al$date.end)
    al$.status <- rep("in aru.list", nrow(al)); al$.changes <- rep("", nrow(al)); al$.differs <- rep("", nrow(al)); al$.old <- rep(TRUE, nrow(al))
    al <- arulist.add(al, f.p, "Survey123 form", time.zone[1])
    al <- arulist.add(al, r.p, "log file / vetting sheet", time.zone[1], runs = TRUE)
    if (!nrow(al)) return(NULL)
    al <- arulist.complete(al, p, sunregion, nb, net)
    ## a list in name order stays in name order; otherwise new rows go last
    nm <- tolower(al$aru.name); o <- seq_len(nrow(al))
    if (!is.unsorted(nm[al$.old])) o <- order(nm, al$.d0, na.last = FALSE)
    al <- al[o, , drop = FALSE]; rownames(al) <- NULL
    al$date.start <- ifelse(al$.old & !arulist.blank(al$date.start) & !is.na(al$.d0) & arulist.mdy(al$.d0) == al$date.start, al$date.start, arulist.mdy(al$.d0))
    al$date.end <- arulist.mdy(al$.d1)
    ck <- arulist.check(al, f.p, r.p, had)
    arulist.notes(al, ck, p, old)
    al <- cbind(project.name = rep(p, nrow(al)), al[, !startsWith(names(al), "."), drop = FALSE], stringsAsFactors = FALSE)
    list(al = al, check = cbind(project.name = rep(p, nrow(ck)), ck, stringsAsFactors = FALSE))
  })
  done <- Filter(Negate(is.null), done)
  stack <- function(w) {                                         # lists with different extra columns
    L <- lapply(done, `[[`, w); H <- unique(unlist(lapply(L, names)))
    d <- do.call(rbind, lapply(L, function(d) { for (h in setdiff(H, names(d))) d[[h]] <- NA; d[, H, drop = FALSE] })); rownames(d) <- NULL; d
  }
  al.all <- stack("al"); ck.all <- stack("check")
  rl <- if (is.null(recs)) NULL else recs[, c("project.name", "aru.name", "deployment", "date.start", "date.end", "nights.count", "data.source", "log.records", "vetted.records",
                                              "aru.schedule", "schedule.nights", "schedule.from", "filepath")]
  if (!is.null(rl)) { rl$date.start <- arulist.mdy(rl$date.start); rl$date.end <- arulist.mdy(rl$date.end) }

  ## --- 6. save the ARU lists ---------------------------------------------------------
  make.dir()
  write.al <- function(d, ck, pl, r, lead) {
    f <- file.path(dir.save, paste0(clean(lead), "_", if (nzchar(own.name)) own.name else stamp, ".arulist.xlsx"))
    drop <- if (lead == "Multipleprojects") character(0) else "project.name"
    t <- list(arulist = d[, setdiff(names(d), drop), drop = FALSE], deployment.check = ck[, setdiff(names(ck), drop), drop = FALSE])
    if (!is.null(pl)) t$previous.list <- pl
    if (!is.null(r) && nrow(r)) t$log <- r[, setdiff(names(r), drop), drop = FALSE]
    f <- sv$xlsx(t, f)
    if (sv$save) cat("  ", nrow(d), " deployment(s) of ", length(unique(pk(d$aru.name))), " ARU name(s)\n", sep = "")
    f
  }
  path.al <- character(0)
  if (pm %in% c("FALSE", "BOTH")) for (p in names(done)) path.al[p] <- write.al(done[[p]]$al, done[[p]]$check, prev[[p]], rl[rl$project.name %in% p, , drop = FALSE], p)
  if (pm %in% c("TRUE", "BOTH")) path.al["Multipleprojects"] <- write.al(al.all, ck.all, NULL, rl, "Multipleprojects")

  invisible(c(res, list(arulist = al.all, deployment.check = ck.all, records.log = rl, file.arulist = path.al)))
  })
}


#' Printed NOTEs of an updated ARU list (internal)
#'
#' \code{al}: the list with its \code{$.} columns; \code{ck}:
#' \code{arulist.check()}; \code{p}: the project; \code{old}: an earlier
#' list was updated.
#' @keywords internal
#' @noRd
arulist.notes <- function(al, ck, p, old) {
  show <- function(i) paste(sprintf("%s (%s to %s)", ck$aru.name[i], ifelse(nzchar(ck$date.start[i]), ck$date.start[i], "?"), ifelse(nzchar(ck$date.end[i]), ck$date.end[i], "?")), collapse = "; ")
  say <- function(i, ...) { i <- which(i); if (length(i)) cat("NOTE: ", p, " - ", ..., " ", length(i), " deployment(s): ", show(i), "\n", sep = "") }
  if (old) {
    i <- which(!al$.old); cat(p, ": ", sum(al$.old), " row(s) kept, ", length(i), " added", if (length(i)) paste0(": ", show(i)), "\n", sep = "")
    for (k in which(al$.old & nzchar(ck$changes))) cat("  changed: ", show(k), " - ", ck$changes[k], "\n", sep = "")
  } else cat(p, ": new ARU list, ", nrow(al), " deployment(s)\n", sep = "")
  say(ck$form.deployment == "MISSING", "no Survey123 deployment form for")
  say(ck$form.retrieval == "MISSING", "no Survey123 retrieval form (missing, or the ARU is still out) for")
  say(ck$log.file == "MISSING", "no log file for")
  say(ck$log.file != "yes" & ck$vetting.sheet == "yes" & !al$.old & ck$form.deployment != "yes", "dates are the first and last vetted recording, the ARU may have run longer, for")
  say(ck$vetting.sheet == "MISSING", "no vetted recordings for")
  for (h in c("longitude", "date.start", "date.end", "aru.schedule")) say(arulist.blank(al[[h]]), "no ", if (h == "longitude") "coordinates" else paste0("$", h), " (left blank) for")
  for (k in which(nzchar(ck$check))) cat("NOTE: ", p, " - check ", show(k), ": ", ck$check[k], "\n", sep = "")
  k <- arulist.key(al$aru.name)
  m <- vapply(k, function(a) { i <- which(k == a); max(c(0, arulist.metres(al$latitude[i], al$longitude[i], al$latitude[i[1]], al$longitude[i[1]])), na.rm = TRUE) }, numeric(1))
  say(m > 1000, "the same ARU name at places over 1 km apart - check the name:")
  s0 <- sitevisit.to.date(al$sunregion_date.start); s1 <- sitevisit.to.date(al$sunregion_date.end)
  say((!is.na(s0) & !is.na(al$.d0) & al$.d0 < s0) | (!is.na(s1) & !is.na(al$.d1) & al$.d1 > s1),
      "dates outside $sunregion_date.start to $sunregion_date.end (sun regions are not changed - widen them by hand) for")
  invisible()
}
