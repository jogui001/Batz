#' Generate ARU site appendices (Word/PDF) from Survey123 site forms
#'
#' Reads the Survey123 deployment (habitat), quadrant and servicing forms of
#' a project and writes one standard site report ("appendix") per ARU site
#' from a Word template. Every report starts with the BRI header and the
#' project client information; \code{layout} then sets which tables, plots
#' and photos follow, in what order, and where pages break. Captions, table
#' text settings and footnotes come from the settings tables in
#' \code{aes.plotopts}.
#' Reports can be collated into one file and/or written one per site, as
#' Word and/or PDF.
#'
#' @param data (required) The Survey123 export workbook (\code{.xlsx}, one tab per
#'   form), a named list of data frames (one per form; other list elements,
#'   e.g. \code{$headers.db} and \code{$file} of the list returned by
#'   \code{\link{batz.prep_survey123.aru.list}}, are skipped), or a
#'   folder. For a
#'   folder, the \code{.xlsx} (sub-folders searched, \code{Archive} folders
#'   and \code{~$} lock files skipped) with the most form tabs is used, the
#'   newest if several tie (NOTE), e.g. the workbook written by
#'   \code{\link{batz.prep_survey123.aru.list}}; when \code{photo.dir} is
#'   \code{NULL} and the folder holds photos, it is also used as
#'   \code{photo.dir}.
#' @param aes.plotopts (optional, default = \code{pltop} if that object is in your R session, else \code{NULL}) The plot-settings (plotopts) tables used to lay out
#'   the appendix, as one object: the path of an \code{.xlsx} or a named
#'   list of data frames, e.g. the pooled workbook from
#'   \code{\link{batz.generate_plotopts}} (\verb{<project.name>_pltop.pooled.xlsx})
#'   or its tabs read into R. Three tables (tabs) are read:
#'   \code{pltop.generate_appendix.aru} (captions, table text settings,
#'   footnotes, \code{service.events}, \code{sm4.data}, \code{photo.width},
#'   \code{photo.height}, \code{photo.labels}, \code{show.time}; see Details,
#'   \strong{Settings in pltop.generate_appendix.aru}),
#'   \code{pltop.bullseye_clutter.mic} (passed to
#'   \code{\link{batz.plot.bullseye_clutter.mic}}) and
#'   \code{pltop.heatmap_aru.time} (passed to
#'   \code{\link{batz.plot.heatmap_aru.time}}). A table that is not there
#'   gives the built-in one (NOTE). One data frame or \code{.csv} is read as
#'   the \code{pltop.generate_appendix.aru} table, and the two plots use
#'   their built-in tables (NOTE). Default \code{NULL}: every table built in
#'   (Batz_reference_db, carried by the package). Columns of each table:
#'   \code{category}, \code{parameter}, \code{default.value}, the
#'   \code{aes.style} column and \code{notes}; parameters are matched
#'   ignoring case, spaces and punctuation.
#' @param equipment.inventory (optional, default = \code{NULL}) Data frame, or the path to the equipment
#'   database (\code{.xlsx} or \code{.csv}). Default \code{NULL}: the
#'   built-in inventory, the \code{DB_equipment.inventory} tab of
#'   Batz_reference_db carried by the package (NOTE). \code{FALSE}: no
#'   inventory (no make/model filling or serial check against it). Must have
#'   a serial-number column; make, model, equipment type and working status
#'   are optional (see Details).
#'   A list (e.g. a workbook read one tab per element, or another function's list output) is searched for its comparable table (NOTE).
#' @param project.name (optional, default = \code{project.name} if that object is in your R session, else \code{""}) Character, default \code{""}. Keeps only records whose
#'   \code{$project.name} matches (case and punctuation ignored). Blank uses
#'   every record, which is only allowed when the data holds one project.
#'   Also the \code{<PROJECTNAME>} part of the file names (blank: the data's
#'   own project name, else \code{"project"}).
#' @param save.auto (optional, default = \code{TRUE}) Default \code{TRUE}: the files are saved in \code{dir.save}.
#'   \code{FALSE}: no files are saved. \code{"BOTH"}: saved and printed.
#'   \code{"print"}: nothing is saved; each
#'   output (plot or table) is printed instead. \code{"generate <number>"}
#'   (e.g. \code{"generate 5"}): nothing is saved; up to \code{<number>}
#'   outputs are created as objects in the R global environment, each named
#'   after the file it would have been saved as, without the extension and the
#'   time stamp (e.g. \code{acme_vegetation.dbh}); \code{"generate"} alone
#'   creates every output.
#' @param dir.save (optional, default = \code{getwd()}) Character, default \code{getwd()}. Output folder (created
#'   if needed).
#' @param aes.style (optional, default = \code{"override.value"}) Character, default \code{"override.value"}. Name of the
#'   column in the \code{aes.plotopts} tables that holds the values to use;
#'   where its cell is blank, \code{default.value} is used. For a project
#'   copy from \code{\link{batz.generate_plotopts}} this is the project's
#'   column (e.g. \code{aes.style = "Norcross"}). A table without that
#'   column uses its column named \code{project.name}, else its only extra
#'   column (NOTE).
#' @param client,client.contact (optional, default = \code{""}) Character, default \code{""}. Report header
#'   values, used only when the data has no non-blank column of that name.
#' @param collate (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Write one file with every
#'   site, each starting on a new page:
#'   \code{<PROJECTNAME>_Siteappendixall_<yyyymmdd_hhmmss>}.
#' @param continue.missing (optional, default = \code{NULL}) Logical or \code{NULL} (default). What to do when
#'   one or two of the three forms are missing: \code{NULL} asks (Y/N) in an
#'   interactive session and stops otherwise; \code{TRUE} continues;
#'   \code{FALSE} stops.
#' @param layout (optional, default = \code{c("project info", "detector info", "break", "Servicing Events", "recovery date", "break", "bullseye_clutter.mic", "break", "photo setup", "photo.northeast", "break", "photo.southwest", "Habitat Assessment")}) Character vector. The order of the
#'   tables, plots and photos after the BRI header and project client
#'   information (always first). Items (case, spaces and punctuation
#'   ignored):
#'   \code{"project info"}, \code{"detector info"},
#'   \code{"Servicing Events"}, \code{"recovery date"},
#'   \code{"heatmap_aru.time"} (also the old name \code{"plotsm4_heatmap"}),
#'   \code{"bullseye_clutter.mic"} (also the old name
#'   \code{"plotcover_bullseye"}),
#'   \code{"photo setup"}, \code{"photo.northeast"},
#'   \code{"photo.southwest"}, \code{"Habitat Assessment"}; \code{"break"}
#'   or \code{"/n"} forces a page break. A table, plot or photo not named in
#'   \code{layout} is not made (the default has no SM4 heatmap - add
#'   \code{"heatmap_aru.time"} for it). \code{NULL} or blank uses the
#'   default. An unknown item stops the function.
#' @param pdf (optional, default = \code{FALSE}) Logical, default \code{FALSE}. Write PDF files (converted from
#'   the Word file, see Details). At least one of \code{word}/\code{pdf}
#'   must be \code{TRUE}.
#' @param photo.dir (optional, default = \code{NULL}) Character, default \code{NULL}. Folder of ARU photos,
#'   searched with its sub-folders (\code{Archive} folders skipped). See
#'   Details. \code{NULL} (and \code{data} not a folder with photos): the
#'   photo cells read \code{"No photo folder given (photo.dir)"}.
#' @param project.label,project.code,project.manager (optional, default = \code{""}) Character, default
#'   \code{""}. Report header values, used only when the data has no
#'   non-blank column of that name.
#' @param separate (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Write one file per site:
#'   \code{<PROJECTNAME>_<aru.name>_<yyyymmdd_hhmmss>}. At least one of
#'   \code{collate}/\code{separate} must be \code{TRUE}.
#' @param strip.special (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Simplifies accented
#'   letters and common symbols and removes other non-ASCII characters in
#'   the loaded forms and the equipment inventory (headers and values).
#' @param template (optional, default = \code{NULL}) Character, default \code{NULL} (= \code{"terrestrial"}).
#'   The name of a built-in template (\code{"terrestrial"} =
#'   \code{inst/templates/batz.aru.appendix.terrestrial.template.docx}) or
#'   the path to a \code{.docx} with \code{\{\{placeholder\}\}} fields (see
#'   Details).
#' @param time.zone (optional, default = \code{"America/New_York"}) Character, default \code{"America/New_York"}. Survey123
#'   date-times (stored in UTC) are shown in this time zone; also used for
#'   the dawn/dusk times of the SM4 heatmap. \code{"UTC"} shows them as
#'   stored.
#' @param word (optional, default = \code{TRUE}) Logical, default \code{TRUE}. Write Word (\code{.docx}) files.
#' @param ... (optional) Not used. The old argument \code{pltop} is read as
#'   \code{aes.plotopts} (WARNING). The old arguments \code{service.events},
#'   \code{sm4.data}, \code{text.*}, \code{photo.width}, \code{photo.height},
#'   \code{photo.labels} and \code{show.time} given one value are used in place of
#'   their \code{pltop.generate_appendix.aru} parameter (WARNING naming it;
#'   NULL is ignored); \code{plotopts.bullseye} and
#'   \code{plotopts.sm4heatmap} = NULL are ignored (NOTE), other values stop
#'   (their tables go in \code{aes.plotopts}); any other name stops as unknown.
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
#' @return Invisibly, a list:
#' \describe{
#'   \item{\code{$sites}}{One row per site with every value written into
#'     the report, including the filled captions (\code{$caption.*}; photo
#'     and figure fields hold the message shown when there is no image, else
#'     \code{""}).}
#'   \item{\code{$habitat}}{One row per Habitat Assessment table:
#'     \code{$aru.name} and every value written into it.}
#'   \item{\code{$files}}{Paths of the files written.}
#'   \item{\code{$serial.check}}{One row per serial-number problem:
#'     \code{$aru.name}, \code{$form}, \code{$field}, \code{$serial},
#'     \code{$issue}. A NOTE lists the first 10 when it has rows.}
#'   \item{\code{$aru.habitat}, \code{$aru.quad}, \code{$aru.service}}{The
#'     three forms with Batz headers, after the \code{project.name} subset
#'     (\code{NULL} for a missing form).}
#'   \item{\code{$layout}}{The layout used, as block names
#'     (\code{project.info}, \code{detector.info}, \code{servicing.events},
#'     \code{recovery.date}, \code{heatmap}, \code{bullseye},
#'     \code{photo.setup}, \code{photo.northeast}, \code{photo.southwest},
#'     \code{habitat.assessment}, \code{break}).}
#' }
#'
#' @details
#' Needs the \pkg{officer} and \pkg{xml2} packages (and \pkg{readxl} to
#' read \code{.xlsx}).
#'
#' \strong{Steps.}
#' \enumerate{
#'   \item The forms are found by tab name - \code{deploy}
#'     (\code{deployment}, \code{habitat}), \code{quad} (\code{quadrant}) and
#'     \code{service} (\code{survice}, \code{servicing}) - or else by the
#'     unused tab whose headers match at least half of that form's Survey123
#'     headers. Other tabs are ignored. If one or two forms are missing,
#'     \code{"Tabs missing from input data: <tabs> do you still wish to
#'     continue?"} is shown (see \code{continue.missing}); if all three are
#'     missing the function stops.
#'   \item Survey123 headers are renamed to Batz headers with the internal
#'     reference table \code{survey123.ref.headers()}, matched ignoring case
#'     and punctuation. Columns already carrying a Batz header (any case),
#'     or an older misspelled Batz header (e.g.
#'     \code{vegetation.understroy_clutter}), are accepted. When two columns
#'     become the same Batz column (e.g. \code{Site Name} and
#'     \code{Specify Other Site} -> \code{$aru.name}), the first non-blank
#'     value is used, and \code{"other"} is replaced by the "specify other"
#'     value.
#'   \item Records are subset to \code{project.name}; quadrant records are
#'     kept when their \code{$parentglobalid} is a kept deployment
#'     \code{$globalid}.
#'   \item One report per \code{$aru.name} in the deployment form (the
#'     service form when there is no deployment form). Service and quadrant
#'     records are matched to it ignoring case and punctuation. Service
#'     sites with no deployment are named in a NOTE and not reported. With
#'     several deployment records for a site, the earliest is used for the
#'     site values (NOTE), and each gets its own Habitat Assessment table.
#'   \item The photos and figures named in \code{layout} are prepared, the
#'     template's blocks are put in the \code{layout} order and filled, and
#'     the files are written; each saved file name is printed.
#' }
#'
#' \strong{Report values.}
#' \itemize{
#'   \item Header: \code{client}, \code{client.contact},
#'     \code{project.label}, \code{project.code}, \code{project.manager} -
#'     the first non-blank data value, else the argument.
#'   \item Project information (deployment form): \code{$biologist.permitted},
#'     \code{$permit.federal}, \code{$personnel.bri},
#'     \code{$date.habitat.assessment}, \code{$date.deployment}, target
#'     recovery (\code{$date.recovery_planned}, else deployment date + 28
#'     days), final recovery/last service (latest service \code{$date}),
#'     servicing dates (non-retrieval visits, \code{"None"} if none),
#'     \code{$survey.type}, \code{$site.type}, \code{$landowner.info},
#'     \code{$aru.name}, \code{$aru.label} (else \code{$aru.name}),
#'     \code{$county}, \code{$state} (full name), coordinates
#'     (\code{$latitude, $longitude}, 6 decimals).
#'   \item Detector info: deployment date; ARU make, model, serial;
#'     power make, model, serial (\code{"Internal power, 4 x D Batteries"}
#'     when all blank); microphone make, model, serial, height, direction
#'     (\code{$microphone.orientation_horizontal}), vertical orientation;
#'     status check timing and hardware; survey schedule
#'     (\code{$survey.schedule}, else the \code{$recording.label} of the
#'     site's \code{aru.scheduals} rows - the data's own
#'     \code{aru.scheduals} tab when it has \code{$recording.label}, else the
#'     Batz_reference_db tab - matched by the site's \code{$aru.schedule},
#'     else by a \code{$header.name} column of the deployment record holding
#'     \code{$header.value}, e.g. \code{$survey.type} = "Summer - Acoustic";
#'     else \code{"Continuous -30min Dusk to +30min Dawn"}).
#'   \item Servicing events: one row per non-retrieval visit, by date:
#'     \code{$date}, \code{$personnel.bri}, \code{$actions.performed},
#'     \code{$notes}.
#'   \item Recovery: the last visit with \code{$visit.reason} =
#'     \code{"retrieval"} (else \code{"No retrieval visit recorded"}):
#'     date; ARU, power and microphone make/model/serial (the
#'     \code{*.serial_new} value, else \code{*.serial}); microphone height
#'     and orientations (blank values repeat the deployment values). The
#'     retrieval \code{$notes}, status checks and survey schedule are kept
#'     in \code{$sites} (\code{$recovery.*}).
#'   \item Habitat Assessment (one table per deployment record): assessment
#'     date (\code{$date.deployment}), habitat assessment area (template
#'     text), \code{$site.description_basic}, \code{$targeted.feature},
#'     \code{$roosting.habitat_bats}, \code{$water.resources_site},
#'     microphone distance to water
#'     (\code{$water.resources_distance.to.microphone}; \code{"None present"}
#'     when blank and Water Resources is "No water resources present at
#'     site"), \code{$water.resources_type.nearestbody}, tree and understory
#'     species, \code{$vegetation.tree_estimated.dbh},
#'     \code{$vegetation.tree_estimated.agerange},
#'     \code{$vegetation.understory_clutter}, microphone distance to clutter
#'     (\code{$vegetation.understory_clutter.distance}), \code{$landcover}.
#'   \item Species rows: \emph{Tree Species Dominant} =
#'     \code{$vegetation.tree_dominant.species}; \emph{Tree Species All
#'     Present} = that field, then \code{$vegetation.tree_all.species}, then
#'     the quadrant Tree 1-3 species, most often recorded first;
#'     \emph{Understory Species Dominant} =
#'     \code{$vegetation.understory_dominant.species}, else the quadrant
#'     Sapling 1-3 species; \emph{Understory Species All Present} = the same
#'     order with the understory fields and Sapling 1-3 species. Lists are
#'     split on \code{,} and \code{;} and each species is listed once (case
#'     ignored). A name one letter off another species name in the project's
#'     forms (5+ letters) takes the spelling recorded most often (e.g.
#'     \code{Balsalm Fir} -> \code{Balsam Fir}); a NOTE lists each fix.
#' }
#'
#' \strong{Layout and page breaks.} The template is cut into blocks at its
#' \code{\{\{block:<name>\}\}} marker paragraphs (\code{header},
#' \code{project.info}, \code{detector.info}, \code{servicing.events},
#' \code{recovery.date}, \code{heatmap}, \code{bullseye},
#' \code{photo.heading}, \code{photo.setup}, \code{photo.northeast},
#' \code{photo.southwest}, \code{habitat.assessment}); the markers are not
#' written. Each report is the \code{header} block followed by the
#' \code{layout} blocks. The "ARU Photos" heading (\code{photo.heading})
#' goes before whichever photo block comes first. A \code{"break"} starts
#' the next block on a new page (\emph{page break before} on its first
#' paragraph, or a page-break paragraph when it starts with a table); a
#' break at the start or end of \code{layout}, or next to another break, is
#' dropped, and so is a break left next to another when the Servicing
#' Events block is left out (\code{service.events}). Two tables that would
#' meet are kept apart by an empty paragraph. A template with no block
#' markers is used whole, in its own order, and \code{layout} is ignored
#' (NOTE).
#'
#' \strong{Settings in pltop.generate_appendix.aru} (a table of
#' \code{aes.plotopts}). Each value is the \code{aes.style} column when not
#' blank, else the \code{default.value}, else the default below.
#' \itemize{
#'   \item Captions: \code{heatmap_aru.time}, \code{bullseye_clutter.mic},
#'     \code{photo setup}, \code{photo.northeast}, \code{photo.southwest}
#'     (see \strong{Captions and footnotes}).
#'   \item Text: \code{table.title.*} (section headings "Project Information",
#'     "Detector Info:", "Servicing Events", "ARU Photos", "Habitat
#'     Assessment:"; default 12 pt Arial bold), \code{table.header.*} (table
#'     labels and the servicing table header; 10 pt Arial bold),
#'     \code{table.data.*} (table values and the servicing note; 10 pt Arial
#'     plain), \code{table.caption.*} (figure captions and photo labels; 10
#'     pt Arial plain); each \code{.font}, \code{.size} (pt) and \code{.face}:
#'     \code{""} or \code{"plain"}, \code{"bold"}, \code{"italic"},
#'     \code{"underline"} or a combination, e.g. \code{"bold.italic"}. The
#'     text settings work through the template's paragraph styles Batz
#'     Heading, Batz Label, Batz Data and Caption; a template without them
#'     keeps its own formatting (NOTE).
#'   \item Footnotes: \code{status check timing}, \code{status.check.hardware},
#'     \code{personal}.
#'   \item \code{service.events} (default \code{TRUE}): the Servicing Events
#'     section (when in \code{layout}). \code{TRUE}: always shown (a
#'     \code{"None"} row when there were no visits); \code{FALSE}: left out of
#'     every report, with the Servicing Dates row of Project Information;
#'     \code{optional}: shown only for an ARU that had a servicing event, else
#'     left out as with \code{FALSE}; \code{note}: shown for an ARU that had a
#'     servicing event, else the table is replaced by the note "No servicing
#'     events occurred for this ARU within the study period". A servicing
#'     event is a service-form visit that is not the retrieval.
#'   \item \code{sm4.data} (default blank: no SM4 heatmap data): the path of
#'     the \code{.csv} used for the SM4 heatmap. Either the plot frame from
#'     \code{\link{batz.generate.pltfr_sm4}} (has \code{$mins.oper} and
#'     \code{$mins2.noon.mon}: used as it is, so its scheduled intervals with
#'     no checks show as 0), or a merged SM4 log (e.g. from
#'     \code{\link{batz.merge_sm.logfiles}}) with \code{aru.name} (or
#'     \code{aru}), \code{date} and \code{time} columns (any
#'     case/separator), whose lines are counted as minutes per 15-minute
#'     interval.
#'   \item \code{show.time} (default \code{FALSE}): date fields show the date
#'     only (\code{7/19/2026}); \code{TRUE} adds the time
#'     (\code{7/19/2026 18:51}).
#'   \item Photos: \code{photo.width} (default \code{3.1}) and
#'     \code{photo.height} (default \code{4}): the largest photo size in
#'     inches - each photo keeps its own shape and is made as large as fits
#'     in \code{photo.width} x \code{photo.height}, with a black border
#'     (2.25 pt), centred in its table cell (the photo tables have no borders
#'     of their own); \code{photo.labels} (default \code{TRUE}): writes the
#'     view in the bottom right corner of each photo on a small white box
#'     ("Setup", "Microphone View", "North", "East", "South", "West"), in the
#'     \code{table.caption.*} text settings at the size the photo is shown.
#' }
#' The bullseye and SM4 heatmap settings are their own tables in
#' \code{aes.plotopts} (\code{pltop.bullseye_clutter.mic},
#' \code{pltop.heatmap_aru.time}); old \code{pltop.bullseye_clutter.mic} /
#' \code{pltop.heatmap_aru.time} rows holding a file path are not used
#' (WARNING).
#'
#' \strong{Captions and footnotes.} Captions are Word captions (a
#' \code{SEQ Figure} field) in the Caption style: "Figure n: <caption>",
#' with the caption text from \code{pltop.generate_appendix.aru}. In a caption, \code{<ARU.LABEL>},
#' \code{<$date.deployment>} or any \code{<name>} / \code{<$name>} that is a
#' \code{$sites} column (spaces, case and punctuation ignored) is replaced by
#' the site's value; \code{<$date.recovery>} is the retrieval date, else the
#' final recovery/last service date. A \code{<name>} that is not a
#' \code{$sites} column is left as it is (NOTE). The figures are numbered in
#' order through each file, so the numbers follow \code{layout} (the default
#' layout: 1 SM4 heatmap, 2 bullseye, 3 setup and microphone view, 4 North
#' and East, 5 South and West). In the collated file figure numbers run on
#' from site to site; separate files start at Figure 1. The three
#' footnotes (Status Check Timing, Status Check Hardware, Staff) take their
#' text from \code{pltop.generate_appendix.aru}; they are marked with symbols (\code{*}, dagger,
#' double dagger, section, pilcrow, double bar, then doubled) in order of
#' first use, footnotes with the same text share a symbol, footnote text is
#' not bold, and a footnote whose table is not in \code{layout} is left out.
#'
#' \strong{Formatting.} Coded answers are shown with their Survey123 labels
#' (internal \code{survey123.ref.choices()}), e.g.
#' \code{wildlife_acoustics} -> \code{Wildlife Acoustics}, \code{ME} ->
#' \code{Maine}, \code{yes} -> \code{Yes}, \code{sdcard_swap,new_location}
#' -> \code{SD cards swapped, Location Moved}. Personnel codes are kept
#' (\code{BRF, ECG}); the Staff footnote lists the names. Dates are
#' \code{m/d/yyyy} (\code{m/d/yyyy hh:mm} with \code{show.time = TRUE} in
#' \code{pltop.generate_appendix.aru}).
#' Heights and distances are meters with the unit (\code{"4 m"}), over
#' 1000 m in km (\code{"1.5 km"}). \code{"NA"}, \code{"N/A"} (any case)
#' count as blank.
#'
#' \strong{Replaced equipment and serial checks.} When a service visit has a
#' new serial (\code{aru.serial_new}, \code{microphone.serial_new},
#' \code{power.serial_new}, \code{hobo.serial_new}),
#' \verb{<old serial> -> <new serial>} is added to that visit's notes (several separated by
#' \code{;}). The old serial is the one on the service form, else the one
#' deployed or last put in (\code{unknown} if neither). A service form
#' serial that differs from the one deployed / last put in is reported in
#' \code{$serial.check}, with or without an inventory.
#'
#' \strong{Equipment inventory.} Headers are matched ignoring case,
#' punctuation and a leading \code{batz.equipment_} / \code{equipment_}:
#' serial (\code{serial}, \code{serial number}, \code{serial no}, \code{sn}),
#' make (\code{make}, \code{manufacturer}, \code{brand}), \code{model}, type
#' (\code{type}, \code{equipment type}, \code{equipment}, \code{category},
#' \code{item}) and status (\code{working status}, \code{status},
#' \code{condition}). Then:
#' \itemize{
#'   \item a blank make or model in the report is filled from the inventory
#'     row with the same serial;
#'   \item every value of a deployment or service field whose Batz name
#'     contains \code{serial} is checked: not in the inventory, listed as a
#'     different kind of equipment (ARU / microphone / power / HOBO, read
#'     from the type text), or a status other than \code{Working} (e.g.
#'     \code{Retired}, \code{Missing}) is reported in \code{$serial.check};
#'   \item a serial listed under more than one equipment type is reported
#'     (form \code{"equipment.inventory"}); one listed twice under the same
#'     type is named in a NOTE.
#' }
#'
#' \strong{Photos.} A photo (\code{.jpg}, \code{.png}, \code{.heic},
#' \code{.heif}, \code{.tif}) belongs to a site when its folder
#' is named after the site (\code{107802-NW1/ATT57_107802-_North_....HEIC})
#' or one \code{_}-separated part of its file name is the site name
#' (\code{ATT123_5175-SE1_North_...}), case, punctuation and common road
#' words ignored (\code{"Child's Rd"} = \code{"Childs Road"}; Rd, St, Ave,
#' Dr, Ln, Mt, Pt, Hwy ... = Road, Street, Avenue, Drive, Lane, Mount,
#' Point, Highway ...). A site with no matching file or folder gets a NOTE
#' listing the folders found. The view comes from the file name:
#' \code{Detector_Setup}, \code{Microphone_View}, \code{North},
#' \code{East}, \code{South}, \code{West}, separated by \code{_},
#' \code{-}, a space or the extension (\code{Image_North_2026...},
#' \code{Image_North-2026...}, \code{North.jpg}). \code{photo setup} shows Detector Setup (left) and
#' Microphone View (right), \code{photo.northeast} North and East,
#' \code{photo.southwest} South and West. Files with a \code{New} part are
#' used only when there is no other photo of that view; with several
#' matches the first (sorted) is used (NOTE). Every photo is turned upright,
#' shrunk to at most 1600 px and saved as JPEG (\pkg{magick}; HEIC photos
#' are read too). A photo that cannot be read gets a message in the cell. A
#' view with no photo reads \code{"No photo found"}. Photos are only looked
#' for when a photo block is in \code{layout}.
#'
#' \strong{Bullseye plot} (\code{bullseye_clutter.mic},
#' \code{\link{batz.plot.bullseye_clutter.mic}}). Built from the
#' quadrant form (\code{$quadrant}, \code{$canopy.cover},
#' \code{$understory.cover}) and the deployment microphone height and
#' orientations, with \code{sub.plots = c("mic.bar", "understory.bull",
#' "canopy.bull")}, \code{arrow.panel = "first"}, panel labels (a)-(c) and
#' \code{title.size.adjust = -2}. When the settings table's custom-style
#' column (\code{override.value}, or an old \code{overide.value}) is blank,
#' \code{plot.height} is set to 2.5 and the panel titles to "Height and
#' vertical orientation", "Direction and Understory Clutter" and "Canopy
#' Cover". When \code{icon.dir} is not found, the icons in the package's
#' \code{inst/img} are used. Half of the blank margin under the panels is
#' cut. Shown at most 3.0 in tall. Only made when in \code{layout}.
#'
#' \strong{SM4 heatmap} (\code{heatmap_aru.time},
#' \code{\link{batz.plot.heatmap_aru.time}}). Each SM4 log line
#' is one minute of recording; lines are counted per 15-minute interval of
#' the monitoring night (noon to noon; log times are taken as local time),
#' giving \code{$aru.name}, \code{$date.monitoringnight},
#' \code{$mins2.noon.mon}, \code{$mins.oper}. Rows with an unreadable
#' date/time are skipped (NOTE). Dawn/dusk come from
#' \code{\link{batz.generate_suntimes.arulist}} on the deployment
#' coordinates in \code{time.zone}. The y axis runs from the even hour at or
#' before the earliest dusk - 30 min to the even hour at or after the latest
#' dawn + 30 min, widened if recorded minutes fall outside, with 2-hour
#' labels and no title. Shown at most 3.6 in tall. A site with no log rows
#' reads \code{"No SM4 log data for this site"} (NOTE). Only made when in
#' \code{layout}.
#'
#' \strong{Template.} The built-in terrestrial template (from the model
#' appendix) holds each value as a \code{\{\{placeholder\}\}} named like the
#' \code{$sites} / \code{$habitat} columns, captions as
#' \code{\{\{caption.<block>\}\}} and footnote text as
#' \code{\{\{footnote.status.check.timing\}\}},
#' \code{\{\{footnote.status.check.hardware\}\}},
#' \code{\{\{footnote.personnel\}\}}; the servicing table has one template
#' row that is repeated per visit, and the Habitat Assessment table is
#' repeated per deployment record. To change wording or layout, edit a copy
#' in Word, keeping each \code{\{\{...\}\}} (and each
#' \code{\{\{block:...\}\}} marker paragraph) as one unformatted piece of
#' text, and pass its path as \code{template}. Unused placeholders are
#' blanked.
#'
#' \strong{PDF.} Converted with the \pkg{doconv} package if installed (uses
#' Word), otherwise with LibreOffice (\code{soffice}) if found; otherwise
#' the PDF is skipped with a warning. With \code{word = FALSE} the Word file
#' is written to a temporary folder and deleted.
#'
#' @seealso \code{\link{batz.prep_survey123.aru.list}},
#'   \code{\link{batz.plot.bullseye_clutter.mic}}, \code{\link{batz.plot.heatmap_aru.time}},
#'   \code{\link{batz.generate_suntimes.arulist}}
#'
#' @examples
#' \dontrun{
#' batz.generate_appendix.aru(
#'   data = "FY26_SevenIslands_NABat_Aru_DeploymentService.xlsx",
#'   client = "Wildlife Management Institute", client.contact = "Meghan Gilbart",
#'   project.name = "NA Bat", project.label = "Maine NABAT",
#'   project.code = "MAMM-NG26-007", project.manager = "Joshua Guilbert",
#'   word = TRUE, pdf = FALSE, collate = TRUE, separate = TRUE,
#'   equipment.inventory = "survey123 equipment database.xlsx",
#'   photo.dir = "ARU Photos",
#'   aes.plotopts = "NA Bat_pltop.pooled.xlsx",   # from batz.generate_plotopts(); sm4.data set there
#'   aes.style = "NA Bat")
#'
#' # tables only, two pages, own captions/footnotes
#' batz.generate_appendix.aru(data = "NABAT Test Data", project.name = "NA Bat",
#'   layout = c("project info", "detector info", "break", "recovery date", "Habitat Assessment"),
#'   aes.plotopts = "pltop.generate_appendix.aru.csv")   # one table: the plots use their built-in settings
#' }
#'
#' @export
batz.generate_appendix.aru <- function(data,
                                       aes.plotopts = batz.util_session.default("pltop", NULL),
                                       equipment.inventory = NULL,
                                       project.name = batz.util_session.default("project.name", ""),
                                       save.auto = TRUE,
                                       dir.save = getwd(),
                                       aes.style = "override.value",
                                       client = "",
                                       client.contact = "",
                                       collate = TRUE,
                                       continue.missing = NULL,
                                       layout = c("project info", "detector info", "break",
                                                    "Servicing Events", "recovery date", "break",
                                                    "bullseye_clutter.mic", "break",
                                                    "photo setup", "photo.northeast", "break",
                                                    "photo.southwest", "Habitat Assessment"),
                                       pdf = FALSE,
                                       photo.dir = NULL,
                                       project.code = "",
                                       project.label = "",
                                       project.manager = "",
                                       separate = TRUE,
                                       strip.special = TRUE,
                                       template = NULL,
                                       time.zone = "America/New_York",
                                       word = TRUE,
                                       ...,
                                       beep.finished = "FALSE") {
  util_beep_run(beep.finished, {   # beep.finished sounds (batz.util_beep.R)
  ## a data-frame input given as a list: its comparable table (batz.util_df.layer.R)
  if (util_is.layered(equipment.inventory)) equipment.inventory <- util_df.layer(equipment.inventory, "equipment.inventory", "batz.generate_appendix.aru")
  equipment.inventory <- util_headers.std(equipment.inventory)   # headings with "." or "_"
  FN <- "batz.generate_appendix.aru"
  ## old arguments: pltop (renamed aes.plotopts) is still read (WARNING); the
  ## settings that moved to the pltop.generate_appendix.aru table, and the two
  ## removed plot-settings arguments, stop with what to do instead
  dots <- list(...)
  if ("pltop" %in% names(dots)) {
    cat("WARNING: ", FN, " - argument 'pltop' is now called aes.plotopts - used as aes.plotopts.\n", sep = "")
    if (is.null(aes.plotopts)) aes.plotopts <- dots$pltop
    dots$pltop <- NULL
  }
  gone <- intersect(names(dots), c("plotopts.bullseye", "plotopts.sm4heatmap"))
  for (g in gone[vapply(dots[gone], is.null, logical(1))]) {       # given as NULL: nothing to move - ignored
    cat(sprintf("NOTE: %s - %s is no longer an argument (its settings are the %s table in aes.plotopts) - NULL ignored.\n",
                FN, g, if (g == "plotopts.bullseye") "pltop.bullseye_clutter.mic" else "pltop.heatmap_aru.time"))
    dots[[g]] <- NULL
  }
  gone <- intersect(names(dots), c("plotopts.bullseye", "plotopts.sm4heatmap"))
  if (length(gone)) stop(FN, ": ", paste(gone, collapse = ", "), " removed - the bullseye and SM4 heatmap settings are the ",
                         "pltop.bullseye_clutter.mic and pltop.heatmap_aru.time tables in aes.plotopts (one object with ",
                         "every settings table, e.g. the pooled workbook from batz.generate_plotopts()).", call. = FALSE)
  moved <- c(service.events = "service.events", sm4.data = "sm4.data",
             text.size_data = "table.data.size", text.font_data = "table.data.font", text.format_data = "table.data.face",
             text.size_labels = "table.header.size", text.font_labels = "table.header.font", text.format_labels = "table.header.face",
             text.size_captions = "table.caption.size", text.font_captions = "table.caption.font",
             text.format_captions = "table.caption.face",
             photo.height = "photo.height", photo.labels = "photo.labels", photo.width = "photo.width",
             show.time = "show.time")
  ## a moved setting given in the call as one value: used in place of its pltop.generate_appendix.aru value (WARNING)
  call.over <- list()
  for (o in intersect(names(dots), names(moved))) {
    v <- dots[[o]]
    if (is.null(v)) { cat(sprintf("NOTE: %s - %s is now the pltop.generate_appendix.aru setting %s - NULL ignored.\n", FN, o, moved[[o]])); dots[[o]] <- NULL; next }
    if ((is.character(v) || is.logical(v) || is.numeric(v)) && length(v) == 1) {
      cat(sprintf("WARNING: %s - %s is now the pltop.generate_appendix.aru setting %s - the value given here (%s) is used; set it in that table instead.\n",
                  FN, o, moved[[o]], as.character(v)))
      call.over[[moved[[o]]]] <- as.character(v); dots[[o]] <- NULL
    }
  }
  if (length(dots)) {
    nm <- names(dots); if (is.null(nm)) nm <- rep("", length(dots))
    old <- intersect(nm, names(moved))
    if (length(old)) stop(FN, ": ", paste(old, collapse = ", "), " moved to the pltop.generate_appendix.aru settings table (",
                          paste0(old, " -> ", moved[old], collapse = "; "),
                          "). Set that parameter in the aes.style column of that table in aes.plotopts instead.", call. = FALSE)
    stop(FN, ": unknown argument(s): ", paste(ifelse(nzchar(nm), nm, "(unnamed)"), collapse = ", "), call. = FALSE)
  }
  sv <- util_saver(save.auto, FN)   # TRUE save / FALSE / "print" / "generate <n>"
  is.blank <- function(x) is.na(x) | !nzchar(trimws(as.character(x))) |
    tolower(trimws(as.character(x))) %in% c("na", "n/a")
  clean <- function(x) { x <- trimws(as.character(x)); x[is.blank(x)] <- ""; x }
  key <- function(x) tolower(gsub("[^A-Za-z0-9]+", "", as.character(x)))


  ## --- layout: the blocks after the BRI header, in order --------------------
  layout.alias <- list(project.info       = c("project info", "project information"),
                       detector.info      = c("detector info", "detector information"),
                       servicing.events   = c("servicing events", "service events"),
                       recovery.date      = c("recovery date", "recovery"),
                       heatmap            = c("heatmap_aru.time", "batz.plot.heatmap_aru.time", "plotsm4_heatmap"),
                       bullseye           = c("bullseye_clutter.mic", "batz.plot.bullseye_clutter.mic", "plotcover_bullseye"),
                       photo.setup        = c("photo setup"),
                       photo.northeast    = c("photo.northeast"),
                       photo.southwest    = c("photo.southwest"),
                       habitat.assessment = c("habitat assessment"))
  layout.default <- c("project info", "detector info", "break", "Servicing Events", "recovery date", "break",
                      "bullseye_clutter.mic", "break", "photo setup", "photo.northeast", "break",
                      "photo.southwest", "Habitat Assessment")
  layout.in <- if (is.null(layout)) character(0) else as.character(unlist(layout))
  is.break <- function(x) !is.na(x) & (x %in% c("\n", "/n", "\\n") | tolower(trimws(x)) %in% "break")
  if (!length(layout.in) || all(is.blank(layout.in) & !is.break(layout.in))) layout.in <- layout.default
  lay <- character(0)
  for (x in layout.in) {
    if (is.break(x)) { lay <- c(lay, "break"); next }
    if (is.blank(x)) next
    hit <- names(layout.alias)[vapply(names(layout.alias), function(b) key(x) %in% key(c(b, layout.alias[[b]])), logical(1))]
    if (!length(hit)) stop(FN, ': unknown layout item "', x, '" - use any of: ',
                           paste0('"', vapply(layout.alias, `[`, "", 1), '"', collapse = ", "),
                           ', "break" (or "/n").', call. = FALSE)
    lay <- c(lay, hit[1])
  }
  need.heatmap  <- "heatmap" %in% lay
  need.bullseye <- "bullseye" %in% lay
  need.photos   <- any(grepl("^photo\\.", lay))
  cat(FN, " layout: header, ", paste(lay, collapse = ", "), "\n", sep = "")

  ## --- aes.plotopts: one object with every settings table the appendix uses -----
  ## pltop.generate_appendix.aru (captions, text settings, footnotes, service.events,
  ## sm4.data), pltop.bullseye_clutter.mic and pltop.heatmap_aru.time. A workbook path
  ## or a named list of tables (e.g. the pooled workbook from batz.generate_plotopts()):
  ## each table read from its tab; a tab that is not there gives the built-in table
  ## (NOTE). One data frame or .csv: the pltop.generate_appendix.aru table only.
  pltop.tab <- "pltop.generate_appendix.aru"
  ao <- aes.plotopts
  ao.multi <- (is.list(ao) && !is.data.frame(ao)) ||
    (is.character(ao) && length(ao) >= 1 && !is.na(ao[1]) && grepl("\\.xlsx?$", ao[1], ignore.case = TRUE))
  if (is.character(ao) && length(ao) >= 1 && !is.na(ao[1]) && !file.exists(ao[1]))
    stop(FN, ": aes.plotopts file not found: ", ao[1], call. = FALSE)
  ao.tabs <- if (!ao.multi) character(0) else if (is.list(ao)) names(ao) else readxl::excel_sheets(ao[1])
  ao.read <- function(tab, fn) {                   # one table of aes.plotopts, NULL when not there
    if (is.null(ao)) return(NULL)
    if (!ao.multi) return(if (fn == FN) plotutil_read_plotopts(ao, fn) else NULL)
    if (!any(tolower(c(tab, plotutil_old_tab(tab))) %in% tolower(ao.tabs))) {
      cat("NOTE: ", FN, " - aes.plotopts has no ", tab, " table - the built-in settings are used for it.\n", sep = "")
      return(NULL)
    }
    plotutil_read_plotopts(if (is.list(ao)) ao else ao[1], fn)
  }
  if (!is.null(ao) && !ao.multi)
    cat("NOTE: ", FN, " - aes.plotopts is one table: used as ", pltop.tab,
        "; the bullseye and SM4 heatmap use their built-in settings.\n", sep = "")
  pltop <- ao.read(pltop.tab, FN)
  if (is.null(pltop)) {
    pltop <- tryCatch(batz.db(paste0("plotopts.", FN)), error = function(e) e)
    if (inherits(pltop, "error"))
      stop(FN, ": the built-in settings table ", pltop.tab, " is not in the package - add the ", pltop.tab,
           " tab to Batz_reference_db (and a row in database.names: plotopts.", FN, " -> ",
           pltop.tab, "), run batz.util_refdb.sync() and reinstall; or pass aes.plotopts = the ", pltop.tab, ".csv.",
           call. = FALSE)
  }
  if (!is.data.frame(pltop)) stop(FN, ": the ", pltop.tab, " table in aes.plotopts must be a data frame.", call. = FALSE)
  names(pltop) <- tolower(trimws(names(pltop)))
  if (!all(c("parameter", "default.value") %in% names(pltop)))
    stop(FN, ": the ", pltop.tab, " table in aes.plotopts needs the columns parameter and default.value.", call. = FALSE)
  ## the aes.style column (else, for a project copy from batz.generate_plotopts(), the
  ## column named project.name, else the only extra column) is read before default.value
  style.col <- function(tb, label) {
    col <- plotutil_aes_style_col(tb, aes.style)
    if (!is.na(col)) return(col)
    extra <- setdiff(names(tb), c("category", "parameter", "default.value", "notes", "override.value", "overide.value"))
    hit <- extra[key(extra) == key(project.name)]
    col <- if (length(hit)) hit[1] else if (length(extra) == 1) extra else
      intersect(c("override.value", "overide.value"), names(tb))[1]
    if (!is.na(col) && length(col)) {
      if (!identical(aes.style, "override.value") || !col %in% c("override.value", "overide.value"))
        cat("NOTE: ", FN, " - ", label, " has no \"", aes.style, "\" column (aes.style) - column \"", col,
            "\" read instead.\n", sep = "")
      return(col)
    }
    if (length(extra)) cat("NOTE: ", FN, " - ", label, " has no \"", aes.style, "\" column (aes.style) and several other columns (",
                           paste(extra, collapse = ", "), "): only default.value is used.\n", sep = "")
    NA_character_
  }
  pl.key <- key(pltop$parameter)
  pl.val <- clean(pltop$default.value)
  ov <- style.col(pltop, pltop.tab); ov <- ov[!is.na(ov)]
  if (length(ov)) { o <- clean(pltop[[ov[1]]]); pl.val[nzchar(o)] <- o[nzchar(o)] }
  pl.get <- function(param, default = "") {
    p1 <- param[param %in% names(call.over)][1]                   # an old argument given in the call
    if (!is.na(p1) && nzchar(call.over[[p1]])) return(call.over[[p1]])
    i <- match(key(param), pl.key); i <- i[!is.na(i)]
    if (length(i) && nzchar(pl.val[i[1]])) pl.val[i[1]] else default
  }
  ## service.events: TRUE / FALSE, "optional", "note"
  service.events <- switch(tolower(trimws(pl.get("service.events", "TRUE"))), "true" = "TRUE", "false" = "FALSE",
                           "optional" = "optional", "note" = "note",
                           stop(FN, ': ', pltop.tab, ' service.events must be TRUE, FALSE, optional or note.', call. = FALSE))
  ## sm4.data: path, blank = no SM4 heatmap data
  pl.path <- function(param) {
    v <- pl.get(param)
    if (!nzchar(v)) return(NULL)
    if (!file.exists(v)) stop(FN, ": ", pltop.tab, " ", param, " file not found: ", v, call. = FALSE)
    v
  }
  sm4.data <- pl.path("sm4.data")
  ## old rows that held the paths of the bullseye / heatmap settings files
  for (p.old in c("pltop.bullseye_clutter.mic", "pltop.heatmap_aru.time"))
    if (nzchar(pl.get(p.old)))
      cat("WARNING: ", FN, " - ", pltop.tab, " parameter ", p.old, " is no longer used - put the ", p.old,
          " table in aes.plotopts (e.g. the pooled workbook from batz.generate_plotopts()).\n", sep = "")
  caption.text <- list(heatmap         = pl.get(layout.alias$heatmap),
                       bullseye        = pl.get(layout.alias$bullseye),
                       photo.setup     = pl.get(c("photo setup", "photo.setup")),
                       photo.northeast = pl.get("photo.northeast"),
                       photo.southwest = pl.get("photo.southwest"))
  footnote.text <- list(footnote.status.check.timing   = pl.get("status.check.timing"),
                        footnote.status.check.hardware = pl.get("status.check.hardware"),
                        footnote.personnel             = pl.get(c("personnel", "personal")))

  text.fmt <- function(v, arg) {
    v <- tolower(trimws(paste(as.character(v), collapse = ";")))
    parts <- unlist(strsplit(v, "[.;, +]+")); parts <- parts[nzchar(parts) & parts != "plain"]
    bad <- setdiff(parts, c("bold", "italic", "underline"))
    if (length(bad)) stop(sprintf('%s = "%s": use "", "plain", "bold", "italic", "underline" or a combination (e.g. "bold.italic").', arg, v),
                          call. = FALSE)
    list(bold = "bold" %in% parts, italic = "italic" %in% parts, underline = "underline" %in% parts)
  }
  text.num <- function(v, arg) {
    v <- suppressWarnings(as.numeric(v)[1])
    if (is.na(v) || v <= 0) stop(arg, " must be a positive number (pt).", call. = FALSE)
    v
  }
  font.name <- function(f) { f <- trimws(as.character(f)[1]); paste0(toupper(substr(f, 1, 1)), substring(f, 2)) }
  text.style <- function(font, size, face, arg) {
    c(list(font = font.name(font), size = text.num(size, paste0(arg, " size"))), text.fmt(face, paste0(arg, " format")))
  }
  text.styles <- list(
    BatzData    = text.style(pl.get("table.data.font", "Arial"), pl.get("table.data.size", 10),
                             pl.get("table.data.face", ""), "table.data.*"),
    BatzLabel   = text.style(pl.get("table.header.font", "Arial"), pl.get("table.header.size", 10),
                             pl.get("table.header.face", "bold"), "table.header.*"),
    BatzHeading = text.style(pl.get("table.title.font", "Arial"), pl.get("table.title.size", 12),
                             pl.get("table.title.face", "bold"), "table.title.*"),
    Caption     = text.style(pl.get("table.caption.font", "Arial"), pl.get("table.caption.size", 10),
                             pl.get("table.caption.face", ""), "table.caption.*"))

  if (!requireNamespace("officer", quietly = TRUE) || !requireNamespace("xml2", quietly = TRUE)) {
    stop("batz.generate_appendix.aru() needs the 'officer' and 'xml2' packages: install.packages(\"officer\")",
         call. = FALSE)
  }
  if (!isTRUE(word) && !isTRUE(pdf)) stop("At least one of `word` and `pdf` must be TRUE.", call. = FALSE)
  ## photo size and labels: pltop.generate_appendix.aru photo.width / photo.height / photo.labels
  for (a in c("photo.width", "photo.height")) {
    v <- suppressWarnings(as.numeric(pl.get(a, if (a == "photo.width") "3.1" else "4")))
    if (length(v) != 1 || is.na(v) || v <= 0)
      stop(FN, ": ", pltop.tab, " ", a, " must be one number greater than 0 (inches).", call. = FALSE)
    assign(a, v)
  }
  show.time <- switch(toupper(trimws(pl.get("show.time", "FALSE"))), "TRUE" = , "T" = , "1" = TRUE, "FALSE" = , "F" = , "0" = FALSE,
                      stop(FN, ": ", pltop.tab, " show.time must be TRUE or FALSE.", call. = FALSE))
  photo.labels <- switch(toupper(trimws(pl.get("photo.labels", "TRUE"))), "TRUE" = , "T" = , "1" = TRUE, "FALSE" = , "F" = , "0" = FALSE,
                         stop(FN, ": ", pltop.tab, " photo.labels must be TRUE or FALSE.", call. = FALSE))
  if (!isTRUE(collate) && !isTRUE(separate)) stop("At least one of `collate` and `separate` must be TRUE.", call. = FALSE)
  ## the shipped template is the terrestrial appendix; other survey types can
  ## be added later as their own named templates
  if (is.null(template)) template <- "terrestrial"
  if (length(template) == 1 && !grepl("\\.docx$", template, ignore.case = TRUE)) {
    tname <- paste0("batz.aru.appendix.", tolower(template), ".template.docx")
    tpath <- system.file("templates", tname, package = "Batz")
    if (!nzchar(tpath)) tpath <- system.file("templates", tname, package = "batz")
    if (!nzchar(tpath)) stop("No built-in template \"", template, "\" (looked for inst/templates/", tname,
                             ") - pass `template` = path to a .docx.", call. = FALSE)
    template <- tpath
  }
  if (!nzchar(template) || !file.exists(template)) {
    stop("Template not found - pass `template` = path to batz.aru.appendix.template.docx.", call. = FALSE)
  }
  if (sv$save && !dir.exists(dir.save)) dir.create(dir.save, recursive = TRUE)

  ## --- 1. load the forms ----------------------------------------------------
  ## `data` may be a folder - the site-forms workbook is found in it (and,
  ## when photo.dir = NULL, the photos are searched for in it)
  if (is.character(data) && length(data) == 1 && dir.exists(data)) {
    data.dir <- data
    xl <- list.files(data.dir, pattern = "\\.xlsx$", recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
    xl <- xl[!grepl("^~\\$", basename(xl)) & !grepl("(^|/)archive(/|$)", tolower(dirname(xl)))]
    if (length(xl) == 0) stop("No .xlsx workbook found in ", data.dir, call. = FALSE)
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Reading an .xlsx needs the 'readxl' package.", call. = FALSE)
    form.rx <- "quad|deploy|habitat|serv|survice"
    n.forms <- vapply(xl, function(f) {
      s <- tryCatch(readxl::excel_sheets(f), error = function(e) character(0))
      sum(grepl(form.rx, s, ignore.case = TRUE))
    }, numeric(1))
    xl <- xl[n.forms == max(n.forms)]
    if (max(n.forms) < 2 && length(xl) > 1)
      stop("Found ", length(xl), " .xlsx files in ", data.dir, " but none has the site-form tabs (quad, habitat/deploy, service). ",
           "Merge the Survey123 exports first with batz.prep_survey123.aru.list(), or pass `data` = the workbook path.", call. = FALSE)
    if (length(xl) > 1) {
      xl <- xl[order(file.mtime(xl), decreasing = TRUE)]
      cat("NOTE: ", length(xl), " workbooks with site-form tabs in the data folder - using the newest: ", basename(xl[1]),
          " (others: ", paste(basename(xl[-1]), collapse = ", "), ")\n", sep = "")
    }
    data <- xl[1]
    cat("Data: ", data, "\n", sep = "")
    if (is.null(photo.dir)) {
      img <- list.files(data.dir, pattern = "\\.(jpe?g|png|heic|heif|tiff?)$", recursive = TRUE, ignore.case = TRUE)
      if (length(img) > 0) {
        photo.dir <- data.dir
        cat("Photos: photo.dir = NULL, so the data folder is searched for photos (", length(img), " found)\n", sep = "")
      }
    }
  }
  if (is.character(data) && length(data) == 1) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Reading an .xlsx needs the 'readxl' package.", call. = FALSE)
    if (!file.exists(data)) stop("File not found: ", data, call. = FALSE)
    sheets <- readxl::excel_sheets(data)
    tabs.in <- lapply(sheets, function(s) as.data.frame(
      readxl::read_excel(data, sheet = s, .name_repair = "minimal"), stringsAsFactors = FALSE, check.names = FALSE))
    names(tabs.in) <- sheets
  } else if (is.list(data) && !is.data.frame(data) && length(data) > 0 && !is.null(names(data))) {
    ## only the data-frame elements are tabs: the list from
    ## batz.prep_survey123.aru.list() also holds $headers.db (a list of
    ## tables), $file and others, which are skipped
    is.tab <- vapply(data, is.data.frame, logical(1))
    if (!any(is.tab)) stop("`data` is a list with no data frames - give the Survey123 .xlsx or a named list of data frames.", call. = FALSE)
    tabs.in <- lapply(data[is.tab], as.data.frame, stringsAsFactors = FALSE, check.names = FALSE)
  } else {
    stop("`data` must be the path to the Survey123 .xlsx export or a named list of data frames.", call. = FALSE)
  }
  tabs.in <- lapply(tabs.in, function(df) util_headers.std(special.strip(df, strip.special)$df))   # headings with "." or "_"

  ref <- survey123.ref.headers()
  required.tabs <- c("quad", "deploy", "service")
  tab.alias <- list(quad = c("quad", "quadrant", "quads"),
                    deploy = c("deploy", "deployment", "habitat", "deployments"),
                    service = c("service", "survice", "servicing", "services"))   # "survice": the Survey123 form's own tab name
  found <- setNames(rep(NA_character_, 3), required.tabs)
  for (t in required.tabs) {
    hit <- names(tabs.in)[key(names(tabs.in)) %in% key(tab.alias[[t]])]
    if (length(hit) > 0) found[t] <- hit[1]
  }
  ## fallback: the unused tab whose headers best match the form (>= 50%)
  for (t in required.tabs[is.na(found)]) {
    want <- key(ref$survey123.header[ref$tab == t])
    cand <- setdiff(names(tabs.in), found)
    if (length(cand) == 0 || length(want) == 0) next
    score <- vapply(cand, function(s) mean(want %in% key(names(tabs.in[[s]]))), numeric(1))
    if (max(score) >= 0.5) found[t] <- cand[which.max(score)]
  }
  missing.tabs <- required.tabs[is.na(found)]
  if (length(missing.tabs) == length(required.tabs)) {
    stop("none of the required tabs are present: ", paste(required.tabs, collapse = ", "), call. = FALSE)
  }
  if (length(missing.tabs) > 0) {
    msg <- paste0("Tabs missing from input data: ", paste(missing.tabs, collapse = ", "),
                  " do you still wish to continue?")
    go <- continue.missing
    if (is.null(go)) {
      if (interactive()) {
        ans <- readline(paste0(msg, " (Y/N): "))
        go <- toupper(substr(trimws(ans), 1, 1)) == "Y"
      } else {
        stop(msg, "\n(not an interactive session - set continue.missing = TRUE to continue)", call. = FALSE)
      }
    } else {
      cat(msg, if (isTRUE(go)) "Y (continue.missing = TRUE)\n" else "N (continue.missing = FALSE)\n")
    }
    if (!isTRUE(go)) stop("Stopped - missing tabs: ", paste(missing.tabs, collapse = ", "), call. = FALSE)
  }

  ## --- 2. Survey123 headers -> Batz headers ----------------------------------
  to.batz <- function(df, tab) {
    if (is.null(df)) return(NULL)
    r <- ref[ref$tab == tab, ]
    src <- key(names(df))
    target <- r$batz.header[match(src, key(r$survey123.header))]
    ## a Batz header with its earlier spelling (e.g.
    ## vegetation.understroy_clutter) is renamed to the corrected spelling
    renamed <- survey123.ref.renamed()
    hit <- is.na(target) & src %in% key(renamed$header.old)
    target[hit] <- renamed$header.new[match(src[hit], key(renamed$header.old))]
    ## a column already named with the Batz header is kept
    already <- is.na(target) & src %in% key(r$batz.header)
    target[already] <- r$batz.header[match(src[already], key(r$batz.header))]
    target[is.na(target)] <- names(df)[is.na(target)]
    out <- list()
    for (tg in unique(target)) {
      idx <- which(target == tg)
      v <- df[[idx[1]]]
      for (j in idx[-1]) {
        w <- df[[j]]
        if (inherits(v, "POSIXct") || inherits(w, "POSIXct")) {
          fill <- is.na(v) & !is.na(w)
          if (any(fill)) v[fill] <- w[fill]
        } else {
          vc <- as.character(v); wc <- as.character(w)
          use <- (is.blank(vc) | tolower(trimws(vc)) == "other") & !is.blank(wc)
          vc[use] <- wc[use]
          v <- vc
        }
      }
      out[[tg]] <- v
    }
    as.data.frame(out, stringsAsFactors = FALSE, check.names = FALSE)
  }
  aru.habitat <- to.batz(if (is.na(found["deploy"])) NULL else tabs.in[[found["deploy"]]], "deploy")
  aru.quad    <- to.batz(if (is.na(found["quad"])) NULL else tabs.in[[found["quad"]]], "quad")
  aru.service <- to.batz(if (is.na(found["service"])) NULL else tabs.in[[found["service"]]], "service")

  ## --- 3. project subset -----------------------------------------------------
  projects <- unique(clean(unlist(lapply(list(aru.habitat, aru.service), function(df)
    if (!is.null(df) && "project.name" %in% names(df)) df$project.name))))
  projects <- projects[nzchar(projects)]
  if (nzchar(trimws(project.name))) {
    keep.proj <- function(df) {
      if (is.null(df) || !("project.name" %in% names(df))) return(df)
      df[key(df$project.name) == key(project.name), , drop = FALSE]
    }
    aru.habitat <- keep.proj(aru.habitat); aru.service <- keep.proj(aru.service)
    if (!is.null(aru.quad) && !is.null(aru.habitat) && all(c("parentglobalid") %in% names(aru.quad)) &&
        "globalid" %in% names(aru.habitat)) {
      aru.quad <- aru.quad[aru.quad$parentglobalid %in% aru.habitat$globalid, , drop = FALSE]
    }
    proj.label.file <- project.name
  } else {
    if (length(projects) > 1) {
      stop("The data holds more than one project (", paste(projects, collapse = ", "),
           ") - set project.name to the one to report on.", call. = FALSE)
    }
    proj.label.file <- if (length(projects) == 1) projects else "project"
  }
  site.source <- if (!is.null(aru.habitat)) aru.habitat else aru.service
  if (is.null(site.source) || nrow(site.source) == 0 || !("aru.name" %in% names(site.source))) {
    stop("No records with an aru.name (Site) left for project.name = \"", project.name, "\".", call. = FALSE)
  }

  ## --- 4. value helpers --------------------------------------------------------
  choices <- survey123.ref.choices()
  label <- function(x, list.name) {
    x <- clean(x)
    ch <- choices[choices$list.name == list.name, ]
    vapply(x, function(v) {
      if (!nzchar(v)) return("")
      parts <- trimws(strsplit(v, ",")[[1]])
      lab <- ch$label[match(tolower(parts), tolower(ch$name))]
      paste(ifelse(is.na(lab), parts, lab), collapse = ", ")
    }, character(1), USE.NAMES = FALSE)
  }
  fmt.dt <- function(x) {
    if (inherits(x, "POSIXct")) {
      ok <- !is.na(x)
      out <- rep("", length(x))
      lt <- as.POSIXlt(x[ok], tz = time.zone)
      out[ok] <- if (isTRUE(show.time)) {
        sprintf("%d/%d/%d %02d:%02d", lt$mon + 1, lt$mday, lt$year + 1900, lt$hour, lt$min)
      } else sprintf("%d/%d/%d", lt$mon + 1, lt$mday, lt$year + 1900)
      out
    } else if (inherits(x, "Date")) {
      out <- rep("", length(x)); ok <- !is.na(x)
      lt <- as.POSIXlt(x[ok])
      out[ok] <- sprintf("%d/%d/%d", lt$mon + 1, lt$mday, lt$year + 1900); out
    } else clean(x)
  }
  people <- function(x) gsub("\\s*,\\s*", ", ", clean(x))
  ## no target recovery date in the data -> 28 days after deployment (date only)
  target.recovery <- function(dep) {
    d <- if (inherits(dep, "POSIXct")) as.Date(format(dep, tz = time.zone, "%Y-%m-%d"))
         else if (inherits(dep, "Date")) dep
         else suppressWarnings(as.Date(clean(dep), tryFormats = c("%m/%d/%Y", "%Y-%m-%d"), optional = TRUE))
    if (length(d) != 1 || is.na(d)) return("")
    lt <- as.POSIXlt(d + 28)
    sprintf("%d/%d/%d", lt$mon + 1, lt$mday, lt$year + 1900)
  }
  col <- function(df, name, i = 1) {
    if (is.null(df) || nrow(df) == 0 || !(name %in% names(df))) return("")
    df[[name]][i]
  }
  join <- function(...) { v <- clean(c(...)); paste(v[nzchar(v)], collapse = ", ") }
  first.of <- function(name) {
    for (df in list(hab, svc, qd)) {
      if (!is.null(df) && nrow(df) > 0 && name %in% names(df)) {
        v <- clean(df[[name]]); v <- v[nzchar(v)]
        if (length(v) > 0) return(v[1])
      }
    }
    ""
  }
  num6 <- function(x) { x <- suppressWarnings(as.numeric(x)); if (is.na(x)) "" else sprintf("%.6f", x) }
  newer <- function(df, new, old) { v <- clean(col(df, new)); if (nzchar(v)) v else clean(col(df, old)) }

  ## --- equipment inventory (optional) ------------------------------------------
  ## equipment.type of a serial field, from its Batz name (aru.serial,
  ## microphone.serial_new, ...) or from an inventory "type" value
  eq.of.field <- function(f) sub("\\..*$", "", f)
  eq.of.text <- function(x) {
    x <- tolower(clean(x))
    ifelse(!nzchar(x), NA_character_,
    ifelse(grepl("mic", x), "microphone",
    ifelse(grepl("hobo|temp|logger", x), "hobo",
    ifelse(grepl("power|batt|solar", x), "power",
    ifelse(grepl("aru|detector|recorder|song ?meter|sm[0-9]|chorus|audiomoth|ranger|d500|smart", x), "aru",
           NA_character_)))))
  }
  inv <- NULL
  ## the equipment database is carried by the package (Batz_reference_db tab
  ## DB_equipment.inventory) and is the default
  if (is.null(equipment.inventory)) {
    equipment.inventory <- tryCatch(batz.db("equipment.inventory"), error = function(e) NULL)
    if (!is.null(equipment.inventory))
      cat("NOTE: batz.generate_appendix.aru - no equipment.inventory given: the built-in inventory (Batz_reference_db, DB_equipment.inventory) is used.\n")
  } else if (isFALSE(equipment.inventory)) {
    equipment.inventory <- NULL
  }
  if (!is.null(equipment.inventory)) {
    ## a path to the equipment database (.xlsx/.csv) also works
    if (is.character(equipment.inventory) && length(equipment.inventory) == 1) {
      if (!file.exists(equipment.inventory)) stop("equipment.inventory file not found: ", equipment.inventory, call. = FALSE)
      equipment.inventory <- if (grepl("\\.csv$", equipment.inventory, ignore.case = TRUE)) {
        special.read.csv(equipment.inventory, stringsAsFactors = FALSE, check.names = FALSE)
      } else {
        as.data.frame(readxl::read_excel(equipment.inventory, .name_repair = "minimal"), check.names = FALSE)
      }
    }
    if (!is.data.frame(equipment.inventory)) {
      stop("`equipment.inventory` must be a data frame or the path to the equipment database.", call. = FALSE)
    }
    inv <- special.strip(as.data.frame(equipment.inventory, stringsAsFactors = FALSE), strip.special)$df
    names(inv) <- standardize.headers(names(inv))
    ## the equipment database uses batz.equipment_<field> headers - the
    ## "batz.equipment_" / "equipment_" prefix is ignored here
    short <- sub("^(batz_)?(equipment_)?", "", names(inv))
    pick <- function(cands) { h <- names(inv)[match(cands, short)]; h <- h[!is.na(h)]
                              if (length(h) > 0) h[1] else NA_character_ }
    inv.cols <- c(serial = pick(c("serial", "serial_number", "serial_no", "sn", "equipment_serial")),
                  make   = pick(c("make", "manufacturer", "brand")),
                  model  = pick(c("model")),
                  type   = pick(c("type", "equipment_type", "equipment", "category", "item")),
                  status = pick(c("working_status", "status", "condition")))
    if (is.na(inv.cols[["serial"]])) {
      stop("`equipment.inventory` needs a serial-number column (serial, serial.number, serial.no or sn).", call. = FALSE)
    }
    inv$.key  <- key(inv[[inv.cols[["serial"]]]])
    inv$.type <- if (!is.na(inv.cols[["type"]])) eq.of.text(inv[[inv.cols[["type"]]]]) else NA_character_
    inv$.type.label <- if (!is.na(inv.cols[["type"]])) clean(inv[[inv.cols[["type"]]]]) else ""
    inv <- inv[nzchar(inv$.key), , drop = FALSE]
  }
  inv.get <- function(serial, what) {
    if (is.null(inv) || is.na(inv.cols[[what]]) || !nzchar(clean(serial))) return("")
    i <- match(key(serial), inv$.key)
    if (is.na(i)) "" else clean(inv[[inv.cols[[what]]]][i])
  }
  ## "<make>, <model>, <serial>" for one piece of equipment; a blank make or
  ## model is filled from the inventory by serial number
  mms <- function(df, eq, serial = clean(col(df, paste0(eq, ".serial")))) {
    make  <- clean(col(df, paste0(eq, ".make")));  if (!nzchar(make))  make  <- inv.get(serial, "make")
    model <- clean(col(df, paste0(eq, ".model"))); if (!nzchar(model)) model <- inv.get(serial, "model")
    join(label(make, "aru_make"), if (eq == "aru") label(model, "aru_model") else model, serial)
  }
  ## no power make, model or serial at all = the ARU's internal batteries
  power.default <- "Internal power, 4 x D Batteries"
  or.else <- function(a, b) { a <- clean(a); if (nzchar(a)) a else clean(b) }
  serial.issues <- list()
  add.issue <- function(site, form, field, serial, issue) {
    serial.issues[[length(serial.issues) + 1]] <<- data.frame(aru.name = site, form = form, field = field,
      serial = serial, issue = issue, stringsAsFactors = FALSE)
  }

  sites <- sort(unique(clean(site.source$aru.name)))
  sites <- sites[nzchar(sites)]
  if (!is.null(aru.habitat) && !is.null(aru.service) && "aru.name" %in% names(aru.service)) {
    orphan <- setdiff(unique(clean(aru.service$aru.name)), "")
    orphan <- orphan[!(key(orphan) %in% key(sites))]
    if (length(orphan) > 0) {
      cat("NOTE: service records with no matching deployment (not reported): ",
          paste(orphan, collapse = ", "), "\n", sep = "")
    }
  }

  ## species lists - every unique species across the fields, each listed
  ## once: the dominant species field, then the "all species" field, then the
  ## quadrant species by frequency; spelling errors (one letter off another
  ## name used in the project's forms) take the spelling recorded most often
  ## heights and distances are meters - "4 m"; over 1000 m shown in km
  ## ("1.5 km"); non-numbers are left as they are
  fmt.m <- function(x) {
    x <- clean(x); v <- suppressWarnings(as.numeric(x))
    if (length(x) != 1 || is.na(v)) return(x)
    if (v > 1000) paste(format(round(v / 1000, 3), drop0trailing = TRUE, trim = TRUE), "km")
    else paste(format(v, drop0trailing = TRUE, trim = TRUE), "m")
  }
  species.merged <- character(0)
  survey.schedule.default <- "Continuous -30min Dusk to +30min Dawn"
  ## survey schedule text = $recording.label of the site's aru.scheduals rows
  ## (the data's own aru.scheduals tab when it has $recording.label, else
  ## Batz_reference_db): rows of the site's $aru.schedule, else rows whose
  ## $header.name column of the deployment record holds $header.value
  ## (e.g. survey.type = "Summer - Acoustic")
  sched.tab <- NULL
  st.in <- tabs.in[key(names(tabs.in)) %in% key(c("aru.scheduals", "aru.schedules"))]
  if (length(st.in) && "recording.label" %in% names(st.in[[1]]) && any(nzchar(clean(st.in[[1]]$recording.label))))
    sched.tab <- st.in[[1]]
  if (is.null(sched.tab)) sched.tab <- tryCatch(batz.db("aru.scheduals"), error = function(e) NULL)
  schedule.label <- function(rec) {
    if (is.null(sched.tab) || !("recording.label" %in% names(sched.tab)) || is.null(rec) || nrow(rec) == 0) return("")
    lab <- clean(sched.tab$recording.label)
    hit <- rep(FALSE, nrow(sched.tab))
    if ("aru.schedule" %in% names(rec) && nzchar(clean(rec$aru.schedule[1])) && "aru.schedule" %in% names(sched.tab))
      hit <- key(sched.tab$aru.schedule) == key(clean(rec$aru.schedule[1]))
    if (!any(hit) && all(c("header.name", "header.value") %in% names(sched.tab))) {
      for (i in seq_len(nrow(sched.tab))) {
        hn <- clean(sched.tab$header.name[i])
        if (nzchar(hn) && hn %in% names(rec)) hit[i] <- key(clean(rec[[hn]][1])) == key(clean(sched.tab$header.value[i]))
      }
    }
    lab <- unique(lab[hit & nzchar(lab)])
    paste(lab, collapse = "; ")
  }
  split.species <- function(v) {
    x <- unlist(lapply(v, function(e) unlist(strsplit(clean(e), "\\s*[,;]\\s*"))))
    x <- trimws(gsub("\\s+", " ", x)); x[nzchar(x)]
  }
  ## every species name in the project's deployment and quadrant forms
  species.cols <- c("vegetation.tree_dominant.species", "vegetation.tree_all.species",
                    "vegetation.understory_dominant.species", "vegetation.understory_all.species",
                    "vegetation.tree_tree1.species", "vegetation.tree_tree2.species", "vegetation.tree_tree3.species",
                    "vegetation.sapling_species1", "vegetation.sapling_species2", "vegetation.sapling_species3")
  species.vocab <- split.species(c(
    unlist(lapply(intersect(species.cols, names(aru.habitat)), function(cl) aru.habitat[[cl]])),
    unlist(lapply(intersect(species.cols, names(aru.quad)), function(cl) aru.quad[[cl]]))))
  vocab.n <- table(tolower(species.vocab))
  fix.species <- function(sp) {
    cand <- unique(species.vocab[nchar(species.vocab) >= 5 & nchar(sp) >= 5 &
                                   as.vector(utils::adist(tolower(sp), tolower(species.vocab))) <= 1])
    cand <- cand[!duplicated(tolower(cand))]
    if (length(cand) == 0) return(sp)
    n <- as.numeric(vocab.n[tolower(cand)]); n[is.na(n)] <- 0
    best <- cand[order(-n, tolower(cand) != tolower(sp))][1]
    if (tolower(best) == tolower(sp)) return(sp)
    if (max(n) <= as.numeric(vocab.n[tolower(sp)])) return(sp)   # no more common spelling
    species.merged <<- unique(c(species.merged, paste0(sp, " -> ", best)))
    best
  }
  species.list <- function(..., quad = list()) {
    q <- split.species(quad)
    q.order <- if (length(q) > 0) names(sort(table(q), decreasing = TRUE)) else character(0)
    x <- vapply(c(split.species(list(...)), q.order), fix.species, character(1), USE.NAMES = FALSE)
    if (length(x) == 0) return("")
    paste(x[!duplicated(tolower(x))], collapse = ", ")
  }
  qcol <- function(df, name) if (!is.null(df) && nrow(df) > 0 && name %in% names(df)) df[[name]] else character(0)
  habitat.values <- function(h, qd) {
    water.site <- label(col(h, "water.resources_site"), "water_resources")
    water.dist <- fmt.m(col(h, "water.resources_distance.to.microphone"))
    ## no distance and "No water resources present at site" -> "None present"
    if (!nzchar(water.dist) && tolower(trimws(water.site)) == "no water resources present at site") water.dist <- "None present"
    list(
      hab.assessment.date        = fmt.dt(col(h, "date.deployment")),
      site.description_basic     = clean(col(h, "site.description_basic")),
      targeted.feature           = clean(col(h, "targeted.feature")),
      roosting.habitat_bats      = species.list(label(col(h, "roosting.habitat_bats"), "roost_habitat"),
                                                label(col(h, "roosting.habitat_bats_collated"), "roost_habitat")),
      water.resources_site       = water.site,
      water.resources_distance   = water.dist,
      water.resources_type       = label(col(h, "water.resources_type.nearestbody"), "water_type"),
      tree.species.dominant      = species.list(col(h, "vegetation.tree_dominant.species")),
      tree.species.all           = species.list(col(h, "vegetation.tree_dominant.species"), col(h, "vegetation.tree_all.species"),
                                                quad = list(qcol(qd, "vegetation.tree_tree1.species"), qcol(qd, "vegetation.tree_tree2.species"),
                                                            qcol(qd, "vegetation.tree_tree3.species"))),
      ## the form's dominant understory species; when blank, the quadrant
      ## sapling species (most often recorded first)
      understory.species.dominant = or.else(species.list(col(h, "vegetation.understory_dominant.species")),
                                            species.list(quad = list(qcol(qd, "vegetation.sapling_species1"), qcol(qd, "vegetation.sapling_species2"),
                                                                     qcol(qd, "vegetation.sapling_species3")))),
      understory.species.all     = species.list(col(h, "vegetation.understory_dominant.species"), col(h, "vegetation.understory_all.species"),
                                                quad = list(qcol(qd, "vegetation.sapling_species1"), qcol(qd, "vegetation.sapling_species2"),
                                                            qcol(qd, "vegetation.sapling_species3"))),
      tree.dbh.stand             = label(col(h, "vegetation.tree_estimated.dbh"), "dbh_stand"),
      tree.stand.age             = label(col(h, "vegetation.tree_estimated.agerange"), "age_stand"),
      understory.clutter         = label(col(h, "vegetation.understory_clutter"), "understory"),
      understory.clutter.distance = fmt.m(col(h, "vegetation.understory_clutter.distance")),
      landcover                  = label(col(h, "landcover"), "land_cover")
    )
  }
  site.values <- list(); service.rows <- list(); habitat.rows <- list()
  for (s in sites) {
    hab <- if (!is.null(aru.habitat)) aru.habitat[key(aru.habitat$aru.name) == key(s), , drop = FALSE] else NULL
    if (!is.null(hab) && nrow(hab) > 1) {
      if ("date.deployment" %in% names(hab)) hab <- hab[order(hab$date.deployment), , drop = FALSE]
      cat("NOTE: ", nrow(hab), " deployment records for ", s, " - the first is used.\n", sep = "")
    }
    svc <- if (!is.null(aru.service) && "aru.name" %in% names(aru.service))
      aru.service[key(aru.service$aru.name) == key(s), , drop = FALSE] else NULL
    if (!is.null(svc) && nrow(svc) > 0 && "date" %in% names(svc)) svc <- svc[order(svc$date), , drop = FALSE]
    qd <- if (!is.null(aru.quad) && "aru.name" %in% names(aru.quad))
      aru.quad[key(aru.quad$aru.name) == key(s), , drop = FALSE] else NULL

    is.retrieval <- if (!is.null(svc) && nrow(svc) > 0 && "visit.reason" %in% names(svc))
      tolower(clean(svc$visit.reason)) == "retrieval" else logical(if (is.null(svc)) 0 else nrow(svc))
    maint <- if (!is.null(svc)) svc[!is.retrieval, , drop = FALSE] else NULL
    retr  <- if (!is.null(svc) && any(is.retrieval)) svc[max(which(is.retrieval)), , drop = FALSE] else NULL
    svc.dates <- if (!is.null(svc) && nrow(svc) > 0 && "date" %in% names(svc)) svc$date else NULL
    maint.dates <- if (!is.null(maint) && nrow(maint) > 0 && "date" %in% names(maint)) fmt.dt(maint$date) else character(0)
    final.rec <- if (length(svc.dates) > 0 && any(!is.na(svc.dates))) fmt.dt(utils::tail(svc.dates[!is.na(svc.dates)], 1)) else ""

    ## equipment replaced on a visit is added to that visit's notes as
    ## "<old serial> -> <new serial>". The old serial is the one on the
    ## service form, else the one deployed / last put in.
    eqs <- c("aru", "microphone", "power", "hobo")
    cur <- setNames(lapply(eqs, function(e) clean(col(hab, paste0(e, ".serial")))), eqs)
    repl.txt <- if (!is.null(svc)) rep("", nrow(svc)) else character(0)
    for (i in seq_len(if (is.null(svc)) 0 else nrow(svc))) {
      for (e in eqs) {
        old.in <- clean(col(svc, paste0(e, ".serial"), i))
        new    <- clean(col(svc, paste0(e, ".serial_new"), i))
        if (nzchar(old.in) && nzchar(cur[[e]]) && key(old.in) != key(cur[[e]])) {
          add.issue(s, "aru.service", paste0(e, ".serial"), old.in,
                    paste0("differs from the serial deployed / last put in (", cur[[e]], ")"))
        }
        if (nzchar(new)) {
          old <- if (nzchar(old.in)) old.in else if (nzchar(cur[[e]])) cur[[e]] else "unknown"
          repl.txt[i] <- paste(c(repl.txt[i][nzchar(repl.txt[i])], paste(old, "->", new)), collapse = "; ")
          cur[[e]] <- new
        }
      }
    }
    maint.repl <- if (!is.null(svc)) repl.txt[!is.retrieval] else character(0)

    v <- list(
      client          = { x <- first.of("client"); if (nzchar(x)) x else client },
      client.contact  = { x <- first.of("client.contact"); if (nzchar(x)) x else client.contact },
      project.label   = { x <- first.of("project.label"); if (nzchar(x)) x else project.label },
      project.code    = { x <- first.of("project.code"); if (nzchar(x)) x else project.code },
      project.manager = { x <- first.of("project.manager"); if (nzchar(x)) x else project.manager },
      biologist.permitted     = clean(col(hab, "biologist.permitted")),
      permit.federal          = clean(col(hab, "permit.federal")),
      personnel.bri           = people(col(hab, "personnel.bri")),
      date.habitat.assessment = fmt.dt(col(hab, "date.habitat.assessment")),
      date.deployment         = fmt.dt(col(hab, "date.deployment")),
      date.recovery_planned   = or.else(fmt.dt(col(hab, "date.recovery_planned")), target.recovery(col(hab, "date.deployment"))),
      date.recovery_final     = final.rec,
      dates.service           = if (length(maint.dates) > 0) paste(maint.dates, collapse = "; ") else "None",
      survey.type             = label(col(hab, "survey.type"), "survey_type"),
      site.type               = label(col(hab, "site.type"), "site_type"),
      landowner.info          = clean(col(hab, "landowner.info")),
      aru.label               = { x <- clean(col(hab, "aru.label")); if (nzchar(x)) x else s },
      aru.name                = s,
      county                  = clean(col(hab, "county")),
      state                   = label(col(hab, "state"), "state"),
      coordinates             = join(num6(col(hab, "latitude")), num6(col(hab, "longitude"))),
      aru.make.model.serial   = mms(hab, "aru"),
      power.make.model.serial = { x <- mms(hab, "power"); if (nzchar(x)) x else power.default },
      microphone.make.model.serial = mms(hab, "microphone"),
      microphone.height       = fmt.m(col(hab, "microphone.height")),
      microphone.orientation_horizontal = clean(col(hab, "microphone.orientation_horizontal")),
      microphone.orientation_vertical  = clean(col(hab, "microphone.orientation_vertical")),
      system.check_timings    = label(col(hab, "system.check_timings"), "yes_no"),
      system.check_hardware   = label(col(hab, "system.check_hardware"), "yes_no"),
      ## blank = the standard NABat schedule
      survey.schedule         = or.else(col(hab, "survey.schedule"), or.else(schedule.label(hab), survey.schedule.default)),
      recovery.date           = if (!is.null(retr)) fmt.dt(col(retr, "date")) else "No retrieval visit recorded",
      recovery.aru            = if (!is.null(retr)) mms(retr, "aru", newer(retr, "aru.serial_new", "aru.serial")) else "",
      recovery.power          = if (!is.null(retr)) {
        x <- mms(retr, "power", newer(retr, "power.serial_new", "power.serial")); if (nzchar(x)) x else power.default
      } else "",
      recovery.microphone     = if (!is.null(retr)) mms(retr, "microphone", newer(retr, "microphone.serial_new", "microphone.serial")) else "",
      ## blank at recovery -> the deployment values
      recovery.microphone.height = if (is.null(retr)) "" else
        fmt.m(or.else(col(retr, "microphone.height"), col(hab, "microphone.height"))),
      recovery.microphone.orientation_horizontal = if (is.null(retr)) "" else
        or.else(col(retr, "microphone.orientation_horizontal"), col(hab, "microphone.orientation_horizontal")),
      recovery.microphone.orientation_vertical  = if (is.null(retr)) "" else
        or.else(col(retr, "microphone.orientation_vertical"), col(hab, "microphone.orientation_vertical")),
      recovery.status.checks  = label(col(retr, "system.check_status"), "yes_no"),
      recovery.notes          = clean(col(retr, "notes")),
      recovery.system.check_timings  = label(col(retr, "system.check_timings"), "yes_no"),
      recovery.system.check_hardware = label(col(retr, "system.check_hardware"), "yes_no"),
      recovery.survey.schedule       = if (is.null(retr)) "" else
        or.else(col(retr, "survey.schedule"), or.else(col(hab, "survey.schedule"), or.else(schedule.label(hab), survey.schedule.default)))
    )
    site.values[[s]] <- v
    ## one Habitat Assessment table per deployment (habitat) record
    habitat.rows[[s]] <- if (!is.null(hab) && nrow(hab) > 0) {
      lapply(seq_len(nrow(hab)), function(i) {
        qd.i <- if (!is.null(qd) && "parentglobalid" %in% names(qd) && "globalid" %in% names(hab)) {
          q2 <- qd[qd$parentglobalid %in% hab$globalid[i], , drop = FALSE]; if (nrow(q2) > 0) q2 else qd
        } else qd
        habitat.values(hab[i, , drop = FALSE], qd.i)
      })
    } else list(habitat.values(NULL, qd))
    service.rows[[s]] <- if (!is.null(maint) && nrow(maint) > 0) {
      data.frame(service.date      = fmt.dt(if ("date" %in% names(maint)) maint$date else rep(NA, nrow(maint))),
                 service.personnel = people(if ("personnel.bri" %in% names(maint)) maint$personnel.bri else ""),
                 service.actions   = label(if ("actions.performed" %in% names(maint)) maint$actions.performed else "",
                                           "sitevisit_maintenance_action"),
                 service.notes     = {
                   nt <- clean(if ("notes" %in% names(maint)) maint$notes else rep("", nrow(maint)))
                   ifelse(nzchar(maint.repl), ifelse(nzchar(nt), paste(nt, maint.repl, sep = "; "), maint.repl), nt)
                 },
                 stringsAsFactors = FALSE)
    } else {
      data.frame(service.date = "None", service.personnel = "", service.actions = "", service.notes = "",
                 stringsAsFactors = FALSE)
    }
  }

  ## --- captions: pltop text with <ARU.LABEL>, <$date.deployment>, ... --------
  unknown.tokens <- character(0)
  token.value <- function(tok, v) {
    k <- key(tok)
    if (k == "daterecovery") {                        # retrieval date, else final recovery/last service
      r <- clean(v$recovery.date)
      return(if (nzchar(r) && r != "No retrieval visit recorded") r else clean(v$date.recovery_final))
    }
    i <- match(k, key(names(v)))
    if (is.na(i)) { unknown.tokens <<- unique(c(unknown.tokens, tok)); return(NA_character_) }
    clean(v[[i]])
  }
  fill.tokens <- function(txt, v) {
    if (!nzchar(txt)) return("")
    m <- gregexpr("<\\s*\\$?\\s*[A-Za-z0-9._]+\\s*>", txt)
    regmatches(txt, m) <- lapply(regmatches(txt, m), function(tk) {
      val <- vapply(tk, function(t1) token.value(gsub("[<>$[:space:]]", "", t1), v), character(1))
      ifelse(is.na(val), tk, val)
    })
    gsub("\\s{2,}", " ", txt)
  }
  for (s in sites) for (b in names(caption.text))
    site.values[[s]][[paste0("caption.", b)]] <- fill.tokens(caption.text[[b]], site.values[[s]])
  if (length(unknown.tokens))
    cat("NOTE: ", FN, " - caption field(s) not found in $sites, left as written: <",
        paste(unknown.tokens, collapse = ">, <"), ">\n", sep = "")

  ## --- serial-number check against the inventory -----------------------------
  if (!is.null(inv)) {
    ## a serial number must not appear under more than one equipment type in
    ## the inventory (same-type repeats are only listed in a NOTE)
    by.serial <- split(inv$.type.label, inv$.key)
    multi <- by.serial[vapply(by.serial, function(t) length(unique(tolower(t))) > 1, logical(1))]
    for (k in names(multi)) {
      add.issue("", "equipment.inventory", "serial", clean(inv[[inv.cols[["serial"]]]][match(k, inv$.key)]),
                paste0("listed under more than one equipment type: ", paste(unique(multi[[k]]), collapse = ", ")))
    }
    same <- names(by.serial)[vapply(by.serial, function(t) length(t) > 1 && length(unique(tolower(t))) == 1, logical(1))]
    if (length(same) > 0) {
      cat("NOTE: serial(s) listed more than once in equipment.inventory (same equipment type): ",
          paste(clean(inv[[inv.cols[["serial"]]]][match(same, inv$.key)]), collapse = ", "), "\n", sep = "")
    }
    for (form in c("aru.habitat", "aru.service")) {
      df <- get(form)
      if (is.null(df) || !("aru.name" %in% names(df))) next
      df <- df[key(df$aru.name) %in% key(sites), , drop = FALSE]
      for (f in grep("serial", names(df), value = TRUE)) {
        vals <- clean(df[[f]])
        for (i in which(nzchar(vals))) {
          j <- match(key(vals[i]), inv$.key)
          if (is.na(j)) {
            add.issue(clean(df$aru.name[i]), form, f, vals[i], "not in equipment.inventory")
          } else if (!is.na(inv$.type[j]) && !is.na(eq.of.text(eq.of.field(f))) &&
                     inv$.type[j] != eq.of.text(eq.of.field(f))) {
            add.issue(clean(df$aru.name[i]), form, f, vals[i],
                      paste0("listed in equipment.inventory as ", inv$.type[j]))
          }
          ## equipment not marked working (Retired, Out of Commission,
          ## Missing) in the database
          if (!is.na(j) && !is.na(inv.cols[["status"]])) {
            st <- clean(inv[[inv.cols[["status"]]]][j])
            if (nzchar(st) && tolower(st) != "working") {
              add.issue(clean(df$aru.name[i]), form, f, vals[i], paste0("equipment.inventory status: ", st))
            }
          }
        }
      }
    }
  }
  serial.check <- if (length(serial.issues) > 0) unique(do.call(rbind, serial.issues)) else
    data.frame(aru.name = character(0), form = character(0), field = character(0), serial = character(0),
               issue = character(0), stringsAsFactors = FALSE)
  if (nrow(serial.check) > 0) {
    cat("NOTE: ", nrow(serial.check), " serial-number issue(s) - see $serial.check:\n", sep = "")
    for (k in seq_len(min(10, nrow(serial.check)))) {
      cat("  ", serial.check$aru.name[k], " ", serial.check$field[k], " ", serial.check$serial[k], ": ",
          serial.check$issue[k], "\n", sep = "")
    }
    if (nrow(serial.check) > 10) cat("  ... (", nrow(serial.check) - 10, " more)\n", sep = "")
  }

  if (length(species.merged) > 0) {
    cat("NOTE: species spellings corrected to the spelling recorded most often: ",
        paste(species.merged, collapse = "; "), "\n", sep = "")
  }

  ## --- 4b. photos and figures (only those named in layout) ---------------------
  img.keys <- c("photo.detector_setup", "photo.microphone_view", "photo.north", "photo.east",
                "photo.south", "photo.west", "figure.bullseye", "figure.sm4")
  site.images <- setNames(lapply(sites, function(s) list()), sites)
  img.dir <- file.path(tempdir(), paste0("aru.appendix.img.", stamp0 <- format(Sys.time(), "%H%M%OS3")))
  dir.create(img.dir, recursive = TRUE, showWarnings = FALSE)
  has.magick <- requireNamespace("magick", quietly = TRUE)
  ## an image ready for Word (jpg/png, oriented, max 1600 px), or NA + reason
  prep.image <- function(f) {
    ext <- tolower(tools::file_ext(f))
    if (has.magick) {
      out <- file.path(img.dir, paste0(sub("\\.[^.]*$", "", basename(f)), "_", sample.int(1e6, 1), ".jpg"))
      ## full-size phone photos (12 MP) fill ImageMagick's pixel cache over a
      ## long run ("cache resources exhausted"), so each image is freed (gc)
      ## after use and a failed read is tried once more
      convert.one <- function() {
        im <- magick::image_read(f)
        ## image_auto_orient() is magick >= 2.8; image_orient() before that
        im <- if ("image_auto_orient" %in% getNamespaceExports("magick")) magick::image_auto_orient(im) else magick::image_orient(im)
        im <- magick::image_resize(im, "1600x1600>")
        magick::image_write(im, out, format = "jpeg", quality = 85)
        rm(im)
        ## an empty result (e.g. a photo still syncing) would make
        ## Word/LibreOffice refuse to open the report
        file.exists(out) && file.size(out) > 0
      }
      ok <- tryCatch(convert.one(), error = function(e) FALSE)
      invisible(gc(verbose = FALSE))
      if (!ok) {
        ok <- tryCatch(convert.one(), error = function(e) FALSE)
        invisible(gc(verbose = FALSE))
      }
      if (ok) return(list(path = out, note = ""))
      return(list(path = NA_character_, note = paste0("Photo could not be read: ", basename(f))))
    }
    if (ext %in% c("jpg", "jpeg", "png")) return(list(path = f, note = ""))
    list(path = NA_character_, note = paste0("Photo is ", toupper(ext), " - install the 'magick' package to include it: ",
                                             basename(f)))
  }
  img.dims <- function(f) {
    d <- tryCatch({
      info <- magick::image_info(magick::image_read(f)); c(info$width, info$height)
    }, error = function(e) c(4, 3))
    as.numeric(d)
  }

  ## a site / folder name for matching: case, punctuation and common road-word
  ## abbreviations ignored ("Child's Rd" = "Childs Road", "Main St." = "Main Street")
  key.place <- function(x) {
    x <- tolower(as.character(x))
    ab <- c(road = "rd", street = "st", avenue = "ave", drive = "dr", lane = "ln", mount = "mt", mountain = "mtn",
            saint = "st", fort = "ft", point = "pt", creek = "crk", brook = "brk", river = "riv", pond = "pd",
            lake = "lk", hill = "hl", island = "is", junction = "jct", highway = "hwy", route = "rte")
    for (w in names(ab)) x <- gsub(paste0("\\b", w, "\\b"), ab[[w]], x)
    gsub("[^a-z0-9]+", "", x)
  }
  ## photos: <photo.dir>/<site>/..._<view>_... (any sub-folder; "Archive" skipped)
  if (!need.photos) {
    for (s in sites) for (v in img.keys[1:6]) site.values[[s]][[v]] <- "Not in layout"
  } else if (!is.null(photo.dir)) {
    if (!dir.exists(photo.dir)) stop("photo.dir not found: ", photo.dir, call. = FALSE)
    pf <- list.files(photo.dir, recursive = TRUE, full.names = TRUE)
    pf <- pf[grepl("\\.(jpe?g|png|heic|heif|tiff?)$", pf, ignore.case = TRUE)]
    pf <- pf[!grepl("(^|/)archive(/|$)", tolower(dirname(pf)))]
    views <- c(photo.detector_setup = "detector[ _-]*setup", photo.microphone_view = "mic(rophone)?[ _-]*view",
               photo.north = "(^|[_ -])north([_ .-]|$)", photo.east = "(^|[_ -])east([_ .-]|$)",   # "_North_", "_North-2026..", "North.jpg"
               photo.south = "(^|[_ -])south([_ .-]|$)", photo.west = "(^|[_ -])west([_ .-]|$)")
    ## only the views of the photo blocks in layout
    views.used <- c(if ("photo.setup" %in% lay) c("photo.detector_setup", "photo.microphone_view"),
                    if ("photo.northeast" %in% lay) c("photo.north", "photo.east"),
                    if ("photo.southwest" %in% lay) c("photo.south", "photo.west"))
    for (s in sites) {
      ## a file belongs to a site when its folder name, or one "_" part of
      ## its file name, is the site name (case/punctuation ignored)
      tok.hit <- vapply(strsplit(basename(pf), "_"), function(tk) key.place(s) %in% key.place(tk), logical(1))
      mine <- pf[key.place(basename(dirname(pf))) == key.place(s) | tok.hit]
      if (!length(mine) && length(views.used))
        cat(sprintf("NOTE: %s - no photo file or folder named after the site in photo.dir (folders there: %s) - rename the folder to the site name.\n",
                    s, paste(unique(basename(dirname(pf))), collapse = ", ")))
      for (v in names(views)) {
        if (!(v %in% views.used)) { site.values[[s]][[v]] <- "Not in layout"; next }
        cand <- mine[grepl(views[[v]], tolower(basename(mine)))]
        ## photos marked "New" are from a later move/re-setup - used only if nothing else
        if (any(!grepl("(^|[_ -])new([_ .-]|$)", tolower(basename(cand))))) cand <- cand[!grepl("(^|[_ -])new([_ .-]|$)", tolower(basename(cand)))]
        cand <- sort(cand)
        if (length(cand) == 0) { site.values[[s]][[v]] <- "No photo found"; next }
        if (length(cand) > 1) cat("NOTE: ", s, " - ", length(cand), " photos match ", sub("photo.", "", v),
                                  "; using ", basename(cand[1]), "\n", sep = "")
        pi <- prep.image(cand[1])
        if (is.na(pi$path)) { site.values[[s]][[v]] <- pi$note; cat("NOTE: ", s, " - ", pi$note, "\n", sep = ""); next }
        site.images[[s]][[v]] <- list(path = pi$path, width = photo.width, max.height = photo.height)   # at most photo.width x photo.height
        site.values[[s]][[v]] <- ""
      }
    }
  } else {
    for (s in sites) for (v in img.keys[1:6]) site.values[[s]][[v]] <- "No photo folder given (photo.dir)"
  }

  ## settings tables for the two plot functions: a data frame or a path;
  ## default = the built-in settings (Batz_reference_db, carried in R/sysdata.rda)
  ## a plot's settings table: from aes.plotopts, else the built-in table; its aes.style
  ## column (else the project column) becomes $override.value for the plot function
  load.opts <- function(tab, fn) {
    x <- ao.read(tab, fn)
    if (is.null(x)) x <- tryCatch(batz.db(paste0("plotopts.", fn)), error = function(e) NULL)
    if (is.null(x)) return(NULL)
    x <- as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
    col <- style.col(x, tab)
    if (!is.na(col) && col != "override.value") x$override.value <- x[[col]]
    if (!"override.value" %in% names(x)) x$override.value <- ""
    x
  }
  run.quiet <- function(expr) {
    res <- NULL
    msg <- utils::capture.output(res <- tryCatch(expr, error = function(e) e))
    res
  }

  ## the bullseye plot and the SM4 heatmap fit on one page together
  bull.max.height <- 3.0
  sm4.max.height  <- 3.6
  sm4.yaxis <- function(pp, g) {
    ref <- pp$y.start                               # noon at the start of the night
    half <- pp$bin.minutes * 30                     # half a tile, in seconds
    lo <- hi <- NULL
    if (!is.null(pp$sdb) && nrow(pp$sdb) > 0) {
      lo <- min(pp$sdb$dusk.time, na.rm = TRUE) - 30 * 60
      hi <- max(pp$sdb$dawn.time, na.rm = TRUE) + 30 * 60
    }
    dat <- pp$pd[!is.na(pp$pd$mins.oper) & pp$pd$mins.oper > 0, , drop = FALSE]
    if (nrow(dat) > 0) {
      lo <- min(c(lo, min(dat$tile.time) - half)); hi <- max(c(hi, max(dat$tile.time) + half))
      lo <- as.POSIXct(lo, origin = "1970-01-01", tz = attr(ref, "tzone"))
      hi <- as.POSIXct(hi, origin = "1970-01-01", tz = attr(ref, "tzone"))
    }
    if (is.null(lo) || !is.finite(as.numeric(lo)) || !is.finite(as.numeric(hi))) return(g)
    h.lo <- max(0, floor(as.numeric(difftime(lo, ref, units = "hours")) / 2) * 2)
    h.hi <- min(24, ceiling(as.numeric(difftime(hi, ref, units = "hours")) / 2) * 2)
    lim <- ref + c(h.lo, h.hi) * 3600
    br <- seq(lim[1], lim[2], by = "2 hours")
    ## 30 min more before the start, so some white (not scheduled) shows
    ## below the first recorded interval
    lim[1] <- lim[1] - 30 * 60
    lab <- format(br, "%H:%M"); lab[lab == "00:00"] <- "Midnight"; lab[lab == "12:00"] <- "Noon"
    ## legend on one line: Dawn / Dusk / Midnight, then the colour scale with
    ## its title to the right of it
    suppressMessages(g + ggplot2::scale_y_datetime(limits = lim, breaks = br, labels = lab, expand = c(0, 0),
                                                   oob = scales::oob_squish, name = "\nTime") +
                       ggplot2::coord_cartesian(ylim = lim, expand = FALSE) +
                       ggplot2::guides(colour = ggplot2::guide_legend(order = 1),
                                       fill = ggplot2::guide_colourbar(order = 2, direction = "horizontal",
                                                                       title.position = "right", title.vjust = 0.5,
                                                                       barwidth = grid::unit(3.2, "cm"),
                                                                       barheight = grid::unit(0.4, "cm"))) +
                       ggplot2::theme(legend.position = "bottom", legend.box = "horizontal",
                                      legend.box.just = "center") +
                       ggplot2::labs(title = NULL))   # no site name above the plot
  }

  ## halve the blank margin under the bullseye panels
  trim.bottom <- function(f) {
    tryCatch({
      im <- magick::image_read(f); info <- magick::image_info(im)
      rgb <- as.integer(magick::image_data(im, "rgb"))            # height x width x 3, 0-255
      used <- which(apply(rgb, 1, function(r) any(r < 0.98 * 255)))
      blank <- info$height - max(used)
      if (blank > 1) {
        ## keep the saved resolution (PNG pHYs is pixels per metre) and the colour type
        ph <- magick::image_attributes(im); ph <- ph$value[ph$property == "png:pHYs"]
        xr <- suppressWarnings(as.numeric(sub(".*x_res=([0-9.]+).*", "\\1", ph)))
        dpi <- if (length(xr) == 1 && !is.na(xr) && grepl("units=1", ph)) round(xr * 0.0254) else NA
        im <- magick::image_crop(im, magick::geometry_area(info$width, info$height - floor(blank / 2), 0, 0))
        magick::image_write(im, f, format = "png", density = if (is.na(dpi)) NULL else paste0(dpi, "x", dpi),
                            defines = c("png:color-type" = if (isTRUE(info$matte)) "6" else "2"))
      }
      invisible(TRUE)
    }, error = function(e) invisible(FALSE))
  }

  ## bullseye plot - batz.plot.bullseye_clutter.mic() per site
  aes.bull <- if (need.bullseye) load.opts("pltop.bullseye_clutter.mic", "batz.plot.bullseye_clutter.mic") else NULL
  if (!is.null(aes.bull)) {
    ## the mic icons ship in inst/img
    icon <- aes.bull$default.value[plotutil_param_key(aes.bull$parameter) == plotutil_param_key("icon.dir")]
    if (length(icon) == 1 && !dir.exists(icon)) {
      inst.img <- system.file("img", package = "Batz")
      if (!nzchar(inst.img)) inst.img <- system.file("img", package = "batz")
      if (nzchar(inst.img)) aes.bull$default.value[plotutil_param_key(aes.bull$parameter) == plotutil_param_key("icon.dir")] <- inst.img
    }
    ## a shorter figure (2.5 in panels, unless plot.height has its own
    ## override) so the bullseye plot and SM4 heatmap fit on one page
    ov.b <- intersect(c("override.value", "overide.value"), names(aes.bull))
    i.h <- which(plotutil_param_key(aes.bull$parameter) == plotutil_param_key("plot.height"))
    if (length(ov.b) > 0 && length(i.h) == 1 && (is.na(aes.bull[[ov.b[1]]][i.h]) || !nzchar(trimws(aes.bull[[ov.b[1]]][i.h])))) {
      aes.bull[[ov.b[1]]][i.h] <- "2.5"
    }
    ## panel titles (unless overridden)
    bull.titles <- c(mic.panel.title  = "Height and vertical orientation",
                     understory.title = "Direction and Understory Clutter",
                     canopy.title     = "Canopy Cover")
    for (tn in names(bull.titles)) {
      i.t <- which(plotutil_param_key(aes.bull$parameter) == plotutil_param_key(tn))
      if (length(ov.b) > 0 && length(i.t) == 1 && (is.na(aes.bull[[ov.b[1]]][i.t]) || !nzchar(trimws(aes.bull[[ov.b[1]]][i.t])))) {
        aes.bull[[ov.b[1]]][i.t] <- bull.titles[[tn]]
      }
    }
  }
  if (!need.bullseye) {
    for (s in sites) site.values[[s]]$figure.bullseye <- "Not in layout"
  } else if (!is.null(aru.quad) && !is.null(aru.habitat) && !is.null(aes.bull) &&
      all(c("aru.name", "quadrant", "canopy.cover", "understory.cover") %in% names(aru.quad))) {
    cover <- data.frame(aru.label = clean(aru.quad$aru.name), quadrant = clean(aru.quad$quadrant),
                        canopy = clean(aru.quad$canopy.cover), understory = clean(aru.quad$understory.cover),
                        stringsAsFactors = FALSE)
    names(cover) <- c("aru.label", "Select the quadrant you are assessing", "Canopy cover", "Understory cover")
    for (s in sites) {
      h <- aru.habitat[key(aru.habitat$aru.name) == key(s), , drop = FALSE][1, , drop = FALSE]
      cv <- cover[key(cover$aru.label) == key(s), , drop = FALSE]
      if (nrow(cv) == 0) { site.values[[s]]$figure.bullseye <- "No quadrant cover data for this site"; next }
      cv$aru.label <- s
      mic <- data.frame(aru.label = s, h1 = clean(col(h, "microphone.height")),
                        h2 = clean(col(h, "microphone.orientation_horizontal")),
                        h3 = clean(col(h, "microphone.orientation_vertical")), stringsAsFactors = FALSE)
      names(mic) <- c("aru.label", "Microphone Height", "Horizontal Microphone Orientation", "Vertical Microphone Orientation")
      d.out <- file.path(img.dir, paste0("bull.", key(s))); dir.create(d.out, showWarnings = FALSE)
      ## bar, then Understory, then Canopy Cover; the microphone-height
      ## bullseye panel is left out
      res <- run.quiet(batz.plot.bullseye_clutter.mic(data = cv, mic = mic, aes.plotopts = aes.bull, project.name = "fig.bullseye", dir.save = d.out,
                                               sub.plots = c("mic.bar", "understory.bull", "canopy.bull"),
                                               arrow.panel = "first", panel.labels = c("(a)", "(b)", "(c)"),
                                               title.size.adjust = -2))
      png.f <- list.files(d.out, pattern = "\\.png$", full.names = TRUE)
      if (inherits(res, "error") || length(png.f) == 0) {
        site.values[[s]]$figure.bullseye <- paste0("Figure not made: ", if (inherits(res, "error")) conditionMessage(res) else "no plot")
        cat("NOTE: ", s, " - bullseye plot not made\n", sep = "")
      } else {
        trim.bottom(png.f[1])
        site.images[[s]]$figure.bullseye <- list(path = png.f[1], width = 6.5, max.height = bull.max.height)
        site.values[[s]]$figure.bullseye <- ""
      }
    }
  } else {
    for (s in sites) site.values[[s]]$figure.bullseye <- if (is.null(aes.bull))
      "No pltop.bullseye_clutter.mic settings found (aes.plotopts or built-in)" else "No quadrant cover data"
  }

  ## SM4 heatmap - batz.plot.heatmap_aru.time() per site, from the merged SM4 log
  aes.sm4 <- if (need.heatmap) load.opts("pltop.heatmap_aru.time", "batz.plot.heatmap_aru.time") else NULL
  if (!need.heatmap) {
    for (s in sites) site.values[[s]]$figure.sm4 <- "Not in layout"
  } else if (!is.null(sm4.data) && !is.null(aes.sm4)) {
    if (is.character(sm4.data)) sm4.data <- special.read.csv(sm4.data, stringsAsFactors = FALSE, check.names = FALSE)
    sm <- as.data.frame(sm4.data, stringsAsFactors = FALSE)
    names(sm) <- standardize.headers(names(sm))
    if ("aru" %in% names(sm) && !("aru_name" %in% names(sm))) names(sm)[names(sm) == "aru"] <- "aru_name"
    is.pf <- all(c("aru_name", "date_monitoringnight", "mins_oper", "mins2_noon_mon") %in% names(sm))
    if (is.pf) {                                   # plot frame from batz.generate.pltfr_sm4(): used as it is
      sm4.sum <- data.frame(aru.name = clean(sm$aru_name), date.monitoringnight = format(sitevisit.to.date(sm$date_monitoringnight)),
                            mins.oper = suppressWarnings(as.numeric(sm$mins_oper)),
                            mins2.noon.mon = suppressWarnings(as.numeric(sm$mins2_noon_mon)), stringsAsFactors = FALSE)
      if ("aru_schedule" %in% names(sm)) sm4.sum$aru.schedule <- clean(sm$aru_schedule)
      sm4.sum <- sm4.sum[nzchar(sm4.sum$aru.name) & !is.na(sm4.sum$date.monitoringnight) & !is.na(sm4.sum$mins2.noon.mon), , drop = FALSE]
      cat("sm4.data: plot frame (batz.generate.pltfr_sm4) - $mins.oper used as it is\n")
    }
    if (!is.pf && !all(c("aru_name", "date", "time") %in% names(sm))) stop("sm4.data needs aru.name, date and time columns, or the plot frame from batz.generate.pltfr_sm4().", call. = FALSE)
    if (!is.pf) {
    ## each SM4 log line is one minute of recording: count lines per 15-min
    ## interval of the monitoring night (noon to noon, log times are local)
    dt.txt <- paste(clean(sm$date), clean(sm$time))
    dt <- as.POSIXct(rep(NA_real_, length(dt.txt)), origin = "1970-01-01", tz = "UTC")
    for (fmt in c("%m/%d/%Y %H:%M:%S", "%Y-%m-%d %H:%M:%S", "%m/%d/%Y %H:%M", "%Y-%m-%d %H:%M")) {
      todo <- is.na(dt)
      if (any(todo)) dt[todo] <- as.POSIXct(dt.txt[todo], format = fmt, tz = "UTC")
    }
    if (any(is.na(dt))) cat("NOTE: ", sum(is.na(dt)), " sm4.data row(s) with an unreadable date/time were skipped\n", sep = "")
    ok <- !is.na(dt) & nzchar(clean(sm$aru_name))
    sm <- sm[ok, , drop = FALSE]; dt <- dt[ok]
    night <- as.Date(dt) - ifelse(as.integer(format(dt, "%H")) < 12, 1, 0)
    m2n <- as.numeric(difftime(dt, as.POSIXct(paste(night, "12:00:00"), tz = "UTC"), units = "mins"))
    sm4.sum <- stats::aggregate(list(mins.oper = rep(1, length(dt))),
                                list(aru.name = clean(sm$aru_name), date.monitoringnight = format(night),
                                     mins2.noon.mon = floor(m2n / 15) * 15), sum)
    }
    sm4.sites <- unique(sm4.sum$aru.name)
    missing.sm4 <- sites[!(key(sites) %in% key(sm4.sites))]
    if (length(missing.sm4) > 0) cat("NOTE: no SM4 log data for: ", paste(missing.sm4, collapse = ", "), "\n", sep = "")
    ## sunrise/sunset for the Dawn/Dusk lines: batz.generate_suntimes.arulist()
    ## run on a temporary arulist built from the deployment coordinates
    have <- sites[key(sites) %in% key(sm4.sites)]
    al <- do.call(rbind, lapply(have, function(s) {
      h <- aru.habitat[key(aru.habitat$aru.name) == key(s), , drop = FALSE][1, , drop = FALSE]
      nm <- sm4.sites[match(key(s), key(sm4.sites))]
      nts <- as.Date(sm4.sum$date.monitoringnight[sm4.sum$aru.name == nm])
      lat <- suppressWarnings(as.numeric(col(h, "latitude"))); lon <- suppressWarnings(as.numeric(col(h, "longitude")))
      if (is.na(lat) || is.na(lon)) return(NULL)
      data.frame(aru.name = nm, longitude = lon, latitude = lat, sunregion = nm, sunregion.longitude = lon,
                 sunregion.latitude = lat, date.start = format(min(nts)), date.end = format(max(nts) + 1),
                 time.zone = time.zone, sunregion.type = "fixed.unique", schedule1 = "", schedule2 = "",
                 stringsAsFactors = FALSE)
    }))
    st <- NULL
    if (!is.null(al) && nrow(al) > 0) {
      al.dir <- file.path(img.dir, "arulist"); dir.create(al.dir, showWarnings = FALSE)
      utils::write.csv(al, file.path(al.dir, "appendix.arulist.csv"), row.names = FALSE)
      st <- run.quiet(batz.generate_suntimes.arulist(dir.load = al.dir, write.output = FALSE))
      st <- if (inherits(st, "error")) NULL else st$aru.suntimes
    }
    if (is.null(st)) {
      st <- data.frame(aru.name = character(0), date = character(0), date.monitoringnight = character(0),
                       sunregion = character(0), time.zone = character(0), sunregion.type = character(0),
                       schedule1 = character(0), schedule2 = character(0), sunset = character(0),
                       sunset.unix = numeric(0), sunrise = character(0), sunrise.unix = numeric(0),
                       sunrise.monitoringnight = character(0), sunrise.monitoringnight.unix = numeric(0))
    }
    for (s in sites) {
      nm <- sm4.sites[match(key(s), key(sm4.sites))]
      if (is.na(nm)) { site.values[[s]]$figure.sm4 <- "No SM4 log data for this site"; next }
      nts <- sort(unique(sm4.sum$date.monitoringnight[sm4.sum$aru.name == nm]))
      fl <- data.frame(plot.type = "heatmap_aru.time", plot.name = s, plot.set = nm, date.format = "%m/%d",
                       date.start = nts[1], date.end = nts[length(nts)], xaxe.interval = "6",
                       xaxe.title = "Monitoring Night", yaxe.title = "Time", stringsAsFactors = FALSE)
      d.out <- file.path(img.dir, paste0("sm4.", key(s))); dir.create(d.out, showWarnings = FALSE)
      res <- run.quiet(batz.plot.heatmap_aru.time(data = sm4.sum, fig.list = fl, suntimes = st, aes.plotopts = aes.sm4, project.name = "fig.sm4", dir.save = d.out))
      png.f <- list.files(d.out, pattern = "\\.png$", full.names = TRUE)
      ## the y axis runs from the even hour at or before (dusk - 30 min) to
      ## the even hour at or after (dawn + 30 min) - the survey schedule -
      ## widened if any recorded minutes fall outside it; re-saved smaller so
      ## the heatmap and the bullseye plot share a page
      if (!inherits(res, "error") && length(res$ggplots) > 0) {
        g5 <- tryCatch(sm4.yaxis(res$plots[[1]], res$ggplots[[1]]), error = function(e) NULL)
        if (!is.null(g5)) {
          f5 <- file.path(d.out, paste0("fig.sm4_", key(s), "_appendix.png"))
          ok5 <- tryCatch({ ggplot2::ggsave(f5, g5, width = 9.5, height = 5.2, units = "in", dpi = 200); TRUE },
                          error = function(e) FALSE)
          if (ok5) png.f <- f5
        }
      }
      if (inherits(res, "error") || length(png.f) == 0) {
        site.values[[s]]$figure.sm4 <- paste0("Figure not made: ", if (inherits(res, "error")) conditionMessage(res) else "no plot")
        cat("NOTE: ", s, " - SM4 heatmap not made\n", sep = "")
      } else {
        site.images[[s]]$figure.sm4 <- list(path = png.f[1], width = 6.5, max.height = sm4.max.height)
        site.values[[s]]$figure.sm4 <- ""
      }
    }
  } else {
    for (s in sites) site.values[[s]]$figure.sm4 <- if (is.null(sm4.data)) "No SM4 log data given (sm4.data in pltop.generate_appendix.aru)" else
      "No pltop.heatmap_aru.time settings found (aes.plotopts or built-in)"
  }

  ## --- 5. fill the template ----------------------------------------------------
  W <- c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  fill.text <- function(nodes, vals) {
    for (nd in nodes) {
      ts <- xml2::xml_find_all(nd, ".//w:t[contains(., '{{')]", ns = W)
      for (t in ts) {
        txt <- xml2::xml_text(t)
        for (k in names(vals)) txt <- gsub(paste0("{{", k, "}}"), vals[[k]], txt, fixed = TRUE)
        txt <- gsub("\\{\\{[^}]*\\}\\}", "", txt)
        xml2::xml_set_text(t, txt)
        xml2::xml_set_attr(t, "xml:space", "preserve")
      }
    }
  }
  fill.service <- function(nodes, rows) {
    for (nd in nodes) {
      tr <- xml2::xml_find_first(nd, ".//w:tr[.//w:t[contains(., '{{service.date}}')]]", ns = W)
      if (inherits(tr, "xml_missing")) next
      trs <- list(tr)
      if (nrow(rows) > 1) for (i in 2:nrow(rows)) {
        trs[[i]] <- xml2::xml_add_sibling(trs[[i - 1]], tr, .where = "after", .copy = TRUE)
      }
      for (i in seq_len(nrow(rows))) fill.text(list(trs[[i]]), as.list(rows[i, , drop = FALSE]))
    }
  }
  ## an image replaces the run holding its {{placeholder}}
  img.ns <- paste0('<w:p xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main" ',
                   'xmlns:wp="http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing" ',
                   'xmlns:a="http://schemas.openxmlformats.org/drawingml/2006/main" ',
                   'xmlns:pic="http://schemas.openxmlformats.org/drawingml/2006/picture" ',
                   'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships">')
  ## photo.labels: the view in the bottom right corner, on a white box, at the
  ## caption size as shown in the report (w = shown width, inches)
  photo.label.text <- list(photo.north = "North", photo.east = "East", photo.south = "South", photo.west = "West",
                           photo.detector_setup = "Setup", photo.microphone_view = "Microphone View")
  label.photo <- function(f, txt, w) {
    if (!has.magick || is.null(txt)) return(f)
    out <- tryCatch({
      im <- magick::image_read(f)
      info <- magick::image_info(im)
      px.in <- info$width / w                          # pixels per inch as shown
      cap <- text.styles$Caption
      size.px <- max(8, round(cap$size / 72 * px.in))
      pad <- max(2, round(size.px * 0.25))
      canvas <- magick::image_blank(size.px * (nchar(txt) + 4), round(size.px * 2.5), "white")
      lab <- magick::image_annotate(canvas, txt, size = size.px, color = "black", gravity = "west",
                                    location = paste0("+", pad, "+0"), font = cap$font,
                                    weight = if (isTRUE(cap$bold)) 700 else 400,
                                    style = if (isTRUE(cap$italic)) "italic" else "normal",
                                    decoration = if (isTRUE(cap$underline)) "underline" else NULL)
      lab <- magick::image_border(magick::image_trim(lab), "white", paste0(pad, "x", pad))
      im <- magick::image_composite(im, lab, gravity = "southeast", offset = "+0+0")   # very bottom right
      o <- sub("\\.jpg$", "_label.jpg", f)
      magick::image_write(im, o, format = "jpeg", quality = 90)
      rm(im, lab, canvas); invisible(gc(verbose = FALSE))
      o
    }, error = function(e) f)
    out
  }
  fill.images <- function(nodes, s) {
    for (k in names(site.images[[s]])) {
      im <- site.images[[s]][[k]]
      d <- img.dims(im$path)
      w <- im$width; h <- w * d[2] / d[1]
      is.photo <- k %in% img.keys[1:6]
      if (!is.null(im$max.height) && h > im$max.height) { h <- im$max.height; w <- h * d[1] / d[2] }
      src <- im$path
      if (is.photo && isTRUE(photo.labels)) src <- label.photo(src, photo.label.text[[k]], w)
      wml <- officer::to_wml(officer::external_img(src = src, width = w, height = h))
      run <- xml2::xml_find_first(xml2::read_xml(paste0(img.ns, wml, "</w:p>")), "//w:r", ns = W)
      if (is.photo) {                                  # thin black border round the photo
        sp <- xml2::xml_find_first(run, ".//*[local-name()='spPr']")
        if (!inherits(sp, "xml_missing")) {
          xml2::xml_remove(xml2::xml_find_all(sp, "./*[local-name()='ln']"))
          ln <- xml2::xml_add_child(sp, "a:ln", w = "28575")   # 2.25 pt
          sf <- xml2::xml_add_child(ln, "a:solidFill")
          xml2::xml_add_child(sf, "a:srgbClr", val = "000000")
        }
      }
      for (nd in nodes) {
        for (t in xml2::xml_find_all(nd, sprintf(".//w:t[contains(., '{{%s}}')]", k), ns = W)) {
          r <- xml2::xml_parent(t)
          xml2::xml_add_sibling(r, run, .where = "after", .copy = TRUE)
          xml2::xml_set_text(t, "")
          if (is.photo) {                              # no table borders round the photos
            tb <- xml2::xml_find_first(r, "ancestor::w:tbl[1]", ns = W)
            if (!inherits(tb, "xml_missing")) {
              tp <- xml2::xml_find_first(tb, "./w:tblPr", ns = W)
              xml2::xml_remove(xml2::xml_find_all(tp, "./w:tblBorders", ns = W))
              ## w:tblBorders goes before w:shd / w:tblLayout / w:tblCellMar / w:tblLook
              after <- xml2::xml_find_first(tp, "./w:shd | ./w:tblLayout | ./w:tblCellMar | ./w:tblLook | ./w:tblCaption", ns = W)
              bd <- if (inherits(after, "xml_missing")) xml2::xml_add_child(tp, "w:tblBorders") else
                xml2::xml_add_sibling(after, "w:tblBorders", .where = "before")
              for (side in c("top", "left", "bottom", "right", "insideH", "insideV"))
                xml2::xml_set_attrs(xml2::xml_add_child(bd, paste0("w:", side)),
                                    c("w:val" = "nil"))
              xml2::xml_remove(xml2::xml_find_all(tb, ".//w:tcBorders", ns = W))
            }
          }
          if (is.photo) {                              # centred in its cell
            p <- xml2::xml_find_first(r, "ancestor::w:p[1]", ns = W)
            ppr <- xml2::xml_find_first(p, "./w:pPr", ns = W)
            if (inherits(ppr, "xml_missing")) ppr <- xml2::xml_add_child(p, "w:pPr", .where = 0)
            xml2::xml_remove(xml2::xml_find_all(ppr, "./w:jc", ns = W))
            xml2::xml_set_attr(xml2::xml_add_child(ppr, "w:jc"), "w:val", "center")
            tc <- xml2::xml_find_first(r, "ancestor::w:tc[1]", ns = W)
            if (!inherits(tc, "xml_missing")) {
              tcpr <- xml2::xml_find_first(tc, "./w:tcPr", ns = W)
              if (inherits(tcpr, "xml_missing")) tcpr <- xml2::xml_add_child(tc, "w:tcPr", .where = 0)
              xml2::xml_remove(xml2::xml_find_all(tcpr, "./w:vAlign", ns = W))
              xml2::xml_set_attr(xml2::xml_add_child(tcpr, "w:vAlign"), "w:val", "center")
            }
          }
        }
      }
    }
  }
  ## one Habitat Assessment table per habitat record
  fill.habitat <- function(nodes, s) {
    rows <- habitat.rows[[s]]
    for (nd in nodes) {
      tb <- if (xml2::xml_name(nd) == "tbl" && length(xml2::xml_find_all(nd, ".//w:t[contains(., '{{hab.assessment.date}}')]", ns = W)) > 0) nd else NULL
      if (is.null(tb)) next
      tbs <- list(tb)
      if (length(rows) > 1) for (i in 2:length(rows)) {
        sp <- xml2::xml_add_sibling(tbs[[i - 1]], "w:p", .where = "after")
        tbs[[i]] <- xml2::xml_add_sibling(sp, tb, .where = "after", .copy = TRUE)
      }
      for (i in seq_along(rows)) fill.text(list(tbs[[i]]), rows[[i]])
    }
  }
  ## service.events: keep, drop, or replace the servicing table with a note
  node.text <- function(nd) paste(xml2::xml_text(xml2::xml_find_all(nd, ".//w:t", ns = W)), collapse = "")
  had.service <- function(s) {
    r <- service.rows[[s]]
    !(nrow(r) == 1 && identical(as.character(r$service.date), "None"))
  }
  drop.service <- function(s) service.events == "FALSE" || (service.events == "optional" && !had.service(s))
  service.section <- function(nodes, s) {
    if (service.events == "TRUE" || (service.events %in% c("optional", "note") && had.service(s))) return(invisible())
    for (nd in nodes) {
      ## the servicing table (when still there): header row "Date | Staff | Action | Notes"
      if (xml2::xml_name(nd) != "tbl" ||
          !grepl("^Date.*Staff.*Action", trimws(node.text(xml2::xml_find_first(nd, ".//w:tr", ns = W))))) next
      hdr <- xml2::xml_find_first(nd, "preceding-sibling::*[1][self::w:p]", ns = W)
      is.hdr <- !inherits(hdr, "xml_missing") && grepl("Servic", node.text(hdr))
      if (service.events == "note") {                  # table -> the note
        note <- xml2::xml_add_sibling(nd, "w:p", .where = "before")
        ppr <- xml2::xml_add_child(note, "w:pPr")
        xml2::xml_set_attr(xml2::xml_add_child(ppr, "w:pStyle"), "w:val", "BatzData")
        t <- xml2::xml_add_child(xml2::xml_add_child(note, "w:r"), "w:t")
        xml2::xml_set_text(t, "No servicing events occurred for this ARU within the study period")
        xml2::xml_remove(nd)
        next
      }
      ## left out (a template with no block markers): heading, table and the
      ## empty paragraph after it
      nxt <- xml2::xml_find_first(nd, "following-sibling::*[1][self::w:p]", ns = W)
      if (is.hdr) xml2::xml_remove(hdr)
      if (!inherits(nxt, "xml_missing") && !nzchar(trimws(node.text(nxt))) &&
          length(xml2::xml_find_all(nxt, ".//w:drawing", ns = W)) == 0) xml2::xml_remove(nxt)
      xml2::xml_remove(nd)
    }
    ## left out: the Servicing Dates row of Project Information goes too
    if (drop.service(s)) for (nd in nodes) for (tr in xml2::xml_find_all(nd, ".//w:tr", ns = W))
      if (grepl("^\\s*Servicing Dates?", node.text(tr))) xml2::xml_remove(tr)
    invisible()
  }
  fill.site <- function(nodes, s) {
    fill.habitat(nodes, s)
    fill.images(nodes, s)
    fill.service(nodes, service.rows[[s]])
    fill.text(nodes, site.values[[s]])
    service.section(nodes, s)
  }
  ## text settings: written into the template's Batz styles and Caption
  styles.warned <- FALSE
  apply.text.styles <- function(doc) {
    f <- file.path(doc$package_dir, "word", "styles.xml")
    if (!file.exists(f)) return(invisible(doc))
    sx <- xml2::read_xml(f)
    found <- 0
    for (sid in names(text.styles)) {
      st <- xml2::xml_find_first(sx, sprintf("//w:style[@w:styleId='%s']", sid), ns = W)
      if (inherits(st, "xml_missing")) next
      if (sid != "Caption") found <- found + 1
      v <- text.styles[[sid]]
      xml2::xml_remove(xml2::xml_find_all(st, "./w:rPr", ns = W))
      rpr <- xml2::xml_add_child(st, "w:rPr")
      fn <- xml2::xml_add_child(rpr, "w:rFonts")
      for (a in c("w:ascii", "w:hAnsi", "w:cs", "w:eastAsia")) xml2::xml_set_attr(fn, a, v$font)
      if (isTRUE(v$bold)) { xml2::xml_add_child(rpr, "w:b"); xml2::xml_add_child(rpr, "w:bCs") }
      else { xml2::xml_set_attr(xml2::xml_add_child(rpr, "w:b"), "w:val", "0"); xml2::xml_set_attr(xml2::xml_add_child(rpr, "w:bCs"), "w:val", "0") }
      if (isTRUE(v$italic)) { xml2::xml_add_child(rpr, "w:i"); xml2::xml_add_child(rpr, "w:iCs") }
      else { xml2::xml_set_attr(xml2::xml_add_child(rpr, "w:i"), "w:val", "0"); xml2::xml_set_attr(xml2::xml_add_child(rpr, "w:iCs"), "w:val", "0") }
      xml2::xml_set_attr(xml2::xml_add_child(rpr, "w:color"), "w:val", "000000")
      if (isTRUE(v$underline)) xml2::xml_set_attr(xml2::xml_add_child(rpr, "w:u"), "w:val", "single")
      xml2::xml_set_attr(xml2::xml_add_child(rpr, "w:sz"), "w:val", as.character(round(v$size * 2)))
      xml2::xml_set_attr(xml2::xml_add_child(rpr, "w:szCs"), "w:val", as.character(round(v$size * 2)))
    }
    if (found == 0 && !styles.warned) {
      cat("NOTE: batz.generate_appendix.aru - the template has no Batz Heading / Batz Label / Batz Data styles: text.* settings only change the captions.\n")
      styles.warned <<- TRUE
    }
    xml2::write_xml(sx, f)
    invisible(doc)
  }
  ## figure numbers in order through the file: SEQ Figure fields (Word
  ## captions) and plain-text "Figure n:" captions
  number.figures <- function(doc) {
    body.xml <- officer::docx_body_xml(doc)
    n <- 0L
    for (it in xml2::xml_find_all(body.xml, "//w:instrText[contains(., 'SEQ Figure')]", ns = W)) {
      n <- n + 1L
      r <- xml2::xml_parent(it)
      res <- xml2::xml_find_first(r, "following::w:r[w:t][1]/w:t", ns = W)
      if (!inherits(res, "xml_missing")) xml2::xml_set_text(res, as.character(n))
    }
    if (n == 0L) {
      for (t in xml2::xml_find_all(body.xml, "//w:t[starts-with(normalize-space(.), 'Figure ')]", ns = W)) {
        tx <- xml2::xml_text(t)
        m <- regmatches(tx, regexec("^(\\s*Figure )([0-9]+)(.*)$", tx))[[1]]
        if (length(m) == 4) { n <- n + 1L; xml2::xml_set_text(t, paste0(m[2], n, m[4])) }
      }
    }
    invisible(doc)
  }
  body.parts <- function(doc) {
    body <- xml2::xml_find_first(officer::docx_body_xml(doc), "/w:document/w:body", ns = W)
    kids <- xml2::xml_children(body)
    list(body = body, sect = kids[xml2::xml_name(kids) == "sectPr"][[1]],
         content = kids[xml2::xml_name(kids) != "sectPr"])
  }

  ## --- template blocks, put together in the layout order ------------------------
  ## the template is cut at its {{block:<name>}} marker paragraphs; a
  ## template without markers is one block used whole (layout ignored)
  block.split <- function(content) {
    nm <- vapply(content, function(nd) {
      if (xml2::xml_name(nd) != "p") return(NA_character_)
      m <- regmatches(node.text(nd), regexec("^\\s*\\{\\{block:([^}]+)\\}\\}\\s*$", node.text(nd)))[[1]]
      if (length(m) == 2) trimws(m[2]) else NA_character_
    }, character(1))
    if (all(is.na(nm))) return(list(.all = content))
    if (is.na(nm[1])) nm[1] <- "header"               # anything before the first marker goes with the header
    grp <- cumsum(!is.na(nm))
    blocks <- list()
    for (g in unique(grp)) {
      i <- which(grp == g)
      b <- nm[i[1]]
      body.i <- if (grepl("^\\s*\\{\\{block:", node.text(content[[i[1]]]))) i[-1] else i
      blocks[[b]] <- content[body.i]
    }
    blocks
  }
  pristine.blocks <- block.split(body.parts(officer::read_docx(template))$content)
  if (identical(names(pristine.blocks), ".all")) {
    cat("NOTE: ", FN, " - the template has no {{block:...}} markers: it is used whole and `layout` is ignored.\n", sep = "")
  } else {
    gone <- setdiff(c("header", unique(lay[lay != "break"])), names(pristine.blocks))
    if (length(gone)) cat("NOTE: ", FN, " - not in the template, left out: ", paste(gone, collapse = ", "), "\n", sep = "")
  }
  site.layout <- function(s) {
    if (identical(names(pristine.blocks), ".all")) return(".all")
    l <- lay
    if (drop.service(s)) l <- l[l != "servicing.events"]
    ## the "ARU Photos" heading goes before the first photo block
    ip <- which(grepl("^photo\\.", l))[1]
    if (!is.na(ip) && "photo.heading" %in% names(pristine.blocks)) l <- append(l, "photo.heading", ip - 1)
    ## no break at the start or end, none next to another
    l <- l[!(l == "break" & c(TRUE, utils::head(l, -1) == "break"))]
    while (length(l) && utils::tail(l, 1) == "break") l <- utils::head(l, -1)
    c("header", l)
  }
  page.break.before <- function(nd) {
    if (xml2::xml_name(nd) == "p") {
      ppr <- xml2::xml_find_first(nd, "./w:pPr", ns = W)
      if (inherits(ppr, "xml_missing")) ppr <- xml2::xml_add_child(nd, "w:pPr", .where = 0)
      if (!inherits(xml2::xml_find_first(ppr, "./w:pageBreakBefore", ns = W), "xml_missing")) return(invisible())
      ## w:pageBreakBefore goes after w:pStyle / w:keepNext / w:keepLines
      prev <- xml2::xml_find_all(ppr, "./w:pStyle | ./w:keepNext | ./w:keepLines", ns = W)
      if (length(prev)) xml2::xml_add_sibling(prev[[length(prev)]], "w:pageBreakBefore", .where = "after")
      else xml2::xml_add_child(ppr, "w:pageBreakBefore", .where = 0)
    } else {                                           # a table: a page-break paragraph before it
      p <- xml2::xml_add_sibling(nd, "w:p", .where = "before")
      br <- xml2::xml_add_child(xml2::xml_add_child(p, "w:r"), "w:br")
      xml2::xml_set_attr(br, "w:type", "page")
    }
    invisible()
  }
  ## copies of the blocks of one site, before `sect`; returns the nodes added
  add.blocks <- function(sect, l) {
    added <- list(); pending.break <- FALSE
    for (b in l) {
      if (b == "break") { pending.break <- TRUE; next }
      nodes <- pristine.blocks[[b]]
      if (is.null(nodes) || !length(nodes)) next
      prev <- xml2::xml_find_first(sect, "preceding-sibling::*[1]")
      for (j in seq_along(nodes)) {
        nd <- xml2::xml_add_sibling(sect, nodes[[j]], .where = "before", .copy = TRUE)
        if (j == 1) {
          if (pending.break) {
            page.break.before(nd)
          } else if (xml2::xml_name(nd) == "tbl" && !inherits(prev, "xml_missing") && xml2::xml_name(prev) == "tbl") {
            xml2::xml_add_sibling(nd, "w:p", .where = "before")   # two tables would join into one
          }
          pending.break <- FALSE
        }
        added[[length(added) + 1]] <- nd
      }
    }
    ## the body should not end on a table
    last <- xml2::xml_find_first(sect, "preceding-sibling::*[1]")
    if (!inherits(last, "xml_missing") && xml2::xml_name(last) == "tbl") xml2::xml_add_sibling(sect, "w:p", .where = "before")
    added
  }
  ## footnote text from pltop (the same for every site)
  fill.footnotes <- function(doc) {
    fx <- doc$footnotes$get()
    if (!is.null(fx)) fill.text(list(fx), footnote.text)
    invisible(doc)
  }

  safe <- function(x) gsub("^\\.+|\\.+$", "", gsub("[^A-Za-z0-9.-]+", ".", x))
  stamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
  files <- character(0)

  to.pdf <- function(docx.path) {
    pdf.path <- sub("\\.docx$", ".pdf", docx.path)
    if (requireNamespace("doconv", quietly = TRUE)) {
      ok <- tryCatch({ doconv::to_pdf(docx.path, output = pdf.path); TRUE }, error = function(e) FALSE)
      if (ok && file.exists(pdf.path)) return(pdf.path)
    }
    soffice <- Sys.which(c("soffice", "libreoffice"))
    soffice <- soffice[nzchar(soffice)]
    if (length(soffice) == 0) {
      win <- c("C:/Program Files/LibreOffice/program/soffice.exe",
               "C:/Program Files (x86)/LibreOffice/program/soffice.exe")
      soffice <- win[file.exists(win)]
    }
    if (length(soffice) > 0) {
      ## LibreOffice adds the symbol to a footnote itself, so its copy has the
      ## footnotes' own symbol text removed (otherwise it shows twice). Word
      ## (doconv, above) needs the text, so the .docx itself keeps it.
      lo.dir <- tempfile("aru.appendix.pdf"); dir.create(lo.dir)
      lo.docx <- file.path(lo.dir, basename(docx.path))
      d2 <- officer::read_docx(docx.path)
      fx <- d2$footnotes$get()
      xml2::xml_remove(xml2::xml_find_all(
        fx, "//w:footnote//w:r[w:rPr/w:rStyle[@w:val='FootnoteReference']][w:t]", ns = W))
      print(d2, target = lo.docx)
      args <- c("--headless", "--convert-to", "pdf", "--outdir", shQuote(lo.dir), shQuote(lo.docx))
      ## on Linux/macOS R's own LD_LIBRARY_PATH can stop LibreOffice starting
      if (.Platform$OS.type == "unix") {
        system2("env", c("-u", "LD_LIBRARY_PATH", shQuote(unname(soffice[1])), args), stdout = FALSE, stderr = FALSE)
      } else {
        system2(unname(soffice[1]), args, stdout = FALSE, stderr = FALSE)
      }
      lo.pdf <- sub("\\.docx$", ".pdf", lo.docx)
      if (file.exists(lo.pdf)) { file.copy(lo.pdf, pdf.path, overwrite = TRUE); unlink(lo.dir, recursive = TRUE) }
      if (file.exists(pdf.path)) return(pdf.path)
    }
    warning("PDF not written for ", basename(docx.path),
            " - install the 'doconv' package (uses Word) or LibreOffice.", call. = FALSE)
    NA_character_
  }
  ## footnotes are marked with symbols instead of numbers, and footnotes with
  ## the same text share the same symbol. Symbols are given in order of first
  ## use: * dagger double-dagger section pilcrow double-bar, then doubled
  ## (** ...).
  fn.symbols <- c("*", "\u2020", "\u2021", "\u00a7", "\u00b6", "\u2016")
  symbolize.footnotes <- function(doc) {
    body.xml <- officer::docx_body_xml(doc)
    fn.xml <- doc$footnotes$get()
    refs <- xml2::xml_find_all(body.xml, "//w:footnoteReference", ns = W)
    ## drop footnotes nothing refers to (e.g. a table not in layout) -
    ## LibreOffice pairs notes by order and would shift every later note by one
    used <- xml2::xml_attr(refs, "id")
    for (f in xml2::xml_find_all(fn.xml, "//w:footnote", ns = W)) {
      id <- suppressWarnings(as.integer(xml2::xml_attr(f, "id")))
      if (!is.na(id) && id > 0 && !(as.character(id) %in% used)) xml2::xml_remove(f)
    }
    ## no footnote text is bold
    xml2::xml_remove(xml2::xml_find_all(fn.xml, "//w:footnote//w:rPr/w:b | //w:footnote//w:rPr/w:bCs", ns = W))
    if (length(refs) == 0) return(invisible(doc))
    fn.text <- function(id) {
      f <- xml2::xml_find_first(fn.xml, sprintf("//w:footnote[@w:id='%s']", id), ns = W)
      if (inherits(f, "xml_missing")) NA_character_ else trimws(xml2::xml_text(f))
    }
    texts <- vapply(xml2::xml_attr(refs, "id"), fn.text, character(1))
    uniq <- unique(texts[!is.na(texts)])
    sym.of <- function(i) strrep(fn.symbols[(i - 1) %% length(fn.symbols) + 1], (i - 1) %/% length(fn.symbols) + 1)
    syms <- vapply(seq_along(uniq), sym.of, character(1))
    for (i in seq_along(refs)) {
      if (is.na(texts[i])) next
      sym <- syms[match(texts[i], uniq)]
      ref <- refs[[i]]
      xml2::xml_set_attr(ref, "w:customMarkFollows", "1")
      t <- xml2::xml_add_sibling(ref, "w:t", .where = "after")
      xml2::xml_set_text(t, sym)
      ## the mark inside the footnote itself
      f <- xml2::xml_find_first(fn.xml, sprintf("//w:footnote[@w:id='%s']", xml2::xml_attr(ref, "id")), ns = W)
      for (fr in xml2::xml_find_all(f, ".//w:footnoteRef", ns = W)) {
        ft <- xml2::xml_add_sibling(fr, "w:t", .where = "after")
        xml2::xml_set_text(ft, sym)
        xml2::xml_remove(fr)
      }
    }
    invisible(doc)
  }
  write.out <- function(doc, base) {
    fill.footnotes(doc)
    symbolize.footnotes(doc)
    number.figures(doc)
    apply.text.styles(doc)
    if (!sv$save) {                                     # save.auto FALSE / "print" / "generate <n>"
      sv$out(doc, file.path(dir.save, paste0(base, if (isTRUE(word)) ".docx" else ".pdf")))
      return(character(0))
    }
    docx.path <- file.path(if (isTRUE(word)) dir.save else tempdir(), paste0(base, ".docx"))
    print(doc, target = docx.path)
    out <- character(0)
    if (isTRUE(word)) out <- c(out, docx.path)
    if (isTRUE(pdf)) {
      p <- to.pdf(docx.path)
      if (!is.na(p)) {
        if (!isTRUE(word)) { file.copy(p, file.path(dir.save, basename(p)), overwrite = TRUE); p <- file.path(dir.save, basename(p)) }
        out <- c(out, p)
      }
      if (!isTRUE(word)) unlink(docx.path)
    }
    for (f in out) cat("Saved:", basename(f), "\n")
    out
  }

  if (isTRUE(separate)) {
    for (s in sites) {
      doc <- officer::read_docx(template)
      bp <- body.parts(doc)
      xml2::xml_remove(bp$content)
      fill.site(add.blocks(bp$sect, site.layout(s)), s)
      files <- c(files, write.out(doc, paste0(safe(proj.label.file), "_", safe(s), "_", stamp)))
    }
  }

  if (isTRUE(collate)) {
    doc <- officer::read_docx(template)
    bp <- body.parts(doc)
    fn.xml <- doc$footnotes$get()
    xml2::xml_remove(bp$content)
    next.fn <- function() {
      ids <- suppressWarnings(as.integer(xml2::xml_attr(xml2::xml_find_all(fn.xml, "//w:footnote", ns = W), "id")))
      max(c(0L, ids), na.rm = TRUE) + 1L
    }
    for (i in seq_along(sites)) {
      if (i > 1) {
        ## the page break goes at the end of the previous site's last
        ## paragraph - a separate break paragraph could spill onto a page of
        ## its own when a figure fills the page (a blank page)
        p <- xml2::xml_find_first(bp$sect, "preceding-sibling::w:p[1]", ns = W)
        if (inherits(p, "xml_missing")) p <- xml2::xml_add_sibling(bp$sect, "w:p", .where = "before")
        r <- xml2::xml_add_child(p, "w:r")
        br <- xml2::xml_add_child(r, "w:br")
        xml2::xml_set_attr(br, "w:type", "page")
      }
      added <- add.blocks(bp$sect, site.layout(sites[i]))
      if (i > 1) {
        ## each copy gets its own footnotes and drawing ids, so Word sees unique ids
        for (nd in added) {
          for (ref.node in xml2::xml_find_all(nd, ".//w:footnoteReference", ns = W)) {
            old <- xml2::xml_attr(ref.node, "id")
            src <- xml2::xml_find_first(fn.xml, sprintf("//w:footnote[@w:id='%s']", old), ns = W)
            if (inherits(src, "xml_missing")) next
            new.id <- next.fn()
            cp <- xml2::xml_add_sibling(xml2::xml_find_all(fn.xml, "//w:footnote", ns = W)[[length(xml2::xml_find_all(fn.xml, "//w:footnote", ns = W))]],
                                        src, .where = "after", .copy = TRUE)
            xml2::xml_set_attr(cp, "w:id", as.character(new.id))
            xml2::xml_set_attr(ref.node, "w:id", as.character(new.id))
          }
          for (dp in xml2::xml_find_all(nd, ".//*[local-name()='docPr']")) {
            xml2::xml_set_attr(dp, "id", as.character(1000L * i + as.integer(xml2::xml_attr(dp, "id"))))
          }
        }
      }
      fill.site(added, sites[i])
      ## figure numbers run on through the collated file (number.figures(),
      ## when the file is written)
    }
    files <- c(files, write.out(doc, paste0(safe(proj.label.file), "_Siteappendixall_", stamp)))
  }

  site.table <- do.call(rbind, lapply(names(site.values), function(s)
    as.data.frame(site.values[[s]], stringsAsFactors = FALSE, check.names = FALSE)))
  habitat.table <- do.call(rbind, lapply(names(habitat.rows), function(s) do.call(rbind, lapply(habitat.rows[[s]], function(h)
    data.frame(aru.name = s, as.data.frame(h, stringsAsFactors = FALSE, check.names = FALSE),
               stringsAsFactors = FALSE, check.names = FALSE)))))
  invisible(list(sites = site.table, habitat = habitat.table, files = files, serial.check = serial.check,
                 aru.habitat = aru.habitat, aru.quad = aru.quad, aru.service = aru.service, layout = lay))
  })
}
