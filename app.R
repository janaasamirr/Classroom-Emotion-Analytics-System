# ================================================================
#  Classroom Emotion Analytics System
#  ▸ Doctor login with subject assignments
#  ▸ Live camera stream read from disk (base64 JPEG) — NO localhost
#  ▸ Week navigation — view/edit any past week
#  ▸ Student database from StudentPicsDataset.csv
# ================================================================

library(shiny)
library(shinydashboard)
library(shinydashboardPlus)
library(dplyr)
library(ggplot2)
library(lubridate)
library(DT)
library(scales)
library(readr)
library(tidyr)
library(ggrepel)
library(jsonlite)
library(base64enc)

# ================================================================
#  PATHS
# ================================================================
BASE_DIR       <- "C:/Users/janas/Desktop/Emotion_Project"
PYTHON_BIN     <- file.path(BASE_DIR, "emotion_env/Scripts/python.exe")
BACKEND_SCRIPT <- file.path(BASE_DIR, "backend.py")
CSV_FILE       <- file.path(BASE_DIR, "data/emotion_log.csv")
STUDENTS_CSV   <- file.path(BASE_DIR, "data/StudentPicsDataset.csv")
STUDENT_PHOTO_CACHE <- file.path(BASE_DIR, "data/StudentPicsDataset_cache")
DOCTORS_JSON   <- file.path(BASE_DIR, "doctors.json")
EDITS_FILE     <- file.path(BASE_DIR, "data/manual_edits.csv")
ATTENDANCE_FILE <- file.path(BASE_DIR, "data/manual_attendance_saved.csv")

FRAME_PATH     <- file.path(BASE_DIR, "data/current_frame.jpg")
STATUS_PATH    <- file.path(BASE_DIR, "data/status.txt")
STOP_SIGNAL    <- file.path(BASE_DIR, "data/stop_signal.txt")
ALIVE_PATH     <- file.path(BASE_DIR, "data/backend_alive.txt")

ATTENDANCE_MIN_MINUTES <- 5

if (dir.exists(STUDENT_PHOTO_CACHE)) {
  addResourcePath("student_photos", STUDENT_PHOTO_CACHE)
}

PHOTO_PLACEHOLDER_SRC <- paste0(
  "data:image/svg+xml;base64,",
  base64enc::base64encode(charToRaw(
    '<svg xmlns="http://www.w3.org/2000/svg" width="320" height="240" viewBox="0 0 320 240"><rect width="320" height="240" fill="#f1f5f9"/><circle cx="160" cy="92" r="38" fill="#cbd5e1"/><path d="M92 205c12-45 44-68 68-68s56 23 68 68" fill="#cbd5e1"/><text x="160" y="225" text-anchor="middle" font-family="Arial" font-size="14" fill="#64748b">No photo</text></svg>'
  ))
)

# ================================================================
#  ENGAGEMENT WEIGHTS
# ================================================================
WEIGHTS <- c(
  happy=1.0, neutral=0.6, surprise=0.5, surprised=0.5,
  sad=0.2, fear=0.1, fearful=0.1, angry=0.1,
  disgust=0.1, disgusted=0.1
)
EMOTION_COLOURS <- c(
  happy="#22c55e", neutral="#94a3b8", sad="#ef4444",
  angry="#dc2626", surprise="#f59e0b", surprised="#f59e0b",
  fear="#a855f7", fearful="#a855f7",
  disgust="#06b6d4", disgusted="#06b6d4"
)
ALL_EMOTIONS <- c("happy","neutral","sad","angry","surprise","fear","disgust")
WEEK_NUMBERS <- 1:16

subject_week_choices <- function(subject) {
  if (is.null(subject) || !nzchar(subject) || subject == "All") character(0)
  else paste0(subject, "_W", WEEK_NUMBERS)
}

all_subject_week_choices <- function(subjects) {
  subjects <- as.character(subjects)
  subjects <- subjects[!is.na(subjects) & nzchar(subjects)]
  unlist(lapply(subjects, subject_week_choices), use.names=FALSE)
}

doctor_subject_choices <- function(di) {
  if (is.null(di)) character(0) else sort(unique(as.character(di$subjects)))
}

tier_label <- function(score) {
  dplyr::case_when(score>=0.65~"High", score>=0.40~"Medium", TRUE~"Low")
}

# ================================================================
#  LOAD DOCTORS
# ================================================================
load_doctors <- function() {
  if (!file.exists(DOCTORS_JSON)) return(list())
  fromJSON(DOCTORS_JSON)$doctors
}

auth_doctor <- function(username, password) {
  docs <- load_doctors()
  for (d in seq_len(nrow(docs))) {
    if (docs$username[d] == username && docs$password[d] == password)
      return(list(ok=TRUE, name=docs$name[d],
                  subjects=as.character(docs$subjects[[d]])))
  }
  list(ok=FALSE)
}

# ================================================================
#  LOAD STUDENTS
# ================================================================
load_students <- function() {
  if (!file.exists(STUDENTS_CSV)) return(NULL)
  df <- tryCatch(
    read_csv(STUDENTS_CSV, show_col_types=FALSE,
             locale=locale(encoding="UTF-8")),
    error=function(e) NULL)
  if (is.null(df)) return(NULL)
  raw_names <- names(df)
  clean_names <- tolower(gsub("[ .]+", "_", trimws(raw_names)))
  names(df) <- clean_names
  student_name_col <- if ("student_name_english" %in% clean_names) {
    "student_name_english"
  } else if ("student_name" %in% clean_names) {
    "student_name"
  } else {
    clean_names[2]
  }
  photo_col <- if ("photo_link" %in% clean_names) {
    "photo_link"
  } else {
    clean_names[min(length(clean_names), 3)]
  }
  df <- df %>% transmute(
    student_id = trimws(as.character(.data[[clean_names[1]]])),
    student_name = trimws(as.character(.data[[student_name_col]])),
    photo_link = trimws(as.character(.data[[photo_col]]))
  ) %>%
    filter(
      !is.na(student_id), nzchar(student_id), tolower(student_id)!="na",
      !is.na(student_name), nzchar(student_name), tolower(student_name)!="na"
    )
  df$photo_src <- vapply(df$student_id, function(sid) {
    local_matches <- Sys.glob(file.path(STUDENT_PHOTO_CACHE, paste0(sid, ".*")))
    if (length(local_matches) > 0) {
      paste0("student_photos/", basename(local_matches[1]))
    } else {
      ""
    }
  }, character(1))
  missing_photo <- !nzchar(df$photo_src) | is.na(df$photo_src)
  df$photo_src[missing_photo] <- PHOTO_PLACEHOLDER_SRC
  df
}

# ================================================================
#  LOAD EMOTION DATA
# ================================================================
load_data <- function() {
  if (!file.exists(CSV_FILE)) return(NULL)
  df <- tryCatch(
    read_csv(CSV_FILE, show_col_types=FALSE, col_types=cols(.default="c")),
    error=function(e) NULL)
  if (is.null(df)||nrow(df)==0) return(NULL)
  names(df) <- tolower(names(df))
  required  <- c("student_id","time","emotion","confidence","lecture_id")
  if (!all(required %in% names(df))) return(NULL)
  
  df %>%
    filter(
      !is.na(student_id), nzchar(trimws(student_id)),
      !tolower(trimws(student_id)) %in% c("unknown", "na"),
      !grepl("^s[0-9]+$", trimws(student_id), ignore.case=TRUE)
    ) %>%
    distinct(student_id, time, emotion, confidence, lecture_id, .keep_all=TRUE) %>%
    mutate(
      emotion    = tolower(trimws(emotion)),
      confidence = suppressWarnings(as.numeric(confidence)),
      score      = coalesce(WEIGHTS[emotion], 0.3),
      datetime   = suppressWarnings(dplyr::coalesce(
        as.POSIXct(time, format="%Y-%m-%d %H:%M:%S", tz="UTC"),
        as.POSIXct(paste(Sys.Date(),time), format="%Y-%m-%d %H:%M:%S", tz="UTC")
      )),
      date    = as.Date(datetime),
      subject = sub("([A-Za-z]+)[_\\-]?.*","\\1", lecture_id),
      week    = as.integer(gsub(".*[Ww](\\d+).*","\\1", lecture_id)),
      tier    = tier_label(score)
    ) %>% filter(!is.na(datetime))
}

# ================================================================
#  LOAD MANUAL EDITS
# ================================================================
load_edits <- function() {
  if (!file.exists(EDITS_FILE)) return(NULL)
  tryCatch(read_csv(EDITS_FILE, show_col_types=FALSE), error=function(e) NULL)
}

save_edit <- function(student_id, lecture_id, field, old_val, new_val, doctor) {
  dir.create(dirname(EDITS_FILE), showWarnings=FALSE, recursive=TRUE)
  row <- data.frame(
    timestamp  = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    doctor     = doctor,
    student_id = student_id,
    lecture_id = lecture_id,
    field      = field,
    old_value  = old_val,
    new_value  = new_val
  )
  write_csv(row, EDITS_FILE, append=file.exists(EDITS_FILE))
}

load_manual_attendance <- function(subject, lecture_id, students_df) {
  if (is.null(students_df)||nrow(students_df)==0)
    return(setNames(logical(0), character(0)))
  state <- setNames(rep(FALSE, nrow(students_df)), students_df$student_id)
  if (!file.exists(ATTENDANCE_FILE)) return(state)
  saved <- tryCatch(
    read_csv(ATTENDANCE_FILE, show_col_types=FALSE, col_types=cols(.default="c")),
    error=function(e) NULL
  )
  if (is.null(saved)||nrow(saved)==0) return(state)
  required <- c("subject","lecture_id","student_id","status")
  if (!all(required %in% names(saved))) return(state)
  rows <- saved %>%
    filter(subject==!!subject, lecture_id==!!lecture_id, student_id %in% names(state))
  if (nrow(rows)==0) return(state)
  present_ids <- rows$student_id[tolower(rows$status)=="present"]
  state[present_ids] <- TRUE
  state
}

save_manual_attendance <- function(subject, lecture_id, state, students_df, doctor) {
  dir.create(dirname(ATTENDANCE_FILE), showWarnings=FALSE, recursive=TRUE)
  existing <- if (file.exists(ATTENDANCE_FILE)) {
    tryCatch(
      read_csv(ATTENDANCE_FILE, show_col_types=FALSE, col_types=cols(.default="c")),
      error=function(e) NULL
    )
  } else NULL
  required <- c("saved_at","doctor","subject","lecture_id","student_id","student_name","status")
  if (is.null(existing)||!all(required %in% names(existing))) {
    existing <- data.frame(
      saved_at=character(), doctor=character(), subject=character(),
      lecture_id=character(), student_id=character(), student_name=character(),
      status=character(), stringsAsFactors=FALSE
    )
  }
  existing <- existing %>%
    filter(!(subject==!!subject & lecture_id==!!lecture_id))
  snapshot <- students_df %>%
    transmute(
      saved_at=format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      doctor=doctor,
      subject=subject,
      lecture_id=lecture_id,
      student_id=student_id,
      student_name=student_name,
      status=ifelse(vapply(student_id, function(sid) isTRUE(unname(state[sid])), logical(1)),
                    "Present", "Absent")
    )
  write_csv(bind_rows(existing, snapshot), ATTENDANCE_FILE, na="")
  nrow(snapshot)
}

# ================================================================
#  FILE-BASED BACKEND CONTROL
# ================================================================

# Backend is alive if the alive file was written within the last 10 seconds.
# backend.py writes it every ~1 second (every 30 frames at 30fps).
is_backend_alive <- function() {
  if (!file.exists(ALIVE_PATH)) return(FALSE)
  age_secs <- as.numeric(difftime(Sys.time(),
                                  file.info(ALIVE_PATH)$mtime,
                                  units="secs"))
  age_secs < 10   # must have been written within last 10 seconds
}

launch_backend <- function(lecture_name) {
  lecture_safe <- gsub('"', '', lecture_name)
  log_file <- file.path(BASE_DIR, "data/python_log.txt")
  cmd <- paste(
    "cmd /c",
    paste("cd /d", shQuote(BASE_DIR, type="cmd")),
    "&&",
    shQuote(PYTHON_BIN, type="cmd"),
    shQuote(BACKEND_SCRIPT, type="cmd"),
    "--lecture",
    shQuote(lecture_safe, type="cmd"),
    ">",
    shQuote(log_file, type="cmd"),
    "2>&1"
  )
  cmd_vbs <- gsub('"', '""', cmd, fixed=TRUE)
  vbs <- paste0(
    'Set sh = CreateObject("WScript.Shell")\n',
    'sh.Run "', cmd_vbs, '", 0, False\n'
  )
  vbs_path <- file.path(tempdir(), "launch_backend.vbs")
  writeLines(vbs, vbs_path)
  system(paste("cscript //nologo", shQuote(vbs_path)), wait=FALSE)
}

stop_backend <- function() {
  dir.create(dirname(STOP_SIGNAL), showWarnings=FALSE, recursive=TRUE)
  writeLines("stop", STOP_SIGNAL)
  Sys.sleep(1.5)
  system("taskkill /F /IM pythonw.exe 2>nul",
         ignore.stdout=TRUE, ignore.stderr=TRUE)
  for (f in c(FRAME_PATH, STATUS_PATH, STOP_SIGNAL, ALIVE_PATH))
    tryCatch(file.remove(f), error=function(e) NULL)
}

read_backend_status <- function() {
  if (!file.exists(STATUS_PATH)) return(NULL)
  lines <- tryCatch(readLines(STATUS_PATH, warn=FALSE), error=function(e) NULL)
  if (is.null(lines)||length(lines)==0) return(NULL)
  st <- list(alive=TRUE, faces=0, lecture="", frame=0, emotions=list())
  for (ln in lines) {
    if (startsWith(ln,"faces="))   st$faces   <- as.integer(sub("faces=","",ln))
    if (startsWith(ln,"lecture=")) st$lecture  <- sub("lecture=","",ln)
    if (startsWith(ln,"frame="))   st$frame    <- as.integer(sub("frame=","",ln))
    if (startsWith(ln,"emo:")) {
      parts <- strsplit(sub("emo:","",ln),"=")[[1]]
      if (length(parts)==2) st$emotions[[parts[1]]] <- parts[2]
    }
  }
  st
}

read_frame_as_base64 <- function() {
  if (!file.exists(FRAME_PATH)) return(NULL)
  tryCatch({
    raw_bytes <- readBin(FRAME_PATH, "raw", n=file.info(FRAME_PATH)$size)
    b64       <- base64encode(raw_bytes)
    paste0("data:image/jpeg;base64,", b64)
  }, error=function(e) NULL)
}

# ================================================================
#  REPORT GENERATOR
# ================================================================
generate_report <- function(df, students, lecture_id, doctor_name) {
  if (is.null(df)||nrow(df)==0) return("No data available.")
  d <- if (lecture_id=="All") df else df %>% filter(lecture_id==!!lecture_id)
  if (nrow(d)==0) return(paste0("No data for: ", lecture_id))
  
  avg_eng     <- mean(d$score, na.rm=TRUE)
  top_emotion <- names(sort(table(d$emotion), decreasing=TRUE))[1]
  
  stud_summary <- d %>% group_by(student_id) %>%
    summarise(eng=round(mean(score,na.rm=TRUE)*100,1),
              tier=tier_label(mean(score,na.rm=TRUE)),
              top=names(sort(table(emotion),decreasing=TRUE))[1],
              .groups="drop")
  
  if (!is.null(students)) {
    stud_summary <- stud_summary %>%
      left_join(students %>% select(student_id,student_name), by="student_id") %>%
      mutate(display=ifelse(!is.na(student_name),
                            paste0(student_id," (",student_name,")"),
                            student_id))
  } else {
    stud_summary$display <- stud_summary$student_id
  }
  
  paste0(
    "====================================================\n",
    "  CLASSROOM EMOTION ANALYSIS REPORT\n",
    "  Generated by : ", doctor_name, "\n",
    "  Date         : ", format(Sys.time(),"%Y-%m-%d %H:%M"), "\n",
    "  Lecture      : ", lecture_id, "\n",
    "====================================================\n\n",
    "OVERVIEW\n",
    "  Students      : ", length(unique(d$student_id)), "\n",
    "  Records       : ", nrow(d), "\n",
    "  Avg Engagement: ", round(avg_eng*100,1), "%\n",
    "  Top Emotion   : ", tools::toTitleCase(top_emotion), "\n\n",
    "ENGAGEMENT TIERS\n",
    paste(stud_summary %>% count(tier) %>%
            mutate(l=paste0("  ",tier,": ",n," student(s)")) %>% pull(l),
          collapse="\n"), "\n\n",
    "PER-STUDENT\n",
    paste(apply(stud_summary,1,function(r)
      paste0("  ",r["display"],
             " | Eng: ",r["eng"],"%",
             " | Tier: ",r["tier"],
             " | Top: ",tools::toTitleCase(r["top"]))),
      collapse="\n"), "\n\n",
    "====================================================\n"
  )
}

# ================================================================
#  UI
# ================================================================
AAST_LOGIN_LOGO_FILE <- "C:/Users/janas/Downloads/picsvg_download.svg"
AAST_DASH_LOGO_FILE  <- "C:/Users/janas/Downloads/picsvg_download_white.svg"

aast_login_logo_src <- if (file.exists(AAST_LOGIN_LOGO_FILE)) {
  paste0(
    "data:image/svg+xml;base64,",
    base64enc::base64encode(AAST_LOGIN_LOGO_FILE)
  )
} else {
  NULL
}

aast_dash_logo_src <- if (file.exists(AAST_DASH_LOGO_FILE)) {
  paste0(
    "data:image/svg+xml;base64,",
    base64enc::base64encode(AAST_DASH_LOGO_FILE)
  )
} else {
  NULL
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
    
    
      body { background:#f0f4f8; font-family:'Segoe UI',sans-serif; }

      .login-card {
        width:380px; margin:80px auto; background:#fff;
        border-radius:16px; padding:40px;
        box-shadow:0 8px 32px rgba(0,0,0,0.12);
      }
      .login-card h2 { color:#1e40af; text-align:center; margin-bottom:6px; }
      .login-card p  { color:#64748b; text-align:center; margin-bottom:28px; font-size:14px; }
      .login-error   { color:#dc2626; font-size:13px; margin-top:8px; text-align:center; }

      .top-bar {
        background:#1e40af; color:#fff; padding:12px 24px;
        display:flex; justify-content:space-between; align-items:center;
        border-radius:0 0 12px 12px; margin-bottom:20px;
        box-shadow:0 2px 8px rgba(30,64,175,0.3);
      }
      .top-bar .title-area h3 { margin:0; font-size:18px; }
      .top-bar .title-area p  { margin:0; font-size:12px; opacity:.8; }
      .top-bar .user-area     { display:flex; align-items:center; gap:12px; }
      .top-bar .user-name     { font-size:14px; font-weight:600; }
      .top-bar .subjects-pill {
        background:rgba(255,255,255,0.2); border-radius:20px;
        padding:3px 12px; font-size:12px;
      }

      .sidebar-nav {
        width:220px; background:#fff; border-radius:12px;
        padding:16px 0; box-shadow:0 2px 8px rgba(0,0,0,0.08);
        height:calc(100vh - 120px); position:fixed; overflow-y:auto;
      }
      .nav-section {
        font-size:10px; font-weight:700; color:#94a3b8;
        padding:12px 20px 4px; text-transform:uppercase; letter-spacing:.8px;
      }
      .nav-item {
        display:flex; align-items:center; gap:10px;
        padding:10px 20px; cursor:pointer; color:#475569;
        font-size:14px; border-radius:0; transition:all .15s;
        border-left:3px solid transparent;
      }
      .nav-item:hover  { background:#f1f5f9; color:#1e40af; }
      .nav-item.active { background:#eff6ff; color:#1e40af; font-weight:600;
                         border-left-color:#1e40af; }
      .nav-item .nav-icon { width:20px; text-align:center; }

      .content-area { margin-left:240px; padding:0 20px 40px; }

      .week-nav {
        background:#fff; border-radius:12px; padding:14px 20px;
        margin-bottom:16px; display:flex; align-items:center; gap:16px;
        box-shadow:0 1px 4px rgba(0,0,0,0.06);
      }
      .week-nav label { font-weight:600; color:#374151; margin:0; font-size:14px; }
      .week-badge {
        background:#1e40af; color:#fff; border-radius:20px;
        padding:4px 14px; font-size:13px; font-weight:600;
      }
      .week-live-badge {
        background:#22c55e; color:#fff; border-radius:20px;
        padding:4px 14px; font-size:13px; font-weight:600;
        animation: pulse 2s infinite;
      }
      @keyframes pulse { 0%,100%{opacity:1} 50%{opacity:.6} }

      .stat-card {
        background:#fff; border-radius:12px; padding:20px;
        box-shadow:0 1px 4px rgba(0,0,0,0.08); margin-bottom:16px;
      }
      .stat-card .card-title {
        font-size:13px; font-weight:600; color:#64748b;
        text-transform:uppercase; letter-spacing:.5px; margin-bottom:12px;
      }
      .kpi-grid { display:grid; grid-template-columns:repeat(4,1fr); gap:14px; margin-bottom:16px; }
      .kpi-box {
        background:#fff; border-radius:12px; padding:20px 16px;
        box-shadow:0 1px 4px rgba(0,0,0,0.08); text-align:center;
      }
      .kpi-val { font-size:32px; font-weight:700; color:#1e40af; line-height:1; }
      .kpi-lbl { font-size:12px; color:#64748b; margin-top:6px; }

      .camera-container {
        background:#111; border-radius:12px; overflow:hidden;
        position:relative; text-align:center; min-height:200px;
      }
      .camera-container img {
        width:100%; max-width:640px; border-radius:8px;
        display:block; margin:0 auto;
      }
      .camera-overlay {
        position:absolute; top:10px; left:10px;
        background:rgba(0,0,0,0.6); color:#fff;
        border-radius:6px; padding:4px 10px; font-size:12px;
      }
      .camera-stopped { text-align:center; padding:60px; color:#94a3b8; }

      .student-card-grid {
        display:grid; grid-template-columns:repeat(auto-fill,minmax(180px,1fr));
        gap:14px;
      }
      .student-card {
        background:#fff; border:1px solid #e2e8f0; border-radius:8px;
        overflow:hidden; box-shadow:0 1px 4px rgba(0,0,0,0.06);
      }
      .student-photo {
        width:100%; aspect-ratio:4/3; object-fit:cover; background:#f1f5f9;
        display:block;
      }
      .student-card-body { padding:12px; }
      .student-card-name {
        color:#0f172a; font-weight:700; font-size:14px; line-height:1.25;
        min-height:36px;
      }
      .student-card-id { color:#64748b; font-size:12px; margin-top:4px; }
      .student-card-meta {
        color:#334155; font-size:12px; margin-top:8px; display:grid; gap:3px;
      }
      .attend-check {
        margin-top:10px; width:34px; height:30px; border-radius:8px;
        border:1px solid #cbd5e1; background:#f8fafc; color:#64748b;
        font-weight:800; line-height:1;
      }
      .attend-check.present {
        background:#22c55e; border-color:#16a34a; color:#fff;
      }

      .alert-low { background:#fef2f2; border-left:4px solid #ef4444;
                   padding:12px 16px; border-radius:8px; margin-bottom:12px; }
      .alert-ok  { background:#f0fdf4; border-left:4px solid #22c55e;
                   padding:12px 16px; border-radius:8px; margin-bottom:12px; }

      .edit-hint { font-size:12px; color:#94a3b8; margin-bottom:8px; }
      .search-box {
        background:#fff; border-radius:12px; padding:16px 20px;
        margin-bottom:16px; box-shadow:0 1px 4px rgba(0,0,0,0.06);
      }

      #btn_logout {
        background:rgba(255,255,255,0.15); border:1px solid rgba(255,255,255,0.4);
        color:#fff; border-radius:8px; padding:6px 16px; font-size:13px; cursor:pointer;
      }
      #btn_logout:hover { background:rgba(255,255,255,0.25); }
      
.portal-login-page {
  min-height: 100vh;
  display: flex;
  align-items: center;
  justify-content: center;
  background: linear-gradient(135deg, #172554 0%, #1e3a8a 55%, #0f172a 100%);
}

.portal-login-card {
  width: 500px;
  max-width: 92vw;
  background: #ffffff;
  border-radius: 14px;
  padding: 42px 46px;
  box-shadow: 0 28px 80px rgba(0,0,0,.32);
}
.portal-login-logo-img {
  display: block;
  width: 220px;
  max-height: 165px;
  object-fit: contain;
  margin: 0 auto 26px;
}

.portal-top-logo-img {
  width: 46px;
  height: 40px;
  object-fit: contain;
  border-radius: 7px;
  background: rgba(255,255,255,.14);
  padding: 4px;
}


.portal-login-logo {
  width: 78px;
  height: 78px;
  margin: 0 auto 18px;
  border-radius: 18px;
  background: linear-gradient(135deg, #1e40af, #0284c7);
  color: #ffffff;
  display: flex;
  align-items: center;
  justify-content: center;
  font-weight: 900;
  letter-spacing: .5px;
  font-size: 16px;
  box-shadow: 0 12px 28px rgba(30,64,175,.28);
}

.portal-login-card h2 {
  text-align: center;
  margin: 0;
  color: #0f172a;
  font-weight: 800;
  font-size: 31px;
}

.portal-login-card p {
  text-align: center;
  color: #64748b;
  margin: 10px 0 30px;
  font-size: 15px;
}

.portal-login-card label {
  color: #0f172a;
  font-weight: 700;
  font-size: 14px;
}

.portal-login-card .form-control {
  width: 100%;
  height: 52px;
  border-radius: 9px;
  border: 1px solid #cbd5e1;
  box-shadow: none;
  font-size: 16px;
  padding: 12px 16px;
}

.portal-login-card .form-control:focus {
  border-color: #2563eb;
  box-shadow: 0 0 0 3px rgba(37,99,235,.14);
}

.portal-login-btn {
  background: #1e40af !important;
  border: none !important;
  border-radius: 9px !important;
  margin-top: 12px;
  height: 52px;
  font-weight: 700;
  font-size: 17px;
}

.portal-login-btn:hover {
  background: #1d4ed8 !important;
}


.portal-footnote {
  text-align: center;
  margin-top: 16px;
  color: #94a3b8;
  font-size: 12px;
}

.portal-topbar {
  background: linear-gradient(90deg, #0f172a, #1e40af 55%, #2563eb);
  color: #fff;
  padding: 8px 24px;
  min-height: 64px;
  display: flex;
  justify-content: space-between;
  align-items: center;
  box-shadow: 0 6px 18px rgba(15,23,42,.18);
  margin-bottom: 18px;
}
.portal-brand {
  display: flex;
  align-items: center;
  gap: 12px;
}


.portal-logo {
  width: 46px;
  height: 40px;
  border-radius: 7px;
  background: rgba(255,255,255,.16);
  display: flex;
  align-items: center;
  justify-content: center;
  font-weight: 900;
  font-size: 13px;
}

.portal-brand h3 {
  margin: 0;
  font-size: 18px;
  font-weight: 800;
}

.portal-brand p {
  margin: 0;
  font-size: 12px;
  opacity: .78;
}

.portal-user-name {
  font-size: 14px;
  font-weight: 700;
}
.portal-user {
  display: flex;
  align-items: center;
  gap: 12px;
}

.portal-login-card .form-group {
  margin-bottom: 18px;
}
.portal-login-card .form-group,
.portal-login-card .shiny-input-container,
.portal-login-card .form-control,
.portal-login-card .portal-login-btn {
  width: 100% !important;
}

.portal-login-card .shiny-input-container {
  max-width: none !important;
}

.portal-login-card .form-control:focus {
  border-color: #2563eb;
  box-shadow: 0 0 0 3px rgba(37,99,235,.14);
}

.portal-login-btn {
  width: 100%;
  height: 52px;
  border-radius: 9px !important;
  margin-top: 8px;
  font-weight: 700;
  font-size: 17px;
}

.portal-logout {
  padding: 5px 14px !important;
  background: rgba(255,255,255,.14) !important;
  border: 1px solid rgba(255,255,255,.35) !important;
  color: #fff !important;
  border-radius: 8px !important;
}

.portal-layout {
  display: flex;
}

.course-panel {
  padding: 0 14px 10px;
}

.course-header {
  background: #fff;
  border-radius: 12px;
  padding: 20px 22px;
  margin-bottom: 16px;
  box-shadow: 0 1px 8px rgba(15,23,42,.08);
  display: flex;
  justify-content: space-between;
  gap: 20px;
  align-items: center;
}

.course-eyebrow {
  color: #2563eb;
  font-size: 11px;
  text-transform: uppercase;
  letter-spacing: .8px;
  font-weight: 800;
}

.course-header h2 {
  margin: 4px 0;
  color: #0f172a;
  font-size: 24px;
  font-weight: 800;
}

.course-header p {
  margin: 0;
  color: #64748b;
  font-size: 13px;
}

.course-metrics {
  display: grid;
  grid-template-columns: repeat(4, minmax(92px, 1fr));
  gap: 10px;
  min-width: 440px;
}

.course-mini-card {
  background: #f8fafc;
  border: 1px solid #e2e8f0;
  border-radius: 10px;
  padding: 12px;
  text-align: center;
}

.course-mini-card span {
  display: block;
  color: #1e40af;
  font-size: 22px;
  font-weight: 800;
  line-height: 1;
}

.course-mini-label
{
  display: block;
  margin-top: 5px;
  color: #64748b;
  font-size: 11px;
  font-weight: 600;
}

.home-dashboard-row {
  display: grid;
  grid-template-columns: minmax(260px, 1fr) minmax(420px, 520px);
  gap: 16px;
  margin-bottom: 16px;
  align-items: stretch;
}

.home-welcome-panel,
.home-course-section {
  background: #ffffff;
  border-radius: 12px;
  padding: 20px 22px;
  box-shadow: 0 1px 8px rgba(15,23,42,.08);
}

.home-welcome-panel h2,
.home-course-heading h2 {
  margin: 4px 0;
  color: #0f172a;
  font-size: 24px;
  font-weight: 800;
}

.home-welcome-panel p,
.home-course-heading p {
  margin: 0;
  color: #64748b;
  font-size: 13px;
}

.home-selected-course {
  margin-top: 24px;
  padding: 14px 16px;
  background: #f8fafc;
  border: 1px solid #e2e8f0;
  border-radius: 10px;
}

.home-selected-course span {
  display: block;
  color: #64748b;
  font-size: 11px;
  font-weight: 700;
  text-transform: uppercase;
  letter-spacing: .6px;
}

.home-selected-course strong {
  display: block;
  margin-top: 4px;
  color: #1e40af;
  font-size: 22px;
}

.home-course-heading {
  margin-bottom: 14px;
}

.home-course-grid {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 10px;
}

.home-course-card {
  border: 1px solid #e2e8f0;
  border-radius: 12px;
  background: #f8fafc;
  padding: 14px;
  cursor: pointer;
  transition: all .15s ease;
  min-height: 112px;
}

.home-course-card:hover {
  background: #eff6ff;
  border-color: #93c5fd;
  transform: translateY(-1px);
}

.home-course-card.active {
  background: #eff6ff;
  border-color: #2563eb;
  box-shadow: 0 10px 22px rgba(37,99,235,.13);
}

.home-course-icon {
  width: 36px;
  height: 36px;
  border-radius: 10px;
  background: #dbeafe;
  color: #1e40af;
  display: flex;
  align-items: center;
  justify-content: center;
  margin-bottom: 10px;
}

.home-course-card.active .home-course-icon {
  background: #1e40af;
  color: #ffffff;
}

.home-course-title {
  color: #0f172a;
  font-weight: 800;
  font-size: 15px;
}

.home-course-subtitle {
  color: #64748b;
  font-size: 12px;
  margin-top: 3px;
}
html, body {
  overflow-x: hidden;
}

.portal-layout {
  display: flex;
  width: 100%;
  max-width: 100vw;
}

.sidebar-nav {
  width: 250px !important;
  flex: 0 0 250px !important;
  position: sticky !important;
  top: 0;
  height: calc(100vh - 82px);
}

.content-area {
  flex: 1;
  min-width: 0;
  margin-left: 0 !important;
  padding: 0 18px 40px;
  overflow-x: hidden;
}

.course-metrics,
.course-metrics-five {
  display: grid;
  grid-template-columns: repeat(5, minmax(0, 1fr)) !important;
  gap: 10px;
  width: 100%;
  min-width: 0 !important;
  margin-bottom: 16px;
}

.course-mini-card {
  min-width: 0;
  padding: 14px 8px;
}

.home-main-grid {
  display: grid;
  grid-template-columns: minmax(0, 1fr) minmax(360px, 440px);
  gap: 18px;
  align-items: start;
  width: 100%;
  max-width: 100%;
}

.home-right-stack {
  display: grid;
  gap: 16px;
  min-width: 0;
}

.home-course-section {
  background: #ffffff;
  border-radius: 12px;
  padding: 20px 22px;
  box-shadow: 0 1px 8px rgba(15,23,42,.08);
  min-width: 0;
}

.home-course-grid {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 12px;
}

.home-course-card {
  min-width: 0;
}

@media (max-width: 1100px) {
  .home-main-grid {
    grid-template-columns: 1fr;
  }

  .course-metrics,
  .course-metrics-five {
    grid-template-columns: repeat(2, minmax(0, 1fr)) !important;
  }
}


@media (max-width: 1000px) {
  .home-dashboard-row {
    grid-template-columns: 1fr;
  }

  .home-course-grid {
    grid-template-columns: repeat(2, minmax(0, 1fr));
  }
}

@media (max-width: 1100px) {
  .course-metrics-five {
    grid-template-columns: repeat(2, minmax(0, 1fr));
  }

  .home-main-grid {
    grid-template-columns: 1fr;
  }
}



@media (max-width: 900px) {
  .course-header {
    display: block;
  }

  .course-metrics {
    min-width: 0;
    grid-template-columns: repeat(2, 1fr);
    margin-top: 16px;
  }

  .content-area {
    margin-left: 0;
  }

  .sidebar-nav {
    position: static;
    width: 100%;
    height: auto;
    margin-bottom: 16px;
  }

  .portal-layout {
    display: block;
  }
  
  .portal-top-logo-img {
  width: 58px;
  height: 48px;
  object-fit: contain;
  border-radius: 8px;
  background: rgba(255,255,255,.14);
  padding: 5px;
}

.course-panel {
  padding: 0 14px 14px;
}

.course-card {
  display: flex;
  gap: 10px;
  align-items: center;
  padding: 11px 10px;
  margin-bottom: 9px;
  border: 1px solid #e2e8f0;
  border-radius: 10px;
  background: #ffffff;
  cursor: pointer;
  transition: all .15s ease;
}

.course-card:hover {
  background: #f8fafc;
  border-color: #bfdbfe;
  transform: translateY(-1px);
}

.course-card.active {
  background: #eff6ff;
  border-color: #2563eb;
  box-shadow: 0 8px 18px rgba(37,99,235,.12);
}

.course-card-icon {
  width: 34px;
  height: 34px;
  border-radius: 9px;
  background: #e0f2fe;
  color: #1e40af;
  display: flex;
  align-items: center;
  justify-content: center;
  flex-shrink: 0;
}

.course-card.active .course-card-icon {
  background: #1e40af;
  color: #ffffff;
}

.course-card-title {
  color: #0f172a;
  font-weight: 800;
  font-size: 13px;
  line-height: 1.2;
}

.course-card-subtitle {
  color: #64748b;
  font-size: 11px;
  margin-top: 2px;
}

.home-course-section {
  background: #ffffff;
  border-radius: 12px;
  padding: 20px 22px;
  margin-bottom: 16px;
  box-shadow: 0 1px 8px rgba(15,23,42,.08);
}

.home-course-heading {
  display: flex;
  justify-content: space-between;
  align-items: flex-start;
  margin-bottom: 16px;
}

.home-course-heading h2 {
  margin: 4px 0;
  color: #0f172a;
  font-size: 23px;
  font-weight: 800;
}

.home-course-heading p {
  margin: 0;
  color: #64748b;
  font-size: 13px;
}

.home-course-grid {
  display: grid;
  grid-template-columns: repeat(auto-fit, minmax(170px, 1fr));
  gap: 12px;
}

.home-course-card {
  border: 1px solid #e2e8f0;
  border-radius: 12px;
  background: #f8fafc;
  padding: 16px;
  cursor: pointer;
  transition: all .15s ease;
}

.home-course-card:hover {
  background: #eff6ff;
  border-color: #93c5fd;
  transform: translateY(-1px);
}

.home-course-card.active {
  background: #eff6ff;
  border-color: #2563eb;
  box-shadow: 0 10px 22px rgba(37,99,235,.13);
}

.home-course-icon {
  width: 38px;
  height: 38px;
  border-radius: 10px;
  background: #dbeafe;
  color: #1e40af;
  display: flex;
  align-items: center;
  justify-content: center;
  margin-bottom: 12px;
}

.home-course-card.active .home-course-icon {
  background: #1e40af;
  color: #ffffff;
}

.home-course-title {
  color: #0f172a;
  font-weight: 800;
  font-size: 16px;
}

.home-course-subtitle {
  color: #64748b;
  font-size: 12px;
  margin-top: 4px;
}
.course-metrics-five {
  grid-template-columns: repeat(5, minmax(120px, 1fr));
  min-width: 0;
  width: 100%;
}

.home-main-grid {
  display: grid;
  grid-template-columns: minmax(460px, 1.1fr) minmax(420px, .9fr);
  gap: 18px;
  align-items: start;
}

.home-right-stack {
  display: grid;
  gap: 16px;
}

.home-course-section {
  background: #ffffff;
  border-radius: 12px;
  padding: 20px 22px;
  box-shadow: 0 1px 8px rgba(15,23,42,.08);
}

.home-course-grid {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 12px;
}


.home-course-heading {
  margin-bottom: 14px;
}

.home-course-heading h2 {
  margin: 4px 0;
  color: #0f172a;
  font-size: 24px;
  font-weight: 800;
}

.home-course-heading p {
  margin: 0;
  color: #64748b;
  font-size: 13px;
}

.home-course-card {
  border: 1px solid #e2e8f0;
  border-radius: 12px;
  background: #f8fafc;
  padding: 16px;
  cursor: pointer;
  transition: all .15s ease;
  min-height: 118px;
}

.home-course-card:hover {
  background: #eff6ff;
  border-color: #93c5fd;
  transform: translateY(-1px);
}

.home-course-card.active {
  background: #eff6ff;
  border-color: #2563eb;
  box-shadow: 0 10px 22px rgba(37,99,235,.13);
}

.home-course-icon {
  width: 38px;
  height: 38px;
  border-radius: 10px;
  background: #dbeafe;
  color: #1e40af;
  display: flex;
  align-items: center;
  justify-content: center;
  margin-bottom: 12px;
}

.home-course-card.active .home-course-icon {
  background: #1e40af;
  color: #ffffff;
}

.home-course-title {
  color: #0f172a;
  font-weight: 800;
  font-size: 16px;
}

.home-course-subtitle {
  color: #64748b;
  font-size: 12px;
  margin-top: 4px;
}

@media (max-width: 1100px) {
  .course-metrics-five {
    grid-template-columns: repeat(2, minmax(0, 1fr));
  }

  .home-main-grid {
    grid-template-columns: 1fr;
  }
}

html, body {
  overflow-x: hidden;
}

.portal-layout {
  display: flex;
  width: 100%;
  max-width: 100vw;
}

.sidebar-nav {
  width: 260px;
  flex: 0 0 260px;
  background: #fff;
  border-radius: 0 12px 12px 0;
  padding: 16px 0;
  box-shadow: 0 2px 8px rgba(0,0,0,0.08);
  height: calc(100vh - 82px);
  position: sticky;
  top: 0;
  overflow-y: auto;
}

.content-area {
  flex: 1;
  min-width: 0;
  margin-left: 0;
  padding: 0 24px 40px;
  overflow-x: hidden;
}

.course-metrics-five {
  display: grid;
  grid-template-columns: repeat(5, minmax(0, 1fr));
  gap: 12px;
  width: 100%;
  min-width: 0;
}

.home-main-grid {
  display: grid;
  grid-template-columns: minmax(0, 1fr) minmax(360px, 440px);
  gap: 18px;
  align-items: start;
  width: 100%;
  max-width: 100%;
}

.home-right-stack {
  display: grid;
  gap: 16px;
  min-width: 0;
}

.home-course-section {
  background: #ffffff;
  border-radius: 12px;
  padding: 20px 22px;
  box-shadow: 0 1px 8px rgba(15,23,42,.08);
  min-width: 0;
}

.home-course-grid {
  display: grid;
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 12px;
}

.home-course-card {
  min-width: 0;
}

@media (max-width: 1100px) {
  .home-main-grid {
    grid-template-columns: 1fr;
  }

  .course-metrics-five {
    grid-template-columns: repeat(2, minmax(0, 1fr));
  }
}
.portal-topbar {
  min-height: 74px;
  padding: 10px 30px;
  margin-bottom: 22px;
}

.portal-top-logo-img {
  width: 54px;
  height: 50px;
  padding: 5px;
}

.portal-brand h3 {
  font-size: 21px;
  line-height: 1.1;
}

.portal-brand p {
  font-size: 13px;
  margin-top: 3px;
}

.portal-user-name {
  font-size: 16px;
  font-weight: 800;
}

.portal-logout {
  font-size: 14px !important;
  padding: 7px 16px !important;
}

.content-area {
  padding: 0 22px 40px;
}

.course-metrics,
.course-metrics-five {
  gap: 12px;
  margin-bottom: 18px;
}

.course-mini-card {
  padding: 16px 10px;
}

.course-mini-card span {
  font-size: 24px;
}

.home-main-grid {
  grid-template-columns: minmax(0, 1fr) minmax(0, 1fr);
  gap: 22px;
  align-items: stretch;
}

.home-course-section,
.home-right-stack {
  height: 100%;
}

.home-course-section,
.detection-card {
  min-height: 390px;
}

.home-right-stack {
  display: grid;
  grid-template-rows: 1fr auto;
  gap: 18px;
}

.detection-card {
  margin-bottom: 0;
}

.home-course-grid {
  grid-template-columns: repeat(2, minmax(0, 1fr));
  gap: 14px;
}

.home-course-card {
  min-height: 126px;
  padding: 18px;
}

.stat-card {
  border-radius: 12px;
}

@media (max-width: 1200px) {
  .home-main-grid {
    grid-template-columns: 1fr;
  }

  .home-course-section,
  .detection-card {
    min-height: auto;
  }
}

.portal-topbar {
  min-height: 92px;
  padding: 16px 32px;
}

.portal-brand {
  gap: 16px;
}

.portal-top-logo-img {
  width: 72px;
  height: 64px;
  padding: 6px;
  object-fit: contain;
}

.portal-brand h3 {
  font-size: 26px;
  line-height: 1.05;
}

.portal-brand p {
  font-size: 14px;
  margin-top: 5px;
}

.portal-user-name {
  font-size: 17px;
  font-weight: 800;
}

.portal-logout {
  font-size: 15px !important;
  padding: 8px 18px !important;
}

.portal-topbar {
  min-height: 140px !important;
  padding: 30px 42px !important;
  margin-bottom: 28px !important;
}

.portal-top-logo-img {
  width: 112px !important;
  height: 100px !important;
  padding: 8px !important;
  border-radius: 14px !important;
  object-fit: contain !important;
}

.portal-brand {
  gap: 24px !important;
}

.portal-brand h3 {
  font-size: 36px !important;
  line-height: 1.05 !important;
}

.portal-brand p {
  font-size: 17px !important;
  margin-top: 8px !important;
}

.portal-user-name {
  font-size: 20px !important;
  font-weight: 800 !important;
}

.portal-logout {
  font-size: 16px !important;
  padding: 11px 24px !important;
}
.portal-topbar {
  min-height: 170px !important;
  padding: 40px 42px !important;
  margin-bottom: 30px !important;
}


}

    "))
  ),
  uiOutput("page_content")
)

# ================================================================
#  SERVER
# ================================================================
server <- function(input, output, session) {
  
  logged_in    <- reactiveVal(FALSE)
  doctor_info  <- reactiveVal(NULL)
  active_tab   <- reactiveVal("control")
  backend_live <- reactiveVal(FALSE)
  backend_starting <- reactiveVal(FALSE)
  report_cache <- reactiveVal("Press Generate to create a report.")
  log_text     <- reactiveVal("Waiting to start...\n")
  
  df_all <- reactivePoll(
    3000, session,
    checkFunc  = function() if(file.exists(CSV_FILE)) file.info(CSV_FILE)$mtime else 0,
    valueFunc  = load_data
  )
  students <- reactive({ load_students() })
  manual_attendance <- reactiveVal(setNames(logical(0), character(0)))
  attendance_dirty <- reactiveVal(FALSE)
  attendance_subject <- reactive({ input$sel_subject %||% "All" })
  attendance_lecture <- reactive({ input$sel_week %||% "All" })
  attendance_key <- reactive({ paste(attendance_subject(), attendance_lecture(), sep="||") })
  search_value <- reactive({
    value <- input$search_student
    if (is.null(value)||length(value)==0) "" else as.character(value[1])
  })
  student_search_choices <- function(sts, fallback_ids=NULL) {
    vals <- if (!is.null(sts)) c(sts$student_id, sts$student_name) else fallback_ids
    vals <- as.character(vals)
    vals <- vals[!is.na(vals) & nzchar(vals)]
    sort(unique(vals))
  }
  
  observeEvent(list(students(), attendance_key()), {
    sts <- students()
    if (is.null(sts)) {
      manual_attendance(setNames(logical(0), character(0)))
      attendance_dirty(FALSE)
      return()
    }
    state <- load_manual_attendance(attendance_subject(), attendance_lecture(), sts)
    manual_attendance(state)
    attendance_dirty(FALSE)
  }, ignoreNULL=FALSE)
  
  # Poll every 800ms — reads frame + status from disk
  frame_timer <- reactiveTimer(120)
  
  
  current_frame <- reactive({
    frame_timer()
    if (!backend_live()) return(NULL)
    read_frame_as_base64()
  })
  
  backend_status <- reactive({
    frame_timer()
    if (!backend_live()) return(NULL)
    read_backend_status()
  })
  
  # Watch alive file — if backend dies unexpectedly, update UI
  observe({
    frame_timer()
    if (!backend_live()) return()
    if (!is_backend_alive()) {
      backend_live(FALSE)
      log_text(paste0(log_text(), format(Sys.time(),"[%H:%M:%S] "),
                      "Backend stopped.\n"))
    }
  })
  
  df_doctor <- reactive({
    d  <- df_all()
    di <- doctor_info()
    if (is.null(d)||is.null(di)) return(NULL)
    if (!"Administrator" %in% di$name)
      d <- d %>% filter(subject %in% di$subjects)
    d
  })
  
  df_week <- reactive({
    d  <- df_doctor()
    w  <- input$sel_week
    sb <- input$sel_subject
    portal_course <- input$portal_course_card %||% "All"
    
    if (is.null(d)) return(NULL)
    
    if (!is.null(portal_course) && portal_course != "All") {
      d <- d %>% filter(subject == portal_course)
    }
    
    if (!is.null(sb) && sb != "All") {
      d <- d %>% filter(subject == sb)
    }
    
    if (!is.null(w) && w != "All") {
      d <- d %>% filter(lecture_id == w)
    }
    
    d
  })
  output$course_cards_home <- renderUI({
    di <- doctor_info()
    if (is.null(di)) return(NULL)
    
    selected <- input$portal_course_card %||% "All"
    courses <- c("All", di$subjects)
    
    div(class = "home-course-section",
        div(class = "home-course-heading",
            div(class = "course-eyebrow", "Courses"),
            h2("Your Courses"),
            p("Choose a course to filter the dashboard")
        ),
        div(class = "home-course-grid",
            lapply(courses, function(course) {
              is_active <- identical(selected, course)
              
              div(
                class = paste("home-course-card", if (is_active) "active" else ""),
                onclick = paste0(
                  "Shiny.setInputValue('portal_course_card', '",
                  course,
                  "', {priority: 'event'})"
                ),
                div(class = "home-course-icon",
                    if (course == "All") icon("layer-group") else icon("book-open")),
                div(class = "home-course-title",
                    if (course == "All") "All Courses" else course),
                div(class = "home-course-subtitle",
                    if (course == "All") "Full dashboard" else "Course dashboard")
              )
            })
        )
    )
  })
  
  
  
  observe({
    d  <- df_doctor()
    di <- doctor_info()
    if (is.null(di)) return()
    
    subjs <- doctor_subject_choices(di)
    cur_s <- input$sel_subject
    selected_s <- if (!is.null(cur_s) && cur_s %in% c("All", subjs)) cur_s else "All"
    
    updateSelectInput(
      session,
      "sel_subject",
      choices = c("All", subjs),
      selected = selected_s
    )
    
    lects <- if (selected_s != "All") subject_week_choices(selected_s) else all_subject_week_choices(subjs)
    if (!is.null(d) && nrow(d) > 0) lects <- unique(c(lects, d$lecture_id))
    cur_w <- isolate(input$sel_week)
    
    updateSelectInput(
      session,
      "sel_week",
      choices = c("All", lects),
      selected = if (!is.null(cur_w) && cur_w %in% c("All", lects)) cur_w else "All"
    )
    
    sts <- students()
    fallback_ids <- if (!is.null(d) && nrow(d) > 0) d$student_id else NULL
    studs <- student_search_choices(sts, fallback_ids)
    cur_st <- isolate(input$search_student)
    
    updateSelectizeInput(
      session,
      "search_student",
      choices = c("", studs),
      selected = if (!is.null(cur_st) && length(cur_st)>0) cur_st[1] else "",
      server=TRUE
    )
    
    updateSelectInput(session, "report_lecture", choices = c("All", lects))
  })
  
  observeEvent(input$portal_course_card, {
    course <- input$portal_course_card %||% "All"
    di <- doctor_info()
    
    if (is.null(di)) return()
    
    if (course != "All" && course %in% di$subjects) {
      updateSelectInput(session, "ctrl_subject", selected = course)
    }
  })
  
  
  `%||%` <- function(a,b) if(!is.null(a)&&length(a)>0&&a!="") a else b
  
  # ── PAGE ROUTER ────────────────────────────────────────────
  output$course_header <- renderUI({
    if (!logged_in()) return(NULL)
    
    course <- input$portal_course_card %||% "All"
    
    d <- df_doctor()
    
    if (!is.null(d) && course != "All") {
      d <- d %>% filter(subject == course)
    }
    
    students_n <- if (!is.null(d)) length(unique(d$student_id)) else 0
    records_n  <- if (!is.null(d)) nrow(d) else 0
    lectures_n <- if (!is.null(d)) length(unique(d$lecture_id)) else 0
    total_students_n <- {
      sts <- students()
      if (!is.null(sts)) nrow(sts) else 0
    }
    
    avg_eng <- if (!is.null(d) && nrow(d) > 0) {
      paste0(round(mean(d$score, na.rm = TRUE) * 100, 1), "%")
    } else {
      "0%"
    }
    div(class = "course-metrics course-metrics-five",
        div(class = "course-mini-card",
            tags$span(students_n),
            tags$div(class = "course-mini-label", "Students")
        ),
        div(class = "course-mini-card",
            tags$span(total_students_n),
            tags$div(class = "course-mini-label", "Total Students")
        ),
        div(class = "course-mini-card",
            tags$span(records_n),
            tags$div(class = "course-mini-label", "Records")
        ),
        div(class = "course-mini-card",
            tags$span(lectures_n),
            tags$div(class = "course-mini-label", "Lectures")
        ),
        div(class = "course-mini-card",
            tags$span(avg_eng),
            tags$div(class = "course-mini-label", "Avg Engagement")
        )
    )
    
    
    
  })
  
  output$page_content <- renderUI({
    if (!logged_in()) login_page_ui() else main_shell_ui()
  })
  
  login_page_ui <- function() {
    div(class = "portal-login-page",
        div(class = "portal-login-card",
            if (!is.null(aast_login_logo_src)) {
              tags$img(
                src = aast_login_logo_src,
                class = "portal-login-logo-img"
              )
            },
            h2("AASTMT Staff Portal"),
            p("Manage attendance, student engagement, and course analytics securely."),
            textInput("usr", "Username", placeholder = "Enter username"),
            passwordInput("pwd", "Password", placeholder = "Enter password"),
            actionButton(
              "btn_login",
              "Sign In",
              class = "btn btn-primary btn-block btn-lg portal-login-btn"
            ),
            uiOutput("login_error")
        )
    )
  }
  
  
  main_shell_ui <- function() {
    di <- doctor_info()
    
    tagList(
      div(class = "portal-topbar",
          div(class = "portal-brand",
              if (!is.null(aast_dash_logo_src)) {
                tags$img(src = aast_dash_logo_src, class = "portal-top-logo-img")
              } else {
                div(class = "portal-logo", "AAST")
              },
              
              div(
                h3("AAST Staff Portal"),
                p("Manage attendance, student engagement, and course analytics securely.")
              )
          ),
          div(class = "portal-user",
              span(class = "portal-user-name", icon("user-tie"), " ",
                   if (!is.null(di)) di$name else ""),
              actionButton("btn_logout", "Sign Out", class = "portal-logout")
          )
      ),
      
      div(class = "portal-layout",
          div(class = "sidebar-nav",
              nav_section("Detection"),
              nav_item("control",  "fa-play-circle", "Control Panel", active_tab()),
              nav_item("camera",   "fa-video",       "Live Camera",   active_tab()),
              
              nav_section("Course Analytics"),
              nav_item("live",     "fa-chart-bar",       "Overview",   active_tab()),
              nav_item("engage",   "fa-chart-line",      "Engagement", active_tab()),
              nav_item("emotions", "fa-face-smile",      "Emotions",   active_tab()),
              nav_item("attend",   "fa-clipboard-check", "Attendance", active_tab()),
              
              nav_section("Advanced"),
              nav_item("cluster",  "fa-object-group", "Clustering", active_tab()),
              nav_item("longterm", "fa-chart-area",   "Long-Term",  active_tab()),
              nav_item("students", "fa-users",        "Students",   active_tab()),
              
              nav_section("Management"),
              nav_item("history", "fa-clock-rotate-left", "Edit History", active_tab()),
              nav_item("report",  "fa-file-alt",          "Report",       active_tab()),
              nav_item("rawdata", "fa-table",             "Raw Data",     active_tab())
          ),
          
          div(class = "content-area",
              uiOutput("course_header"),
              uiOutput("week_navigator"),
              uiOutput("tab_content")
          )
      )
    )
  }
  
  
  
  nav_section <- function(label) tags$div(class="nav-section", label)
  
  nav_item <- function(tab_id, icon_name, label, current) {
    cls <- paste0("nav-item", if(current==tab_id) " active" else "")
    tags$div(class=cls,
             onclick=paste0("Shiny.setInputValue('nav_click','",tab_id,
                            "',{priority:'event'})"),
             tags$span(class="nav-icon", tags$i(class=paste("fa fa-fw",icon_name))),
             label)
  }
  
  observeEvent(input$nav_click, { active_tab(input$nav_click) })
  
  observeEvent(input$btn_login, {
    res <- auth_doctor(trimws(input$usr %||% ""), trimws(input$pwd %||% ""))
    if (isTRUE(res$ok)) {
      logged_in(TRUE)
      doctor_info(list(name=res$name, subjects=res$subjects))
      output$login_error <- renderUI(NULL)
    } else {
      output$login_error <- renderUI(
        tags$p(class="login-error", icon("exclamation-circle"),
               " Incorrect username or password."))
    }
  })
  
  observeEvent(input$btn_logout, {
    stop_backend(); backend_live(FALSE)
    logged_in(FALSE); doctor_info(NULL); active_tab("control")
  })
  
  output$week_navigator <- renderUI({
    tab <- active_tab()
    if (tab %in% c("control","camera","students","history","report","rawdata"))
      return(NULL)
    di    <- doctor_info()
    d     <- df_doctor()
    subjs <- doctor_subject_choices(di)
    selected_subject <- input$sel_subject %||% "All"
    lects <- if (selected_subject != "All") {
      subject_week_choices(selected_subject)
    } else {
      all_subject_week_choices(subjs)
    }
    if (!is.null(d) && nrow(d) > 0) lects <- unique(c(lects, d$lecture_id))
    div(class="week-nav",
        tags$label("Subject:"),
        div(style="min-width:160px",
            selectInput("sel_subject","",choices=c("All",subjs),
                        selected=input$sel_subject %||% "All",width="100%")),
        tags$label("Week / Lecture:"),
        div(style="min-width:180px",
            selectInput("sel_week","",choices=c("All",lects),
                        selected=input$sel_week %||% "All",width="100%")),
        if (backend_live())
          tags$span(class="week-live-badge","LIVE")
        else if (!is.null(input$sel_week)&&input$sel_week!="All")
          tags$span(class="week-badge",paste("Viewing:",input$sel_week))
    )
  })
  
  output$tab_content <- renderUI({
    switch(active_tab(),
           control  = tab_control_ui(),
           camera   = tab_camera_ui(),
           live     = tab_live_ui(),
           engage   = tab_engage_ui(),
           emotions = tab_emotions_ui(),
           attend   = tab_attend_ui(),
           cluster  = tab_cluster_ui(),
           longterm = tab_longterm_ui(),
           students = tab_students_ui(),
           history  = tab_history_ui(),
           report   = tab_report_ui(),
           rawdata  = tab_rawdata_ui()
    )
  })
  
  
  # ── TAB UIs ───────────────────────────────────────────────
  tab_control_ui <- function() {
    di <- doctor_info()
    subj_choices <- if(!is.null(di)) di$subjects else c()
    
    tagList(
      div(class = "home-main-grid",
          uiOutput("course_cards_home"),
          
          div(class = "home-right-stack",
              div(class="stat-card detection-card",
                  div(class="card-title","Start Detection Session"),
                  selectInput("ctrl_subject","Subject:",choices=subj_choices,width="100%"),
                  selectInput("ctrl_week","Week:",choices=paste0("W",1:16),width="100%"),
                  div(style="display:flex;gap:12px;margin-top:12px",
                      actionButton("btn_start","START",class="btn btn-success btn-lg",style="flex:1"),
                      actionButton("btn_stop","STOP", class="btn btn-danger btn-lg", style="flex:1")
                  ),
                  br(),
                  uiOutput("backend_status_ui")
              ),
              
              div(class="stat-card",
                  div(class="card-title","Session Log"),
                  verbatimTextOutput("session_log")
              )
          )
      )
    )
  }
  
  
  
  tab_camera_ui <- function() {
    tagList(
      div(class="stat-card",
          div(class="card-title","Live Camera Feed"),
          uiOutput("camera_feed_ui")
      )
    )
  }
  
  tab_live_ui <- function() tagList(
    div(class="kpi-grid",
        kpi_box(uiOutput("vb_students"),   "Students"),
        kpi_box(uiOutput("vb_engagement"), "Avg Engagement"),
        kpi_box(uiOutput("vb_emotion"),    "Top Emotion"),
        kpi_box(uiOutput("vb_records"),    "Records")
    ),
    fluidRow(
      column(8,div(class="stat-card",div(class="card-title","Emotion Counts"),
                   plotOutput("plot_live_bar",height="260px"))),
      column(4,div(class="stat-card",div(class="card-title","Distribution"),
                   plotOutput("plot_live_pie",height="260px")))
    ),
    div(class="stat-card",div(class="card-title","Engagement Trend"),
        plotOutput("plot_live_trend",height="200px")),
    div(class="stat-card",div(class="card-title","Alerts"),uiOutput("alert_panel"))
  )
  
  tab_engage_ui <- function() tagList(
    fluidRow(
      column(6,div(class="stat-card",div(class="card-title","Engagement per Student"),
                   plotOutput("plot_student_eng",height="340px"))),
      column(6,div(class="stat-card",div(class="card-title","Engagement Tiers"),
                   plotOutput("plot_tier_pie",height="340px")))
    ),
    div(class="stat-card",div(class="card-title","Lecture Comparison"),
        plotOutput("plot_lecture_compare",height="260px"))
  )
  
  tab_emotions_ui <- function() tagList(
    fluidRow(
      column(6,div(class="stat-card",div(class="card-title","Distribution per Lecture"),
                   plotOutput("plot_emotion_lecture",height="300px"))),
      column(6,div(class="stat-card",div(class="card-title","Student Emotion Heatmap"),
                   plotOutput("plot_heatmap",height="300px")))
    ),
    div(class="stat-card",div(class="card-title","Emotion Trend Over Time"),
        plotOutput("plot_time_trend",height="240px"))
  )
  
  tab_attend_ui <- function() tagList(
    div(class="kpi-grid",
        kpi_box(uiOutput("vb_present"),"Present"),
        kpi_box(uiOutput("vb_absent"), "Absent"),
        kpi_box(uiOutput("vb_rate"),   "Attendance Rate"),
        kpi_box(uiOutput("vb_avg_eng"),"Avg Engagement")
    ),
    div(class="stat-card",
        div(class="card-title","Manual Attendance"),
        div(style="display:flex;align-items:center;gap:12px;margin-bottom:14px;flex-wrap:wrap;",
            actionButton("btn_save_attendance","Save Attendance",class="btn btn-success"),
            uiOutput("attendance_save_status")),
        uiOutput("manual_attendance_cards")
    )
  )
  
  tab_cluster_ui <- function() tagList(
    fluidRow(
      column(3,div(class="stat-card",
                   div(class="card-title","Settings"),
                   sliderInput("k_val","Clusters (k):",min=2,max=5,value=3),
                   radioButtons("cluster_by","Cluster by:",
                                choices=c("Students"="student","Lectures"="lecture")),
                   actionButton("btn_cluster","Run Clustering",class="btn btn-primary btn-block")
      )),
      column(9,div(class="stat-card",div(class="card-title","Cluster Plot"),
                   plotOutput("plot_cluster",height="400px")))
    ),
    div(class="stat-card",div(class="card-title","Cluster Members"),DTOutput("tbl_cluster"))
  )
  
  tab_longterm_ui <- function() tagList(
    div(class="stat-card",div(class="card-title","Semester Engagement Trend"),
        plotOutput("plot_lt_engagement",height="280px")),
    div(class="stat-card",div(class="card-title","Emotion Composition Over Lectures"),
        plotOutput("plot_lt_emotion",height="330px"))
  )
  
  tab_students_ui <- function() tagList(
    div(class="search-box",
        fluidRow(
          column(4,selectizeInput("search_student","Search Student:",choices=c(),
                                  options=list(placeholder="Type ID or name...",
                                               create=TRUE, persist=FALSE))),
          column(4,selectInput("search_subject","Subject:",choices=c("All"))),
          column(4,selectInput("search_week","Week:",choices=c("All")))
        )
    ),
    div(class="stat-card",div(class="card-title","Students"),uiOutput("student_cards"))
  )
  
  tab_history_ui <- function() tagList(
    div(class="stat-card",
        div(class="card-title","Manual Edit History"),
        tags$p(style="color:#64748b;font-size:13px;",
               "All edits made to attendance records are logged here."),
        DTOutput("tbl_edits"))
  )
  
  tab_report_ui <- function() tagList(
    fluidRow(
      column(3,div(class="stat-card",
                   div(class="card-title","Generate Report"),
                   selectInput("report_lecture","Lecture:",
                               choices = c("All", if(!is.null(doctor_info())) 
                                 all_subject_week_choices(doctor_subject_choices(doctor_info())) 
                                 else paste0("W", 1:16))),
                   actionButton("btn_report","Generate",class="btn btn-primary btn-block"),
                   br(),
                   downloadButton("btn_dl_report","Download (.txt)",class="btn btn-info btn-block"),
                   br(),br(),
                   downloadButton("btn_dl_csv","Download Data (.csv)",class="btn btn-success btn-block")
      )),
      column(9,div(class="stat-card",div(class="card-title","Report Preview"),
                   verbatimTextOutput("report_text")))
    )
  )
  
  tab_rawdata_ui <- function() tagList(
    div(class="stat-card",div(class="card-title","emotion_log.csv — Full Data"),
        DTOutput("tbl_raw"))
  )
  
  kpi_box <- function(content, label)
    div(class="kpi-box", content, tags$div(class="kpi-lbl",label))
  
  # ── START / STOP ──────────────────────────────────────────
  observeEvent(input$btn_start, {
    if (backend_live()) { showNotification("Already running!",type="warning"); return() }
    if (backend_starting()) { showNotification("Backend is still starting.", type="warning"); return() }
    backend_starting(TRUE)
    on.exit(backend_starting(FALSE), add=TRUE)
    
    subj <- input$ctrl_subject %||% "L"
    week <- input$ctrl_week    %||% "W1"
    lid  <- paste0(subj,"_",week)
    
    for (f in c(FRAME_PATH,STATUS_PATH,STOP_SIGNAL,ALIVE_PATH))
      tryCatch(file.remove(f), error=function(e) NULL)
    
    dir.create(dirname(CSV_FILE), showWarnings=FALSE, recursive=TRUE)
    launch_backend(lid)
    
    # First run may spend time building face encodings.
    alive <- FALSE
    for (i in 1:90) {
      Sys.sleep(1)
      if (is_backend_alive()) { alive <- TRUE; break }
    }
    
    if (alive) {
      backend_live(TRUE)
      log_text(paste0(log_text(), format(Sys.time(),"[%H:%M:%S] "),
                      "Started — ", lid, "\n"))
      showNotification(paste("Detection started:", lid), type="message", duration=3)
      active_tab("camera")
    } else {
      showNotification(
        paste0("Backend failed to start. Check:\n",
               "1. PYTHON_BIN path: ", PYTHON_BIN, "\n",
               "2. BACKEND_SCRIPT path: ", BACKEND_SCRIPT, "\n",
               "3. Log file: ", file.path(BASE_DIR, "data/python_log.txt")),
        type="error", duration=10)
      log_text(paste0(log_text(), format(Sys.time(),"[%H:%M:%S] "),
                      "ERROR: backend did not respond.\n"))
    }
  })
  
  observeEvent(input$btn_stop, {
    stop_backend(); backend_live(FALSE)
    log_text(paste0(log_text(), format(Sys.time(),"[%H:%M:%S] "), "Stopped.\n"))
    showNotification("Detection stopped.", type="message", duration=3)
  })
  
  session$onSessionEnded(function() { if (backend_live()) stop_backend() })
  
  # ── KPI BOXES ────────────────────────────────────────────
  output$kpi_total_students <- renderUI({
    sts <- students()
    tags$div(class="kpi-val", if(!is.null(sts)) nrow(sts) else 0)
  })
  output$kpi_total_records <- renderUI({
    d <- df_doctor()
    tags$div(class="kpi-val",style="color:#059669",if(!is.null(d)) nrow(d) else 0)
  })
  output$kpi_lectures <- renderUI({
    d <- df_doctor()
    tags$div(class="kpi-val",style="color:#7c3aed",
             if(!is.null(d)) length(unique(d$lecture_id)) else 0)
  })
  output$kpi_backend <- renderUI({
    if (backend_live())
      tags$div(class="kpi-val",style="color:#22c55e","LIVE")
    else
      tags$div(class="kpi-val",style="color:#94a3b8","OFF")
  })
  output$backend_status_ui <- renderUI({
    st <- backend_status()
    if (is.null(st)||!backend_live())
      return(tags$p(style="color:#94a3b8;font-size:13px","Backend is not running."))
    tags$div(style="background:#f0fdf4;border-radius:8px;padding:10px 14px;",
             tags$p(style="margin:0;font-size:13px;color:#166534;font-weight:600",
                    icon("circle")," Running — Lecture: ",st$lecture),
             tags$p(style="margin:0;font-size:12px;color:#166534",
                    "Faces: ",st$faces,"  |  Frames: ",st$frame)
    )
  })
  output$session_log <- renderText({ log_text() })
  
  # ── CAMERA FEED (file-based base64) ──────────────────────
  output$camera_feed_ui <- renderUI({
    if (!backend_live())
      return(div(class="camera-stopped",
                 tags$i(class="fa fa-video fa-3x",style="margin-bottom:16px;display:block"),
                 tags$p("Start detection from the Control Panel",style="font-size:16px")))
    tagList(
      div(class="camera-container",
          uiOutput("live_frame_img"),
          div(class="camera-overlay", uiOutput("camera_overlay_text"))
      ),
      br(),
      uiOutput("camera_emotions_panel")
    )
  })
  
  output$live_frame_img <- renderUI({
    frame_timer()
    b64 <- current_frame()
    if (is.null(b64))
      return(tags$div(style="color:#aaa;padding:40px;text-align:center;",
                      "Waiting for first frame..."))
    tags$img(src=b64,
             style="width:100%;max-width:640px;border-radius:8px;display:block;margin:0 auto;")
  })
  
  output$camera_overlay_text <- renderUI({
    st <- backend_status()
    if (is.null(st)) return(NULL)
    tags$span(paste0("Lecture: ",st$lecture,"  |  Faces: ",st$faces))
  })
  
  output$camera_emotions_panel <- renderUI({
    st <- backend_status()
    if (is.null(st)||length(st$emotions)==0) return(NULL)
    items <- lapply(names(st$emotions), function(nm) {
      em  <- st$emotions[[nm]]
      col <- switch(em, happy="#22c55e",neutral="#94a3b8",sad="#ef4444",
                    angry="#dc2626",surprise="#f59e0b",fear="#a855f7",
                    disgust="#06b6d4","#64748b")
      tags$div(style=paste0(
        "display:inline-block;background:",col,
        ";color:#fff;border-radius:20px;padding:4px 12px;",
        "margin:4px;font-size:13px;font-weight:600"),
        paste0(nm,": ",tools::toTitleCase(em)))
    })
    div(style="margin-top:12px", items)
  })
  
  # ── VALUE BOXES ───────────────────────────────────────────
  make_kpi <- function(val, colour="#1e40af")
    tags$div(class="kpi-val", style=paste0("color:",colour), val)
  
  output$vb_students <- renderUI({
    d <- df_week(); make_kpi(if(!is.null(d)) length(unique(d$student_id)) else 0)
  })
  output$vb_engagement <- renderUI({
    d <- df_week()
    s <- if(!is.null(d)&&nrow(d)>0) round(mean(d$score,na.rm=TRUE)*100,1) else 0
    make_kpi(paste0(s,"%"), if(s>=65)"#22c55e" else if(s>=40)"#f59e0b" else "#ef4444")
  })
  output$vb_emotion <- renderUI({
    d <- df_week()
    top <- if(!is.null(d)&&nrow(d)>0)
      names(sort(table(d$emotion),decreasing=TRUE))[1] else "—"
    make_kpi(tools::toTitleCase(top),"#7c3aed")
  })
  output$vb_records <- renderUI({
    d <- df_week(); make_kpi(if(!is.null(d)) nrow(d) else 0,"#059669")
  })
  
  # ── LIVE CHARTS ───────────────────────────────────────────
  blank_plot <- function(msg="No data")
    ggplot()+annotate("text",x=.5,y=.5,label=msg,size=5,colour="grey60")+theme_void()
  
  clear_theme <- function(base_size=12) {
    theme_minimal(base_size=base_size) +
      theme(
        panel.grid.minor=element_blank(),
        plot.title=element_text(face="bold", colour="#0f172a"),
        axis.title=element_text(face="bold", colour="#334155"),
        axis.text=element_text(colour="#475569")
      )
  }
  
  output$plot_live_bar <- renderPlot({
    d <- df_week()
    if (is.null(d)||nrow(d)==0) return(blank_plot("Start detection to see data"))
    d %>% count(emotion) %>%
      ggplot(aes(reorder(emotion,n),n,fill=emotion))+
      geom_col(show.legend=FALSE,width=.7)+geom_text(aes(label=n),hjust=-.2,size=4)+
      scale_fill_manual(values=EMOTION_COLOURS,na.value="grey70")+
      coord_flip()+labs(x=NULL,y="Count")+clear_theme(13)
  })
  
  output$plot_live_pie <- renderPlot({
    d <- df_week()
    if (is.null(d)||nrow(d)==0) return(blank_plot(""))
    d %>% count(emotion) %>% mutate(pct=round(n/sum(n)*100)) %>%
      ggplot(aes("",n,fill=emotion))+geom_col(width=1,colour="white")+
      geom_text(aes(label=paste0(pct,"%")),position=position_stack(vjust=.5),size=3.5)+
      coord_polar("y")+scale_fill_manual(values=EMOTION_COLOURS,na.value="grey70")+
      labs(fill=NULL)+theme_void(base_size=12)
  })
  
  output$plot_live_trend <- renderPlot({
    d <- df_week()
    if (is.null(d)||nrow(d)==0) return(blank_plot(""))
    tr <- d %>% mutate(window=floor_date(datetime,"2 minutes")) %>%
      group_by(window) %>% summarise(eng=mean(score,na.rm=TRUE)*100,.groups="drop")
    if (nrow(tr)<2) return(blank_plot("Collecting data..."))
    ggplot(tr,aes(window,eng))+geom_line(colour="#3b82f6",linewidth=1.2)+
      geom_point(colour="#3b82f6",size=2.5)+
      geom_hline(yintercept=40,linetype="dashed",colour="#ef4444",alpha=.5)+
      geom_hline(yintercept=65,linetype="dashed",colour="#22c55e",alpha=.5)+
      ylim(0,100)+labs(x=NULL,y="Engagement %")+clear_theme(12)
  })
  
  output$alert_panel <- renderUI({
    d <- df_week()
    if (is.null(d)||nrow(d)==0)
      return(tags$div(style="color:#94a3b8","No data yet."))
    low <- d %>% group_by(student_id) %>%
      summarise(eng=mean(score,na.rm=TRUE),.groups="drop") %>% filter(eng<0.40)
    if (nrow(low)==0)
      tags$div(class="alert-ok",icon("check-circle")," All students engaged")
    else
      tags$div(class="alert-low",
               tags$b(icon("exclamation-triangle")," Low engagement:"),
               tags$ul(lapply(seq_len(nrow(low)),function(i)
                 tags$li(paste0(low$student_id[i]," — ",round(low$eng[i]*100,1),"%")))))
  })
  
  # ── ENGAGEMENT TAB ────────────────────────────────────────
  output$plot_student_eng <- renderPlot({
    d <- df_week()
    if (is.null(d)||nrow(d)==0) return(blank_plot(""))
    d %>% group_by(student_id) %>%
      summarise(eng=mean(score,na.rm=TRUE),tier=tier_label(mean(score,na.rm=TRUE)),.groups="drop") %>%
      slice_max(order_by=eng, n=25, with_ties=FALSE) %>%
      ggplot(aes(reorder(student_id,eng),eng*100,fill=tier))+geom_col(width=.7)+
      geom_text(aes(label=paste0(round(eng*100,1),"%")),hjust=-.1,size=3.2)+
      scale_fill_manual(values=c(High="#22c55e",Medium="#f59e0b",Low="#ef4444"))+
      coord_flip()+ylim(0,115)+labs(x=NULL,y="Engagement %",fill="Tier")+clear_theme(12)
  })
  
  output$plot_tier_pie <- renderPlot({
    d <- df_week()
    if (is.null(d)||nrow(d)==0) return(blank_plot(""))
    d %>% group_by(student_id) %>%
      summarise(tier=tier_label(mean(score,na.rm=TRUE)),.groups="drop") %>%
      count(tier) %>% mutate(pct=round(n/sum(n)*100)) %>%
      ggplot(aes("",n,fill=tier))+geom_col(width=1,colour="white")+
      geom_text(aes(label=paste0(tier,"\n",pct,"%")),position=position_stack(vjust=.5),size=4)+
      coord_polar("y")+
      scale_fill_manual(values=c(High="#22c55e",Medium="#f59e0b",Low="#ef4444"))+
      labs(fill=NULL)+theme_void(base_size=13)
  })
  
  output$plot_lecture_compare <- renderPlot({
    d <- df_doctor()
    if (is.null(d)||nrow(d)==0) return(blank_plot(""))
    d %>% group_by(lecture_id) %>% summarise(eng=mean(score,na.rm=TRUE)*100,.groups="drop") %>%
      mutate(subject=sub("([A-Za-z]+)[_\\-]?.*","\\1",lecture_id),
             week_num=as.integer(gsub(".*[Ww](\\d+).*","\\1",lecture_id))) %>%
      arrange(subject, week_num, lecture_id) %>%
      mutate(lecture_id=factor(lecture_id, levels=unique(lecture_id))) %>%
      ggplot(aes(lecture_id,eng,fill=eng))+geom_col(width=.6)+
      geom_text(aes(label=paste0(round(eng,1),"%")),vjust=-.4,size=3.5)+
      scale_fill_gradient(low="#ef4444",high="#22c55e",guide="none")+ylim(0,105)+
      labs(x="Lecture",y="Avg Engagement %")+clear_theme(12)+
      theme(axis.text.x=element_text(angle=30,hjust=1))
  })
  
  # ── EMOTION TAB ───────────────────────────────────────────
  output$plot_emotion_lecture <- renderPlot({
    d <- df_doctor()
    if (is.null(d)||nrow(d)==0) return(blank_plot(""))
    d %>% count(lecture_id,emotion) %>%
      ggplot(aes(lecture_id,n,fill=emotion))+geom_col(position="fill")+
      scale_fill_manual(values=EMOTION_COLOURS,na.value="grey70")+
      scale_y_continuous(labels=percent)+
      labs(x="Lecture",y="Proportion",fill="Emotion")+clear_theme(12)+
      theme(axis.text.x=element_text(angle=30,hjust=1))
  })
  
  output$plot_heatmap <- renderPlot({
    d <- df_week()
    if (is.null(d)||nrow(d)==0) return(blank_plot(""))
    d %>% count(student_id,emotion) %>% group_by(student_id) %>%
      mutate(pct=n/sum(n)*100) %>%
      ggplot(aes(emotion,student_id,fill=pct))+geom_tile(colour="white")+
      geom_text(aes(label=paste0(round(pct),"%")),size=3)+
      scale_fill_gradient(low="#f1f5f9",high="#3b82f6")+
      labs(x=NULL,y=NULL,fill="% time")+clear_theme(11)+
      theme(axis.text.x=element_text(angle=30,hjust=1))
  })
  
  output$plot_time_trend <- renderPlot({
    d <- df_week()
    if (is.null(d)||nrow(d)==0) return(blank_plot(""))
    d %>% mutate(window=floor_date(datetime,"2 minutes")) %>% count(window,emotion) %>%
      ggplot(aes(window,n,colour=emotion))+geom_line(linewidth=.9,alpha=.8)+
      scale_colour_manual(values=EMOTION_COLOURS,na.value="grey70")+
      labs(x="Time",y="Detections",colour="Emotion")+clear_theme(12)
  })
  
  student_summary <- reactive({
    sts <- students()
    if (is.null(sts)) return(NULL)
    d <- df_doctor()
    if (is.null(d)||nrow(d)==0) {
      return(sts %>% mutate(Engagement="0%", Tier="No Data",
                            Sessions=0L, Top_Emotion="No Data"))
    }
    d %>% group_by(student_id) %>%
      summarise(
        Engagement=paste0(round(mean(score,na.rm=TRUE)*100,1),"%"),
        Tier=tier_label(mean(score,na.rm=TRUE)),
        Sessions=length(unique(lecture_id)),
        Top_Emotion=tools::toTitleCase(names(sort(table(emotion),decreasing=TRUE))[1]),
        .groups="drop"
      ) %>%
      right_join(sts, by="student_id") %>%
      mutate(
        Engagement=coalesce(Engagement,"0%"),
        Tier=coalesce(Tier,"No Data"),
        Sessions=coalesce(Sessions,0L),
        Top_Emotion=coalesce(Top_Emotion,"No Data")
      )
  })
  
  filtered_student_summary <- reactive({
    sts <- students()
    if (is.null(sts)) return(NULL)
    d <- df_doctor()
    subj_filter <- input$search_subject %||% "All"
    week_filter <- input$search_week %||% "All"
    
    if (!is.null(d) && nrow(d) > 0) {
      if (subj_filter != "All") d <- d %>% filter(subject == subj_filter)
      if (week_filter != "All") d <- d %>% filter(lecture_id == week_filter)
    }
    
    if (is.null(d) || nrow(d) == 0) {
      return(sts %>% mutate(Engagement="0%", Tier="No Data",
                            Sessions=0L, Top_Emotion="No Data"))
    }
    
    d %>% group_by(student_id) %>%
      summarise(
        Engagement=paste0(round(mean(score,na.rm=TRUE)*100,1),"%"),
        Tier=tier_label(mean(score,na.rm=TRUE)),
        Sessions=length(unique(lecture_id)),
        Top_Emotion=tools::toTitleCase(names(sort(table(emotion),decreasing=TRUE))[1]),
        .groups="drop"
      ) %>%
      right_join(sts, by="student_id") %>%
      mutate(
        Engagement=coalesce(Engagement,"0%"),
        Tier=coalesce(Tier,"No Data"),
        Sessions=coalesce(Sessions,0L),
        Top_Emotion=coalesce(Top_Emotion,"No Data")
      )
  })
  
  # ── ATTENDANCE TAB ────────────────────────────────────────
  attend_tbl <- reactive({
    d <- df_week(); stus <- students()
    if (is.null(d)||nrow(d)==0) return(NULL)
    tbl <- d %>% group_by(student_id) %>%
      summarise(
        First_Seen      = format(min(datetime),"%H:%M:%S"),
        Last_Seen       = format(max(datetime),"%H:%M:%S"),
        Minutes_Present = round(as.numeric(difftime(max(datetime),min(datetime),units="mins")),1),
        Records     = n(),
        Top_Emotion = names(sort(table(emotion),decreasing=TRUE))[1],
        Engagement  = paste0(round(mean(score,na.rm=TRUE)*100,1),"%"),
        Status      = ifelse(
          as.numeric(difftime(max(datetime),min(datetime),units="mins"))>=ATTENDANCE_MIN_MINUTES,
          "Present","Absent"),
        .groups="drop"
      )
    if (!is.null(stus))
      tbl <- tbl %>% left_join(stus %>% select(student_id,student_name),by="student_id")
    tbl %>% select(student_id,any_of("student_name"),
                   First_Seen,Last_Seen,Minutes_Present,Records,Top_Emotion,Engagement,Status)
  })
  
  # Auto-sync camera-detected attendance into manual_attendance checkboxes
  observe({
    tbl  <- attend_tbl()
    sts  <- students()
    if (is.null(tbl) || is.null(sts) || nrow(sts)==0) return()
    current <- manual_attendance()
    if (length(current)==0) return()
    present_ids <- tbl$student_id[tbl$Status=="Present"]
    updated <- current
    for (sid in present_ids) {
      if (sid %in% names(updated)) updated[sid] <- TRUE
    }
    if (!identical(updated, current)) {
      manual_attendance(updated)
      attendance_dirty(TRUE)
    }
  })
  
  output$vb_present <- renderUI({
    st <- manual_attendance()
    tags$div(class="kpi-val",style="color:#22c55e",sum(st, na.rm=TRUE))
  })
  output$vb_absent <- renderUI({
    st <- manual_attendance()
    tags$div(class="kpi-val",style="color:#ef4444",length(st)-sum(st, na.rm=TRUE))
  })
  output$vb_rate <- renderUI({
    st <- manual_attendance()
    r <- if(length(st)>0) paste0(round(sum(st,na.rm=TRUE)/length(st)*100,1),"%") else "0%"
    tags$div(class="kpi-val",r)
  })
  output$vb_avg_eng <- renderUI({
    d <- df_week()
    s <- if(!is.null(d)&&nrow(d)>0) paste0(round(mean(d$score,na.rm=TRUE)*100,1),"%") else "0%"
    tags$div(class="kpi-val",style="color:#059669",s)
  })
  output$attendance_save_status <- renderUI({
    subject <- attendance_subject()
    lecture <- attendance_lecture()
    label <- paste0("Course: ", subject, " | Week: ", lecture)
    if (attendance_dirty()) {
      tags$span(style="color:#b45309;font-weight:600;", paste(label, "| Unsaved changes"))
    } else {
      tags$span(style="color:#64748b;", label)
    }
  })
  
  output$manual_attendance_cards <- renderUI({
    sts <- students()
    if (is.null(sts)||nrow(sts)==0)
      return(tags$p(style="color:#94a3b8","No students found."))
    state <- manual_attendance()
    cards <- lapply(seq_len(nrow(sts)), function(i) {
      sid <- sts$student_id[i]
      present <- isTRUE(unname(state[sid]))
      tags$div(class="student-card",
               tags$img(src=sts$photo_src[i], class="student-photo",
                        onerror=paste0("this.onerror=null;this.src='", PHOTO_PLACEHOLDER_SRC, "';")),
               tags$div(class="student-card-body",
                        tags$div(class="student-card-name", sts$student_name[i]),
                        tags$div(class="student-card-id", paste0("ID: ", sid)),
                        actionButton(
                          inputId=paste0("attend_", sid),
                          label=HTML("&#10003;"),
                          class=paste("attend-check", if(present) "present" else "")
                        )
               )
      )
    })
    div(class="student-card-grid", cards)
  })
  
  observeEvent(students(), {
    sts <- students()
    if (is.null(sts)) return()
    lapply(sts$student_id, function(sid) {
      observeEvent(input[[paste0("attend_", sid)]], {
        current <- manual_attendance()
        new_value <- !isTRUE(unname(current[sid]))
        current[sid] <- new_value
        manual_attendance(current)
        attendance_dirty(TRUE)
      }, ignoreInit=TRUE)
    })
  }, ignoreNULL=FALSE)
  
  observeEvent(input$btn_save_attendance, {
    sts <- students()
    if (is.null(sts)||nrow(sts)==0) {
      showNotification("No students to save.", type="warning", duration=3)
      return()
    }
    di <- doctor_info()
    count <- save_manual_attendance(
      attendance_subject(),
      attendance_lecture(),
      manual_attendance(),
      sts,
      if(!is.null(di)) di$name else "unknown"
    )
    attendance_dirty(FALSE)
    showNotification(paste0("Saved attendance for ", count, " students."), type="message", duration=3)
  })
  
  output$tbl_attendance <- renderDT({
    t <- attend_tbl()
    if (is.null(t)) return(datatable(data.frame()))
    t %>% mutate(Status=ifelse(Status=="Present",
                               '<span style="color:#22c55e;font-weight:bold">Present</span>',
                               '<span style="color:#ef4444;font-weight:bold">Absent</span>')) %>%
      datatable(escape=FALSE,
                editable=list(target="cell",disable=list(columns=c(0,1,2,3,4,5,6,7))),
                options=list(pageLength=20,scrollX=TRUE,dom="Bfrtip"),rownames=FALSE)
  })
  
  observeEvent(input$tbl_attendance_cell_edit, {
    info <- input$tbl_attendance_cell_edit; di <- doctor_info(); t <- attend_tbl()
    if (is.null(t)||is.null(info)) return()
    row_idx <- info$row
    if (row_idx<1||row_idx>nrow(t)) return()
    sid <- t$student_id[row_idx]; lid <- input$sel_week %||% "unknown"
    save_edit(sid,lid,"attendance",as.character(info$value),as.character(info$value),
              if(!is.null(di)) di$name else "unknown")
    showNotification(paste0("Edit saved for ",sid),type="message",duration=2)
  })
  
  # ── CLUSTERING ────────────────────────────────────────────
  cluster_result <- eventReactive(input$btn_cluster, {
    d <- df_doctor()
    if (is.null(d)||nrow(d)==0) return(list(error="No data available."))
    by <- input$cluster_by; id_col <- if(by=="student") "student_id" else "lecture_id"; k <- input$k_val
    counts <- d %>% rename(grp=!!sym(id_col)) %>% count(grp,emotion)
    wide   <- counts %>% pivot_wider(names_from=emotion,values_from=n,values_fill=0)
    for (em in ALL_EMOTIONS) if(!em %in% names(wide)) wide[[em]] <- 0L
    eng  <- d %>% rename(grp=!!sym(id_col)) %>% group_by(grp) %>%
      summarise(engagement=mean(score,na.rm=TRUE),.groups="drop")
    wide <- left_join(wide,eng,by="grp")
    tot  <- rowSums(wide[,ALL_EMOTIONS],na.rm=TRUE); tot[tot==0] <- 1
    wide[,ALL_EMOTIONS] <- wide[,ALL_EMOTIONS]/tot
    if (nrow(wide)<2) return(list(error="Need at least 2 groups."))
    k_act <- min(k,nrow(wide))
    mat   <- as.matrix(wide[,ALL_EMOTIONS]); mat[is.nan(mat)] <- 0; mat[is.na(mat)] <- 0
    if(all(mat==0)) return(list(error="Not enough data."))
    set.seed(42); km <- kmeans(mat,centers=k_act,nstart=25)
    wide$Cluster <- factor(km$cluster); wide$Label <- as.character(wide$grp)
    pca <- prcomp(mat,scale.=FALSE); wide$PC1 <- pca$x[,1]
    wide$PC2 <- if(ncol(pca$x)>=2) pca$x[,2] else rep(0,nrow(wide))
    list(data=wide,error=NULL,by=by,k=k_act)
  })
  
  output$plot_cluster <- renderPlot({
    res <- cluster_result()
    if (is.null(res)) return(blank_plot("Press Run Clustering"))
    if (!is.null(res$error))
      return(ggplot()+annotate("text",x=.5,y=.5,label=as.character(res$error),
                               size=4.5,colour="#dc2626")+theme_void())
    ggplot(res$data,aes(PC1,PC2,colour=Cluster,label=Label))+
      geom_point(size=5,alpha=.85)+geom_text_repel(size=4,max.overlaps=20,fontface="bold")+
      scale_colour_brewer(palette="Set2")+
      labs(title=paste0("K-means — ",res$by,"s  (k=",res$k,")"),
           subtitle="Axes = PCA of emotion proportions",colour="Cluster")+
      theme_minimal(base_size=13)+theme(plot.title=element_text(face="bold"))
  })
  
  output$tbl_cluster <- renderDT({
    res <- cluster_result()
    if (is.null(res)||!is.null(res$error))
      return(datatable(data.frame(Message="Run clustering to see results")))
    res$data %>% select(Label,Cluster,engagement,any_of(ALL_EMOTIONS)) %>%
      mutate(engagement=paste0(round(engagement*100,1),"%"),
             across(any_of(ALL_EMOTIONS),~paste0(round(.x*100,1),"%"))) %>%
      rename(Name=Label) %>% datatable(options=list(pageLength=10,scrollX=TRUE),rownames=FALSE)
  })
  
  # ── LONG-TERM ─────────────────────────────────────────────
  lect_order <- reactive({
    d <- df_doctor(); if (is.null(d)) return(NULL)
    d %>% group_by(lecture_id) %>% summarise(first=min(datetime),.groups="drop") %>%
      arrange(first) %>% mutate(lect_num=row_number())
  })
  
  output$plot_lt_engagement <- renderPlot({
    d <- df_doctor(); lo <- lect_order()
    if (is.null(d)||nrow(d)==0) return(blank_plot("No data"))
    d2 <- d %>% left_join(lo,by="lecture_id") %>%
      group_by(lect_num,lecture_id) %>%
      summarise(eng=mean(score,na.rm=TRUE)*100,sd=sd(score,na.rm=TRUE)*100,.groups="drop")
    ggplot(d2,aes(lect_num,eng))+
      geom_ribbon(aes(ymin=pmax(eng-sd,0),ymax=pmin(eng+sd,100)),fill="#3b82f6",alpha=.15)+
      geom_line(colour="#3b82f6",linewidth=1.3)+geom_point(colour="#3b82f6",size=3)+
      geom_text(aes(label=lecture_id),vjust=-1.2,size=3.2,colour="#1e40af")+
      geom_hline(yintercept=c(40,65),linetype="dashed",colour=c("#ef4444","#22c55e"),alpha=.5)+
      ylim(0,115)+labs(x="Lecture (chronological)",y="Avg Engagement %",
                       title="Semester engagement trend")+clear_theme(13)
  })
  
  output$plot_lt_emotion <- renderPlot({
    d <- df_doctor(); lo <- lect_order()
    if (is.null(d)||nrow(d)==0) return(blank_plot(""))
    d %>% left_join(lo,by="lecture_id") %>% count(lect_num,lecture_id,emotion) %>%
      group_by(lect_num) %>% mutate(pct=n/sum(n)) %>%
      ggplot(aes(factor(lect_num),pct,fill=emotion))+geom_col()+
      scale_x_discrete(labels=function(x) lo$lecture_id[as.integer(x)])+
      scale_fill_manual(values=EMOTION_COLOURS,na.value="grey70")+
      scale_y_continuous(labels=percent)+labs(x="Lecture",y="Proportion",fill="Emotion")+
      clear_theme(12)+theme(axis.text.x=element_text(angle=30,hjust=1))
  })
  
  observe({
    d <- df_doctor(); if (is.null(d)) return()
    studs <- sort(unique(d$student_id)); cur <- isolate(input$lt_student)
    updateSelectInput(session,"lt_student",choices=studs,
                      selected=if(!is.null(cur)&&cur %in% studs) cur else studs[1])
  })
  
  output$plot_lt_student <- renderPlot({
    d <- df_doctor(); lo <- lect_order(); st <- input$lt_student
    if (is.null(d)||is.null(st)) return(blank_plot("Select a student"))
    d %>% filter(student_id==st) %>% left_join(lo,by="lecture_id") %>%
      group_by(lect_num,lecture_id) %>% summarise(eng=mean(score,na.rm=TRUE)*100,.groups="drop") %>%
      ggplot(aes(lect_num,eng))+geom_line(colour="#8b5cf6",linewidth=1.2)+
      geom_point(colour="#8b5cf6",size=3)+
      geom_text(aes(label=lecture_id),vjust=-1.2,size=3,colour="#6d28d9")+
      ylim(0,115)+labs(x="Lecture",y="Engagement %",title=paste0(st," engagement history"))+
      theme_minimal(base_size=12)
  })
  
  # ── STUDENTS TAB ──────────────────────────────────────────
  output$student_cards <- renderUI({
    sts <- filtered_student_summary()
    if (is.null(sts)||nrow(sts)==0)
      return(tags$p(style="color:#94a3b8","students.csv not found"))
    sid_filter <- search_value()
    subj_filter <- input$search_subject %||% "All"
    week_filter <- input$search_week    %||% "All"
    if (nchar(sid_filter)>0) {
      sts <- sts %>% filter(grepl(sid_filter,student_id,ignore.case=TRUE,fixed=TRUE)|
                              grepl(sid_filter,student_name,ignore.case=TRUE,fixed=TRUE))
    }
    if (nrow(sts)==0)
      return(tags$p(style="color:#94a3b8","No students match the current filters."))
    cards <- lapply(seq_len(nrow(sts)), function(i) {
      tags$div(class="student-card",
               tags$img(src=sts$photo_src[i], class="student-photo",
                        onerror=paste0("this.onerror=null;this.src='", PHOTO_PLACEHOLDER_SRC, "';")),
               tags$div(class="student-card-body",
                        tags$div(class="student-card-name", sts$student_name[i]),
                        tags$div(class="student-card-id", paste0("ID: ", sts$student_id[i])),
                        tags$div(class="student-card-meta",
                                 tags$span(paste0("Engagement: ", sts$Engagement[i])),
                                 tags$span(paste0("Tier: ", sts$Tier[i])),
                                 tags$span(paste0("Top Emotion: ", sts$Top_Emotion[i])),
                                 tags$span(paste0("Sessions: ", sts$Sessions[i]))
                        )
               )
      )
    })
    div(class="student-card-grid", cards)
  })
  
  output$tbl_students <- renderDT({
    sts <- filtered_student_summary()
    if (is.null(sts)) return(datatable(data.frame(Message="students.csv not found")))
    sid_filter <- search_value()
    if (nchar(sid_filter)>0)
      sts <- sts %>% filter(grepl(sid_filter,student_id,ignore.case=TRUE,fixed=TRUE)|
                              grepl(sid_filter,student_name,ignore.case=TRUE,fixed=TRUE))
    sts %>% select(-photo_link) %>%
      datatable(options=list(pageLength=20,scrollX=TRUE),rownames=FALSE,selection="single")
  })
  
  observe({
    d <- df_doctor()
    di <- doctor_info()
    sts <- students()
    search_choices <- student_search_choices(sts)
    cur_student <- isolate(input$search_student)
    subjs <- doctor_subject_choices(di)
    cur_subject <- input$search_subject
    selected_subject <- if (!is.null(cur_subject) && cur_subject %in% c("All", subjs)) cur_subject else "All"
    week_choices <- if (selected_subject != "All") {
      subject_week_choices(selected_subject)
    } else {
      all_subject_week_choices(subjs)
    }
    if (!is.null(d) && nrow(d)>0) week_choices <- unique(c(week_choices, d$lecture_id))
    cur_week <- isolate(input$search_week)
    updateSelectizeInput(
      session,
      "search_student",
      choices=c("", search_choices),
      selected=if(!is.null(cur_student)&&length(cur_student)>0) cur_student[1] else "",
      server=TRUE
    )
    updateSelectInput(session,"search_subject",
                      choices=c("All",subjs),
                      selected=selected_subject)
    updateSelectInput(session,"search_week",
                      choices=c("All",week_choices),
                      selected=if(!is.null(cur_week)&&cur_week %in% c("All",week_choices)) cur_week else "All")
  })
  
  output$student_detail <- renderUI({
    sel_rows <- input$tbl_students_rows_selected
    if (is.null(sel_rows)||length(sel_rows)==0) return(NULL)
    sts <- filtered_student_summary(); d <- df_doctor(); if (is.null(sts)) return(NULL)
    sid_filter <- search_value()
    if (nchar(sid_filter)>0)
      sts <- sts %>% filter(grepl(sid_filter,student_id,ignore.case=TRUE,fixed=TRUE)|
                              grepl(sid_filter,student_name,ignore.case=TRUE,fixed=TRUE))
    sid <- sts$student_id[sel_rows]; sname <- sts$student_name[sel_rows]
    if (is.null(d)||nrow(d)==0) return(tags$p("No emotion data for this student."))
    sd <- d %>% filter(student_id==sid)
    if (nrow(sd)==0) return(tags$p("No emotion data for this student yet."))
    eng  <- round(mean(sd$score,na.rm=TRUE)*100,1)
    tier <- tier_label(mean(sd$score,na.rm=TRUE))
    top  <- names(sort(table(sd$emotion),decreasing=TRUE))[1]
    tagList(
      tags$p(tags$b("Name: "),sname," | ",tags$b("ID: "),sid),
      tags$p(tags$b("Overall Engagement: "),paste0(eng,"%"),
             " | ",tags$b("Tier: "),tier," | ",tags$b("Top Emotion: "),tools::toTitleCase(top)),
      tags$p(tags$b("Sessions attended: "),length(unique(sd$lecture_id)))
    )
  })
  
  # ── EDIT HISTORY ──────────────────────────────────────────
  output$tbl_edits <- renderDT({
    edits <- load_edits()
    if (is.null(edits)||nrow(edits)==0)
      return(datatable(data.frame(Message="No edits recorded yet")))
    edits %>% arrange(desc(timestamp)) %>%
      datatable(options=list(pageLength=20,scrollX=TRUE),rownames=FALSE)
  })
  
  # ── REPORT ────────────────────────────────────────────────
  observeEvent(input$btn_report, {
    report_cache(generate_report(
      df_doctor(),students(),input$report_lecture %||% "All",
      if(!is.null(doctor_info())) doctor_info()$name else "Unknown"))
  })
  output$report_text <- renderText({ report_cache() })
  output$btn_dl_report <- downloadHandler(
    filename=function() paste0("emotion_report_",Sys.Date(),".txt"),
    content =function(file) writeLines(report_cache(),file)
  )
  output$btn_dl_csv <- downloadHandler(
    filename=function() paste0("emotion_data_",Sys.Date(),".csv"),
    content =function(file) {
      d <- df_doctor()
      if(!is.null(d))
        write_csv(d %>% select(-any_of(c("datetime","tier","date","subject","week"))),file)
    }
  )
  
  # ── RAW DATA ──────────────────────────────────────────────
  output$tbl_raw <- renderDT({
    d <- df_doctor()
    if (is.null(d)) return(datatable(data.frame(message="No data")))
    d %>% select(-any_of(c("datetime","tier","date"))) %>% arrange(desc(time)) %>%
      datatable(options=list(pageLength=20,scrollX=TRUE),rownames=FALSE)
  })
}

shinyApp(ui, server)

