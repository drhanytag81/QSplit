# ============================================================================
#  QSplit  ·  واجهة Shiny  —  نسخة v2 (بتشخيص)
#  تقسيم ملف واحد لملفات كتير حسب عمود أو أكتر — بنفس منطق دالة QSplit:
#     split(dt, dt[, ..col], drop = TRUE)  +  gsub  +  qs2 / arrow / fwrite / openxlsx
#
#  التشغيل:
#    1) افتح الملف ده في RStudio
#    2) دوس "Run App"  (أو اكتب في الكونسول: shiny::runApp("app.R"))
#
#  التسطيب مرة واحدة:
#    install.packages(c("shiny","data.table","qs2","arrow","openxlsx","readxl","zip"))
#
#  الجديد في النسخة دي (كل مشكلة بقت بتقول اسمها):
#    - سجل تشخيص على الشاشة (تحت) + نفس السطور في الكونسول بـ [QSplit]
#    - شريط حالة فوق: متصل / مش متصل، آخر إشارة من المتصفح
#    - تنبيه أحمر لو جافاسكريبت الصفحة نفسها مش محمّل
#    - بديل للرفع: اقرا الملف من مساره على الجهاز (بدون رفع خالص)
#    - زر "ملف تجريبي" يختبر السيرفر بدون أي رفع
#    - كل خطأ بيظهر في الواجهة، مفيش خطأ بيتبلع
# ============================================================================

## ---- 0) إعدادات لازم تتظبط قبل أي حاجة -------------------------------------
# الملفات الكبيرة: نرفع سقف الرفع لـ 500 ميجا (الافتراضي 5 ميجا بس)
options(shiny.maxRequestSize = 500 * 1024^2)

## ---- 1) الباكدجات ----------------------------------------------------------
if (!requireNamespace("shiny", quietly = TRUE)) {
  stop('shiny مش مسطّب. اعمل: install.packages("shiny")', call. = FALSE)
}
suppressPackageStartupMessages(library(shiny))

has <- function(p) isTRUE(requireNamespace(p, quietly = TRUE))

# كل صيغة ليها الباكدج بتاعها
PKG_FOR <- c(qs2 = "qs2", parquet = "arrow", csv = "data.table",
             xlsx = "openxlsx", zip = "zip")

OPTIONAL_PKGS <- c("data.table", "qs2", "arrow", "openxlsx", "readxl", "zip")

missing_pkgs <- OPTIONAL_PKGS[!vapply(OPTIONAL_PKGS, has, logical(1))]

# رسالة تسطيب جاهزة
install_line <- function(pkgs) {
  pkgs <- unique(pkgs)
  sprintf('install.packages(c(%s))', paste0('"', pkgs, '"', collapse = ", "))
}

## ---- 2) دوال مساعدة -------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0 || !nzchar(as.character(a)[1])) b else a

# اسم نضيف للجزء: أي حاجة مش حرف أو رقم تتحول _
# (make.unique عشان لو اسمين اتشابهوا بعد التنضيف ميحصلش استبدال لبعض)
clean_name <- function(x) {
  x <- gsub("[^A-Za-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  x[!nzchar(x)] <- "part"
  make.unique(x, sep = "_")
}

# تنضيف البادئة اللي هتتكتب قبل اسم كل ملف
clean_prefix <- function(x) {
  x <- gsub("[^A-Za-z0-9_-]+", "_", trimws(x %||% ""))
  x <- gsub("^_+|_+$", "", x)
  if (!nzchar(x)) x <- "QSplit"
  x
}

fmt_size <- function(b) {
  if (is.na(b)) return("؟")
  if (b >= 1024^2) paste0(round(b / 1024^2, 1), " ميجا") else paste0(max(1, round(b / 1024)), " كيلو")
}

# shiny بيحفظ الملف المرفوع بدون امتداد، و readxl بيعتمد على الامتداد —
# فنعمل نسخة بالامتداد الصح في مجلد مؤقت (وبنقول بوضوح لو النسخة فشلت)
with_ext <- function(path, name) {
  ext <- tolower(tools::file_ext(name))
  if (nzchar(ext) && tolower(tools::file_ext(path)) != ext) {
    p2 <- tempfile(pattern = "qsplit_upload_", fileext = paste0(".", ext))
    if (!isTRUE(file.copy(path, p2, overwrite = TRUE))) {
      stop("مش قادر أعمل نسخة من الملف في المجلد المؤقت (", p2,
           ") — يمكن صلاحيات المجلد أو الأنتی فيرس.", call. = FALSE)
    }
    path <- p2
  }
  path
}

# قراءة أي صيغة -> data.table
read_any <- function(path, name, logfun = function(...) NULL) {
  ext <- tolower(tools::file_ext(name))
  path <- with_ext(path, name)
  logfun("الامتداد: ", if (nzchar(ext)) paste0(".", ext) else "(مفيش امتداد)")

  if (ext %in% c("csv", "txt")) {
    if (!has("data.table")) stop('data.table مش مسطّب — مش قادر أقرا csv. اعمل: install.packages("data.table")', call. = FALSE)
    data.table::fread(path)

  } else if (ext %in% c("xlsx", "xls")) {
    if (!has("readxl")) stop('readxl مش مسطّب — مش قادر أقرا xlsx. اعمل: install.packages("readxl")', call. = FALSE)
    sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) character(0))
    if (length(sheets)) {
      logfun("الشيتات: ", paste(sheets, collapse = " · "), "  |  بنقرا: ", sheets[1])
    }
    d <- readxl::read_excel(path)
    logfun("readxl قرا: ", nrow(d), " صف x ", ncol(d), " عمود")
    data.table::as.data.table(d)

  } else if (ext == "qs2") {
    if (!has("qs2")) stop('qs2 مش مسطّب — مش قادر أقرا qs2. اعمل: install.packages("qs2")', call. = FALSE)
    obj <- qs2::qs_read(path)
    logfun("محتوى qs2 نوعه: ", paste(class(obj), collapse = "/"))
    data.table::as.data.table(obj)

  } else if (ext == "parquet") {
    if (!has("arrow")) stop('arrow مش مسطّب — مش قادر أقرا parquet. اعمل: install.packages("arrow")', call. = FALSE)
    data.table::as.data.table(arrow::read_parquet(path))

  } else {
    stop("صيغة مش مدعومة: .", ext, "  —  المدعوم: csv / xlsx / xls / qs2 / parquet", call. = FALSE)
  }
}

# حفظ جزء واحد بكل الصيغ المختارة — نفس جسم دالة QSplit
write_part <- function(x, base, formats, dir, logfun = function(...) NULL) {
  out <- character(0)
  if ("qs2" %in% formats) {
    f <- file.path(dir, paste0(base, ".qs2"))
    qs2::qs_save(x, f)
    out <- c(out, f)
  }
  if ("parquet" %in% formats) {
    f <- file.path(dir, paste0(base, ".parquet"))
    arrow::write_parquet(x, f)
    out <- c(out, f)
  }
  if ("csv" %in% formats) {
    f <- file.path(dir, paste0(base, ".csv"))
    data.table::fwrite(x, f)
    out <- c(out, f)
  }
  if ("xlsx" %in% formats) {
    f <- file.path(dir, paste0(base, ".xlsx"))
    openxlsx::write.xlsx(x, f)
    out <- c(out, f)
  }
  out
}

# ZIP للملفات الناتجة — بثلاث طرق لحد ما واحدة تنجح
make_zip <- function(dir, files, zipfile, logfun = function(...) NULL) {
  rel <- basename(files)
  if (has("zip")) {
    ok <- tryCatch({
      if (exists("zipr", where = asNamespace("zip"), inherits = FALSE)) {
        zip::zipr(zipfile = zipfile, files = file.path(dir, rel))
      } else {
        zip::zip(zipfile = zipfile, files = rel, root = dir, mode = "cherry-pick")
      }
      file.exists(zipfile)
    }, error = function(e) { logfun("zip::zipr فشل: ", conditionMessage(e)); FALSE })
    if (isTRUE(ok)) return(TRUE)
  }
  ok <- tryCatch({
    old <- setwd(dir)
    on.exit(setwd(old), add = TRUE)
    utils::zip(zipfile = zipfile, files = rel, flags = "-j")
    file.exists(zipfile)
  }, error = function(e) { logfun("utils::zip فشل: ", conditionMessage(e)); FALSE })
  isTRUE(ok)
}

## ---- 3) جافاسكريبت التشخيص -------------------------------------------------
# وظيفته: (1) يقول لو jQuery/Shiny مش محمّلين، (2) يبعت نبضة كل 5 ثواني
# عشان نعرف المتصفح متصل ولا لأ، (3) يقول للخادم إن المتصفح شاف الملف
# بمجرد اختياره — قبل الرفع — فنبني عارفين الرفع نفسه نجح ولا لأ.
js <- '
(function(){
  function banner(txt){
    var d = document.getElementById("jsfail");
    if (!d) return;
    d.style.display = "block";
    d.innerHTML = txt;
  }
  setTimeout(function(){
    if (typeof window.jQuery === "undefined") {
      banner("<b>جافاسكريبت الصفحة مش محمّل (jQuery).</b> " +
             "معناها: الملف اللي بتختاره مش هيتبعت للبرنامج خالص، ومش هيظهر اي خطأ في كونسول R. " +
             "الحل: اعمل Ctrl+F5 في المتصفح، اقفل اي مانع اعلانات او انتي فيرس بيعترض، " +
             "ولو لسه: اقفل RStudio وافتحه واعمل install.packages(shiny) من جديد.");
      return;
    }
    if (typeof window.Shiny === "undefined") {
      banner("<b>ملفات shiny نفسها مش محمّلة في الصفحة.</b> " +
             "نفس الحل: Ctrl+F5 ثم اعادة تسطيب الباكدج shiny.");
    }
  }, 5000);

  var n = 0;
  setInterval(function(){
    if (window.Shiny && window.Shiny.setInputValue) {
      n = n + 1;
      Shiny.setInputValue("hb", {n: n, ts: Date.now()}, {priority: "event"});
    }
  }, 5000);

  // shiny بيكتب "Upload complete" / "Upload failed" بالإنجليزي — بنعرّبها
  // عشان لو الرفع نفسه فشل، تبقى واضحة مش سطر إنجليزي صغير
  function tr(){
    var els = document.querySelectorAll(".shiny-file-input-progress .label, .shiny-file-input-progress label, .progress-bar");
    for (var i = 0; i < els.length; i++) {
      var t = els[i].textContent;
      if (t === "Upload complete") els[i].textContent = "تم رفع الملف ✔";
      else if (t === "error" || (t && t.indexOf("Upload failed") === 0))
        els[i].textContent = "فشل رفع الملف ✖ — استخدم خانة المسار تحت";
    }
  }
  setInterval(tr, 700);

  document.addEventListener("change", function(e){
    var t = e.target;
    if (t && t.tagName === "INPUT" && t.type === "file") {
      var f = (t.files && t.files[0]) ? t.files[0] : null;
      if (window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue("file_picked",
          {name: f ? f.name : "", size: f ? f.size : 0, ts: Date.now()},
          {priority: "event"});
      }
    }
  }, true);
})();
'

## ---- 4) الواجهة -----------------------------------------------------------

css <- "
:root { --navy:#0B2545; --navy2:#16375E; --gold:#C9A227; --muted:#6B7A90; }
body { background:#F5F7FA; color:#0B2545; direction:rtl;
       font-family:'Segoe UI',Tahoma,Arial,sans-serif; }
html, body { overflow-x:hidden; }
.container-fluid { max-width:1180px; }
.qs-head { background:linear-gradient(135deg,#0B2545,#16375E); color:#fff;
           border-radius:16px; padding:22px 26px; margin:14px 0 12px;
           border-bottom:5px solid #C9A227; }
.qs-head h1 { margin:0; font-size:30px; font-weight:800; letter-spacing:.5px; }
.qs-head h1 small { color:#C9A227; font-size:15px; font-weight:600; margin-right:10px; }
.qs-head p { margin:8px 0 0; color:#D7E0EC; font-size:14px; }
.qs-status { background:#fff; border:1px solid #E2E7EF; border-radius:10px;
             padding:8px 14px; margin:0 0 14px; font-size:13px; color:#6B7A90; }
.qs-status .dot { display:inline-block; width:9px; height:9px; border-radius:50%;
                  background:#C9A227; margin-left:7px; vertical-align:middle; }
.qs-status .dot.ok { background:#2E9E5B; }
.qs-status .dot.bad { background:#C0392B; }
.qs-status .sep { color:#C7D0DC; margin:0 8px; }
#jsfail { display:none; margin-bottom:14px; font-size:14px; line-height:1.8; }
.qs-card { background:#fff; border:1px solid #E2E7EF; border-radius:14px;
           padding:18px 20px; margin-bottom:16px; box-shadow:0 1px 3px rgba(11,37,69,.06); }
.qs-card > h4 { margin:0 0 14px; font-size:15px; font-weight:700; color:#0B2545;
                border-right:4px solid #C9A227; padding-right:10px; }
.qs-card .form-group { margin-bottom:14px; }
.btn-qs { background:#0B2545; color:#fff; border:0; border-radius:10px;
          padding:12px 20px; font-size:16px; font-weight:700; width:100%; }
.btn-qs:hover, .btn-qs:focus { background:#C9A227; color:#0B2545; }
.btn-soft { background:#EEF2F7; color:#0B2545; border:1px solid #DCE3EC;
            border-radius:9px; padding:9px 14px; font-size:14px; font-weight:600; }
.btn-soft:hover { background:#E1E8F1; color:#0B2545; }
.stat { text-align:center; padding:8px 4px; }
.stat .v { font-size:44px; font-weight:800; color:#0B2545; line-height:1.05; }
.stat .v.gold { color:#C9A227; }
.stat .k { color:#6B7A90; font-size:13px; margin-top:2px; }
.qs-empty { color:#6B7A90; text-align:center; padding:26px 10px; font-size:14px; }
.qs-note { color:#6B7A90; font-size:12.5px; margin-top:8px; line-height:1.7; }
code { direction:ltr; unicode-bidi:embed; }
.qs-note code { color:#0B2545; background:#EEF2F7; padding:1px 5px; border-radius:5px; }
.badge-soft { display:inline-block; background:#EEF2F7; color:#0B2545;
              border-radius:8px; padding:3px 9px; font-size:12.5px; margin:2px 0 2px 6px; }
.form-control, .selectize-input { border-radius:9px !important; }
#download { background:#fff; color:#0B2545; border:2px solid #C9A227; border-radius:10px;
            padding:11px 18px; font-weight:700; width:100%; }
#download:hover { background:#C9A227; color:#0B2545; }
table.table { font-size:13px; }
.shiny-input-checkboxgroup .checkbox { margin-top:4px; margin-bottom:4px; }
.shiny-options-group .checkbox { position:relative; padding:0 24px 0 0; }
.shiny-options-group .checkbox label { padding:0; }
.shiny-options-group .checkbox input[type=checkbox] { position:absolute; right:0; left:auto; top:3px; margin:0; }
.qs-log { background:#fff; border:1px solid #E2E7EF; border-radius:14px; padding:14px 18px; margin-bottom:24px; }
.qs-log h4 { margin:0 0 10px; font-size:14px; font-weight:700; color:#0B2545;
             border-right:4px solid #C9A227; padding-right:10px; }
#path_in, #prefix { direction:ltr; text-align:left; }
.qs-log pre { direction:ltr; text-align:left; background:#0B2545; color:#E6EDF6;
              border-radius:10px; padding:12px; font-size:11.5px; line-height:1.65;
              max-height:240px; overflow:auto; white-space:pre-wrap; margin:0; }
"

ui <- fluidPage(
  tags$head(tags$style(HTML(css)), tags$title("QSplit"), tags$script(HTML(js))),

  div(class = "qs-head",
      h1("QSplit", tags$small("قسّم ملف · بأي صيغة · بسرعة")),
      p("نفس الفنكشن بتاعتك: split() + تنضيف الأسامي + qs2 / parquet / csv / xlsx،
         والناتج ZIP واحد.")),

  # لو جافاسكريبت الصفحة مش محمّل — البانر ده بيظهر من غير R خالص
  div(id = "jsfail", class = "alert alert-danger"),

  uiOutput("status"),

  # تنبيه لو باكدج ناقص
  if (length(missing_pkgs)) {
    div(class = "alert alert-warning",
        HTML(sprintf(
          "باكدجات ناقصة على الجهاز: <b>%s</b><br>سطّبها بسطر واحد:<br><code>%s</code><br>
           <span style='font-size:12.5px'>مش لازم تسطّبهم كلهم: الملف بيفتح بردو، والصيغ الناقصة بس
           هي اللي مش هتشتغل (مكتوب جنبها «مش مسطّب»).</span>",
          paste(missing_pkgs, collapse = " , "),
          install_line(missing_pkgs)
        )))
  },

  fluidRow(
    column(4,
      div(class = "qs-card",
          h4("١ · الملف"),
          fileInput("file", NULL,
                    buttonLabel = "اختار ملف",
                    placeholder = "مفيش ملف مختار",
                    accept = c(".csv", ".xlsx", ".xls", ".qs2", ".parquet")),
          uiOutput("file_info"),
          tags$hr(),
          div(class = "qs-note", "لو الرفع نفسه مش شغال عندك، اقرا الملف من مساره على الجهاز:"),
          textInput("path_in", NULL,
                    placeholder = "C:/Users/Hany.Tageldeen/Downloads/OVER.qs2"),
          actionButton("path_go", "اقرا من المسار", class = "btn-soft"),
          tags$div(style = "margin-top:10px;",
                   actionButton("demo", "جرّب بملف تجريبي (بدون رفع)", class = "btn-soft")),
          div(class = "qs-note", "الزرار ده بيحمّل جدول جاهز جوه البرنامج — لو ظهرت الأعمدة
              يبقى السيرفر شغال والمشكلة في الرفع بس.")
      ),
      div(class = "qs-card",
          h4("٢ · التقسيم"),
          uiOutput("split_ui")
      )
    ),
    column(8,
      div(class = "qs-card",
          h4("النتيجة"),
          uiOutput("result")
      ),
      div(class = "qs-card",
          h4("الأجزاء"),
          tableOutput("parts_table")
      )
    )
  ),

  div(class = "qs-log",
      h4("سجل التشخيص"),
      div(class = "qs-note", "كل خطوة بتتسجل هنا وفي كونسول R كمان (بعلامة [QSplit])."),
      uiOutput("log_out")),

  div(class = "qs-note", style = "text-align:center; padding-bottom:24px;",
      "الملفات بتتحفظ مؤقتًا وبتتمسح لما تقفل R — نزّل الـ ZIP قبل ما تقفل.")
)

## ---- 5) السيرفر -----------------------------------------------------------

server <- function(input, output, session) {

  log_rv    <- reactiveVal(character(0))   # سجل التشخيص
  data_rv   <- reactiveVal(NULL)           # الملف اللي اتقرا
  result_rv <- reactiveVal(NULL)           # نتيجة آخر تقسيم
  hb_n      <- reactiveVal(0L)             # عدد النبضات من المتصفح
  hb_time   <- reactiveVal(NULL)           # وقت آخر نبضة

  ## --- سجل: بيطبع في الكونسول وفي الواجهة --------------------------------
  lg <- function(...) {
    msg <- paste0(format(Sys.time(), "%H:%M:%S"), " | ", paste0(..., collapse = ""))
    cat("[QSplit] ", msg, "\n", sep = "")
    utils::flush.console()
    old <- log_rv()
    if (length(old) >= 400) old <- old[(length(old) - 398):length(old)]
    log_rv(c(old, msg))
    invisible(msg)
  }

  notify <- function(txt, type = "error", dur = 15) {
    lg("تنبيه [", type, "]: ", gsub("<[^>]*>", "", paste(txt, collapse = " ")))
    showNotification(txt, type = type, duration = dur)
  }

  # سطور البداية: بنحسبها كنص عادي (مفيش reactive context لسه) وبنحطها في السجل
  boot <- c(
    paste0(format(Sys.time(), "%H:%M:%S"), " | البرنامج اشتغل · R ",
           as.character(getRversion()), " · shiny ",
           as.character(utils::packageVersion("shiny"))),
    paste0(format(Sys.time(), "%H:%M:%S"), " | باكدجات ناقصة: ",
           if (length(missing_pkgs)) paste(missing_pkgs, collapse = ", ") else "مفيش"),
    paste0(format(Sys.time(), "%H:%M:%S"), " | سقف الرفع: ",
           fmt_size(getOption("shiny.maxRequestSize"))),
    paste0(format(Sys.time(), "%H:%M:%S"), " | مستني المتصفح يبعت أول إشارة ...")
  )
  cat(paste0("[QSplit] ", boot, collapse = "\n"), "\n", sep = "")
  log_rv(boot)

  ## --- شريط الحالة --------------------------------------------------------
  output$status <- renderUI({
    n <- hb_n(); t <- hb_time()
    cls <- if (is.null(t)) "bad" else "ok"
    div(class = "qs-status",
        span(class = paste("dot", cls)),
        if (is.null(t)) {
          "مفيش إشارة من المتصفح — لو فضل كده، جافاسكريبت الصفحة مش شغال (شوف البانر فوق)"
        } else {
          paste0("الصفحة متصلة · آخر إشارة ", format(t, "%H:%M:%S"), " · عدد النبضات ", n)
        },
        span(class = "sep"), "|", span(class = "sep"),
        "R ", as.character(getRversion()),
        span(class = "sep"), "|", span(class = "sep"),
        "shiny ", as.character(utils::packageVersion("shiny")),
        span(class = "sep"), "|", span(class = "sep"),
        "data.table ", if (has("data.table")) as.character(utils::packageVersion("data.table")) else "ناقص")
  })

  output$log_out <- renderUI({
    lines <- log_rv()
    if (!length(lines)) lines <- "لسه مفيش حاجة."
    tags$pre(paste(lines, collapse = "\n"))
  })
  outputOptions(output, "log_out", suspendWhenHidden = FALSE)
  outputOptions(output, "status", suspendWhenHidden = FALSE)

  ## --- نبضات المتصفح ------------------------------------------------------
  observeEvent(input$hb, {
    n <- tryCatch(as.integer(input$hb$n), error = function(e) NA_integer_)
    hb_n(if (is.na(n)) hb_n() else n)
    hb_time(Sys.time())
    if (identical(hb_n(), 1L)) lg("أول نبضة من المتصفح ✔ — الصفحة متصلة والـ JS شغال")
  }, ignoreNULL = TRUE)

  # المتصفح شاف الملف (قبل الرفع) — أهم إشارة للتشخيص
  observeEvent(input$file_picked, {
    fp <- input$file_picked
    nm <- tryCatch(as.character(fp$name), error = function(e) "?")
    sz <- tryCatch(as.numeric(fp$size), error = function(e) NA_real_)
    lg("المتصفح شاف الملف: ", nm, " (", fmt_size(sz), ") — مستنيين وصول الرفع للخادم")
  }, ignoreNULL = TRUE)

  ## --- قراءة الملف -------------------------------------------------------
  load_file <- function(path, name, src) {
    if (!file.exists(path)) {
      notify(paste0("الملف مش موجود: ", path))
      return(NULL)
    }
    sz <- file.size(path)
    lg(src, " → ", name, " (", fmt_size(sz), ")")
    lg(path, "   ← مسار الملف")

    d <- tryCatch(read_any(path, name, logfun = lg), error = function(e) e)
    if (inherits(d, "error")) {
      notify(paste0("مش قادر أقرا الملف: ", conditionMessage(d)))
      return(NULL)
    }
    lg("القراءة تمت ✔  (", paste(dim(d), collapse = " x "), ")")

    d2 <- tryCatch(data.table::as.data.table(d), error = function(e) e)
    if (inherits(d2, "error")) {
      notify(paste0("مش قادر أحوّل المحتوى لجدول: ", conditionMessage(d2)))
      return(NULL)
    }
    d <- d2

    if (ncol(d) < 1 || nrow(d) < 1) {
      notify("الملف فاضي أو مش جدول (صفر صف أو صفر عمود).")
      return(NULL)
    }

    lg("الأعمدة (", ncol(d), "): ",
       paste(utils::head(names(d), 12), collapse = " · "),
       if (ncol(d) > 12) " ..." else "")

    list(dt = d, name = name, rows = nrow(d), ncol = ncol(d), size = sz,
         prefix = clean_prefix(tools::file_path_sans_ext(basename(name))))
  }

  set_data <- function(d, msg) {
    data_rv(d)
    result_rv(NULL)
    lg(msg)
    lg("جاهز: ", format(d$rows, big.mark = ","), " صف × ", d$ncol, " عمود — اختار أعمدة التقسيم")
  }

  ## --- الرفع من المتصفح ---------------------------------------------------
  observeEvent(input$file, {
    f <- input$file
    if (is.null(f)) { lg("input$file بقى فاضي"); return() }

    lg("=== الرفع وصل للخادم: ", f$name, " (", fmt_size(f$size), ")")

    tryCatch({
      d <- load_file(f$datapath, f$name, "رفع من المتصفح")
      if (!is.null(d)) set_data(d, "تم تجهيز الملف")
    }, error = function(e) {
      lg("خطأ غير متوقع في مسار الرفع: ", conditionMessage(e))
      notify(paste0("خطأ غير متوقع: ", conditionMessage(e)), "error", 20)
    })
  }, ignoreNULL = TRUE)

  ## --- القراءة من مسار على الجهاز (بديل الرفع) ----------------------------
  observeEvent(input$path_go, {
    p <- trimws(input$path_in %||% "")
    lg("زر: اقرا من المسار")
    if (!nzchar(p)) {
      notify("اكتب مسار الملف الأول، مثال: C:/Users/Hany.Tageldeen/Downloads/OVER.qs2", "warning")
      return()
    }
    p <- gsub('^["\']|["\']$', "", p)      # لو لزق المسار بين علامات تنصيص
    p <- gsub("\\\\", "/", p)              # باك سلاش بتاعة ويندوز
    p <- path.expand(p)
    lg("المسار بعد التنضيف: ", p)
    if (!file.exists(p)) {
      notify(paste0("مفيش ملف بالمسار ده: ", p), "warning", 20)
      return()
    }
    tryCatch({
      d <- load_file(p, basename(p), "مسار على الجهاز")
      if (!is.null(d)) set_data(d, "تم تجهيز الملف من المسار")
    }, error = function(e) {
      lg("خطأ غير متوقع في مسار القراءة: ", conditionMessage(e))
      notify(paste0("خطأ غير متوقع: ", conditionMessage(e)), "error", 20)
    })
  })

  ## --- ملف تجريبي: بيختبر السيرفر من غير أي رفع --------------------------
  observeEvent(input$demo, {
    lg("زر: ملف تجريبي")
    if (!has("data.table")) {
      notify('data.table مش مسطّب — install.packages("data.table")')
      return()
    }
    set.seed(1)
    n <- 600
    d <- data.table::data.table(
      location = sample(c("Jeddah", "Riyadh", "Dammam", "Makkah"), n, TRUE),
      Year     = sample(2023:2025, n, TRUE),
      amount   = round(stats::runif(n, 10, 900), 2),
      note     = paste0("row ", seq_len(n))
    )
    set_data(list(dt = d, name = "demo", rows = nrow(d), ncol = ncol(d),
                  size = as.numeric(object.size(d)), prefix = "demo"),
             "الملف التجريبي اتحمّل (600 صف × 4 أعمدة)")
  })

  ## --- معلومات الملف -------------------------------------------------------
  output$file_info <- renderUI({
    d <- data_rv()
    if (is.null(d)) return(NULL)
    tagList(
      span(class = "badge-soft", paste0(format(d$rows, big.mark = ","), " صف")),
      span(class = "badge-soft", paste0(format(d$ncol, big.mark = ","), " عمود")),
      span(class = "badge-soft", fmt_size(d$size))
    )
  })

  ## --- اختيار الأعمدة والصيغ ----------------------------------------------
  output$split_ui <- renderUI({
    d <- data_rv()
    if (is.null(d)) {
      return(div(class = "qs-empty", "ارفع ملف الأول، وبعدين اختار الأعمدة والصيغ."))
    }
    fmts  <- c(qs2 = "qs2", csv = "csv", xlsx = "xlsx", parquet = "parquet")
    avail <- vapply(names(fmts), function(f) has(PKG_FOR[[f]]), logical(1))
    labs  <- ifelse(avail, unname(fmts), paste0(unname(fmts), " (مش مسطّب)"))
    sel   <- if (avail[["qs2"]]) "qs2" else if (avail[["csv"]]) "csv" else character(0)

    tagList(
      selectizeInput("cols", "قسّم حسب (تقدر تختار أكتر من عمود)",
                     choices = names(d$dt), multiple = TRUE,
                     options = list(placeholder = "اختار عمود...",
                                    plugins = list("remove_button"))),
      textInput("prefix", "بادئة أسامي الملفات", value = d$prefix),
      checkboxGroupInput("formats", "الصيغ", choices = stats::setNames(unname(fmts), labs),
                         selected = sel),
      uiOutput("estimate"),
      actionButton("go", "قسّم", class = "btn-qs"),
      div(class = "qs-note", "xlsx أبطأ بكتير من qs2 و csv — خصوصًا لو الأجزاء كتير.")
    )
  })

  output$estimate <- renderUI({
    d <- data_rv()
    cols <- input$cols
    if (is.null(d) || length(cols) < 1) return(NULL)
    n <- tryCatch(data.table::uniqueN(d$dt, by = cols), error = function(e) NA_integer_)
    if (is.na(n)) return(NULL)
    nf <- n * max(1L, length(input$formats))
    div(class = "qs-note",
        sprintf("التوقع: %s جزء · %s ملف", format(n, big.mark = ","), format(nf, big.mark = ",")))
  })

  ## --- قلب الأداة ----------------------------------------------------------
  do_split <- function() {
    d <- data_rv()
    if (is.null(d)) { notify("ارفع ملف الأول", "warning"); return(invisible(NULL)) }

    cols    <- input$cols
    formats <- input$formats
    if (length(cols) < 1)    { notify("اختار عمود واحد على الأقل للتقسيم", "warning"); return(invisible(NULL)) }
    if (length(formats) < 1) { notify("اختار صيغة واحدة على الأقل", "warning"); return(invisible(NULL)) }

    # بوابة الباكدجات — لكل صيغة لوحدها، وباسم الباكدج الناقص
    need <- unique(unname(PKG_FOR[formats]))
    need <- need[!is.na(need)]
    miss <- need[!vapply(need, has, logical(1))]
    if (length(miss)) {
      notify(HTML(sprintf("الصيغ المختارة محتاجة باكدج ناقص: <b>%s</b><br><code>%s</code>",
                          paste(miss, collapse = " , "), install_line(miss))), "error", 20)
      return(invisible(NULL))
    }

    pfx    <- clean_prefix(input$prefix %||% d$prefix)
    outdir <- file.path(tempdir(), paste0("qsplit_", format(Sys.time(), "%Y%m%d_%H%M%S")))
    dir.create(outdir, recursive = TRUE, showWarnings = FALSE)
    lg("بدء التقسيم · أعمدة: ", paste(cols, collapse = " + "),
       " · صيغ: ", paste(formats, collapse = " + "),
       " · بادئة: ", pfx)
    lg(outdir, "   ← مجلد المخرجات")

    res <- tryCatch(
      withProgress(message = "بنقسّم...", value = 0, {
        tm <- system.time({
          parts <- split(d$dt, d$dt[, ..cols], drop = TRUE)
          lg("split خلّص: ", length(parts), " جزء")
          names(parts) <- paste0(pfx, "_", clean_name(names(parts)))
          files <- character(0)
          n <- length(parts)
          if (n > 0) {
            for (i in seq_len(n)) {
              files <- c(files, write_part(parts[[i]], names(parts)[i], formats, outdir, lg))
              incProgress(1 / n, detail = paste0(i, " / ", n))
            }
          }
          lg("كتابة الملفات تمت: ", length(files), " ملف")
        })
        list(parts = parts, files = files, elapsed = unname(tm[["elapsed"]]), dir = outdir)
      }),
      error = function(e) e)

    if (inherits(res, "error")) {
      lg("فشل التقسيم: ", conditionMessage(res))
      notify(paste0("فشل التقسيم: ", conditionMessage(res)), "error", 20)
      return(invisible(NULL))
    }

    if (length(res$parts) == 0) {
      notify("مفيش أجزاء — يمكن العمود فاضي.", "warning")
      return(invisible(NULL))
    }

    # ZIP
    zipfile <- file.path(tempdir(), paste0(pfx, "_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"))
    zip_ok <- make_zip(outdir, res$files, zipfile, lg)
    lg(if (zip_ok) paste0("ZIP اتعمل ✔ ", fmt_size(file.size(zipfile)))
       else "ZIP فشل — الملفات موجودة في المجلد اللي فوق")

    info <- data.table::data.table(
      part = names(res$parts),
      rows = vapply(res$parts, nrow, integer(1)),
      cols = vapply(res$parts, ncol, integer(1))
    )

    result_rv(list(
      n_parts = length(res$parts),
      n_files = length(res$files),
      elapsed = res$elapsed,
      formats = formats,
      prefix  = pfx,
      rows    = nrow(d$dt),
      ncols   = length(cols),
      table   = info,
      dir     = res$dir,
      zip     = if (isTRUE(zip_ok)) zipfile else NULL
    ))
    lg("خلصنا: ", length(res$parts), " جزء · ", length(res$files), " ملف · ",
       sprintf("%.2f", res$elapsed), " ثانية")
  }

  observeEvent(input$go, {
    lg("زر: قسّم")
    tryCatch({
      d <- data_rv()
      if (is.null(d)) { notify("ارفع ملف الأول", "warning"); return() }
      if (length(input$cols) < 1) { notify("اختار عمود واحد على الأقل للتقسيم", "warning"); return() }

      n_est <- tryCatch(data.table::uniqueN(d$dt, by = input$cols), error = function(e) 0L)
      lg("تقدير عدد الأجزاء: ", n_est)
      if (isTRUE(n_est > 300)) {
        showModal(modalDialog(
          title = "عدد الأجزاء كبير",
          sprintf("التقسيم هيطلع حوالي %s جزء و %s ملف. تحب تكمل؟",
                  format(n_est, big.mark = ","),
                  format(n_est * max(1L, length(input$formats)), big.mark = ",")),
          easyClose = TRUE,
          footer = tagList(modalButton("إلغاء"),
                           actionButton("confirm_go", "كمّل", class = "btn-qs"))
        ))
        lg("سألنا المستخدم قبل التقسيم الكبير (", n_est, " جزء)")
        return()
      }
      do_split()
    }, error = function(e) {
      lg("خطأ غير متوقع في زر التقسيم: ", conditionMessage(e))
      notify(paste0("خطأ غير متوقع: ", conditionMessage(e)), "error", 20)
    })
  })

  observeEvent(input$confirm_go, {
    lg("زر: كمّل التقسيم الكبير")
    removeModal()
    do_split()
  })

  ## --- عرض النتيجة ---------------------------------------------------------
  output$result <- renderUI({
    r <- result_rv()
    if (is.null(r)) {
      return(div(class = "qs-empty", "لسه مفيش نتيجة — ارفع ملف، اختار الأعمدة والصيغ، ودوس «قسّم»."))
    }
    tagList(
      fluidRow(
        div(class = "col-sm-4 stat",
            div(class = "v", format(r$n_parts, big.mark = ",")),
            div(class = "k", "جزء")),
        div(class = "col-sm-4 stat",
            div(class = "v", format(r$n_files, big.mark = ",")),
            div(class = "k", "ملف")),
        div(class = "col-sm-4 stat",
            div(class = "v gold", sprintf("%.2f", r$elapsed)),
            div(class = "k", "ثانية"))
      ),
      div(class = "qs-note",
          sprintf("الصيغ: %s · البادئة: %s · %s صف اتقسّموا على %s عمود",
                  paste(r$formats, collapse = " · "), r$prefix,
                  format(r$rows, big.mark = ","), r$ncols)),
      tags$br(),
      if (!is.null(r$zip)) {
        downloadButton("download", "نزّل الـ ZIP")
      } else {
        div(class = "qs-note",
            "مفيش ZIP (باكدج zip ناقص). الملفات موجودة في المجلد ده، افتحه من الـ Explorer:",
            tags$br(), tags$code(r$dir))
      },
      div(class = "qs-note", "مجلد المخرجات: ", tags$code(r$dir))
    )
  })

  output$parts_table <- renderTable({
    r <- result_rv()
    if (is.null(r)) return(NULL)
    utils::head(as.data.frame(r$table), 200)
  }, striped = TRUE, spacing = "s", width = "100%", rownames = FALSE)

  ## --- تنزيل ZIP -----------------------------------------------------------
  output$download <- downloadHandler(
    filename = function() {
      r <- result_rv()
      paste0((if (is.null(r)) "QSplit" else r$prefix), "_",
             format(Sys.time(), "%Y%m%d_%H%M"), ".zip")
    },
    content = function(file) {
      r <- result_rv()
      req(r, r$zip, file.exists(r$zip))
      file.copy(r$zip, file, overwrite = TRUE)
    }
  )

  ## --- تقفيل الجلسة: نسجلها -------------------------------------------------
  session$onSessionEnded(function() {
    cat("[QSplit] ", format(Sys.time(), "%H:%M:%S"), " | الجلسة اتقفلت\n", sep = "")
  })
}

## ---- 6) تشغيل --------------------------------------------------------------

shinyApp(ui, server)
