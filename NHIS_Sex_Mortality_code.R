# =============================================================================
# 第 0 节: 环境设置
# =============================================================================

# ----- 0.1 唯一需要修改的行: 项目根目录 -----
BASE_DIR <- "D:/project/Mortality"

# 派生目录
DATA_DIR  <- file.path(BASE_DIR, "data_download")
MORT_DIR  <- file.path(DATA_DIR, "raw_mortality")            # 33个死亡 .dat 文件
PERSON_DIR<- file.path(DATA_DIR, "nhis_person", "unzipped")  # 33个年份文件夹
RES_DIR   <- file.path(BASE_DIR, "results")                  # 最终结果
FIG_DIR   <- file.path(RES_DIR, "figures")
TAB_DIR   <- file.path(RES_DIR, "tables")
INT_DIR   <- file.path(BASE_DIR, "intermediate")             # 中间检查点
MERGED_DIR<- file.path(INT_DIR, "merged")
PY_DIR    <- file.path(INT_DIR, "person_year")

for (d in c(RES_DIR, FIG_DIR, TAB_DIR, MERGED_DIR, PY_DIR))
  dir.create(d, showWarnings = FALSE, recursive = TRUE)

# ----- 0.2 自动安装并加载 R 包 -----
pkgs <- c("dplyr", "readr", "jsonlite", "tidyr", "survey", 
          "sandwich", "lmtest", "ggplot2", "svglite", "patchwork")
for (p in pkgs) {
  if (!requireNamespace(p, quietly = TRUE)) {
    message(sprintf("正在安装 R 包: %s ...", p))
    install.packages(p, repos = "https://cloud.r-project.org")
  }
}
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(jsonlite)
  library(tidyr)
  library(sandwich)
  library(lmtest)
  library(ggplot2)
  library(patchwork)   # 必须 attach, 否则 p1a + p1b 拼图语法不可用
})

# 图形字体: Windows 上 "sans" 即 Arial; 若安装了 Liberation Sans 会自动使用
FONT_FAMILY <- "sans"

# 图形配色 (色盲友好)
COL_MALE   <- "#0279EE"   # 男性 - 蓝
COL_FEMALE <- "#FF9400"   # 女性 - 橙
COL_ACCENT <- "#75A025"   # 强调 - 绿

# ----- 0.3 查找 layout_table.json (变量列位置表) -----
layout_candidates <- c(
  file.path(DATA_DIR, "layout_table.json"),
  file.path(DATA_DIR, "code_layout_table.json"),   # 某些浏览器下载会加前缀
  file.path(BASE_DIR, "layout_table.json")
)
layout_file <- NULL
for (cand in layout_candidates) {
  if (file.exists(cand)) { layout_file <- cand; break }
}
if (is.null(layout_file)) {
  stop(paste0(
    "找不到 layout_table.json (NHIS 问卷变量列位置表)。\n",
    "请将该文件放入以下任一位置:\n  ",
    paste(layout_candidates, collapse = "\n  ")))
}
message("使用变量位置表: ", layout_file)
layout_all <- fromJSON(layout_file)

# ----- R4: 补齐 1986 年 person 文件的 RACE / HISPANIC ORIGIN 位置 -----
# 依据 [C4] NHIS 1990 Person codebook (NHISCORE.pdf):
#   位置 42    = MAIN RACIAL BACKGROUND (1=Aleut/Eskimo/AI, 2=Asian/PI, 3=Black,
#                4=White, 5=Other, 6=Multiple race, 7=Unknown)
#   位置 46-47 = HISPANIC ORIGIN (01-08 西班牙裔, 09 未知, 10 非西班牙裔)
# 1986 原始文件实测: race@42: 4=49,068 / 3=10,016 / 2=1,219; hispan@46-47: 10=56,927
# (1986 的其它字段位置与 1987 一致, 旧 layout 仅遗漏这两个键)
if (is.null(layout_all[["1986"]]$race))
  layout_all[["1986"]]$race <- c(42L, 42L)
if (is.null(layout_all[["1986"]]$hispan))
  layout_all[["1986"]]$hispan <- c(46L, 47L)

# ----- 0.4 检查数据文件是否齐全 -----
years_all <- 1986:2018

# 定义查找personsx.dat的函数，接收参数year
find_person_file <- function(year) {
  # 在年份文件夹内查找 PERSONSX.DAT (有些年份的 zip 解压后含子文件夹, 故递归查找)
  year_dir <- file.path(PERSON_DIR, as.character(year)) # 拼接路径
  if (!dir.exists(year_dir)) return(NULL) # 不存在年份文件夹路径返回NULL提前结束
  f <- list.files(year_dir, pattern = "^personsx\\.dat$",
                  recursive = TRUE, ignore.case = TRUE, full.names = TRUE) # 开头结尾都要匹配、忽略大小写、子文件夹也找，返回完整路径
  if (length(f) > 0) f[1] else NULL # 取第一个保证函数返回单个路径（重复解压可能导致多个）
}

# 定义数据文件检查函数
check_data <- function() {
  missing_mort <- years_all[!file.exists(
    file.path(MORT_DIR, sprintf("NHIS_%d_MORT_2019_PUBLIC.dat", years_all)))] # 返回缺失MORT文件的年份
  missing_person <- years_all[sapply(years_all, function(y) is.null(find_person_file(y)))] # 返回确实personsx文件的年份
  if (length(missing_mort) > 0) # 用 message() 而不是 print() 或 cat()，是因为它输出到 stderr，适合做日志/提示，不会污染正常结果输出，也不会被 sink() 轻易吞掉
    message("提示: 缺少死亡数据文件的年份: ", paste(missing_mort, collapse = ", "))
  if (length(missing_person) > 0)
    message("提示: 缺少问卷 PERSONSX.DAT 的年份: ", paste(missing_person, collapse = ", "))
  if (length(missing_mort) == 0 && length(missing_person) == 0)
    message("数据检查通过: 33 个年份的问卷与死亡文件齐全。")
  invisible(list(missing_mort = missing_mort, missing_person = missing_person))
}
check_data()

# ----- 0.5 全局常量: 死因分类与标准人口 -----
# UCOD_LEADING (113 死因再分类, 公开版前10类)
cause_labels <- c(
  "001" = "Heart diseases",
  "002" = "Malignant neoplasms",
  "003" = "CLRD",
  "004" = "Accidents",
  "005" = "Cerebrovascular diseases",
  "006" = "Alzheimer's disease",
  "007" = "Diabetes mellitus",
  "008" = "Influenza/Pneumonia",
  "009" = "Nephritis/Nephrosis",
  "010" = "All other causes"
)

# ----- R2 [C1] 死因可用年份上限 -----
# NCHS 2019 Public-Use LMF Codebook: 
# "For 2015-2018 NHIS only, UCOD_LEADING = 001, 002, 003, 004, 005, and 010 are available."
# 因此 006-009 及各年份口径不一致的 010 只能限定在 1986-2014 队列中分析。
cause_max_yr <- c("001" = 2018L, "002" = 2018L, "003" = 2018L, "004" = 2018L,
                  "005" = 2018L, "006" = 2014L, "007" = 2014L, "008" = 2014L,
                  "009" = 2014L, "010" = 2014L) # L表示integer类型，不加L数字默认double

# =============================================================================
# 2000 年美国标准人口 (18+)
#   [S1] 官方标准人口: Anderson RN, Rosenberg HM. Age standardization of death rates:
#        implementation of the year 2000 standard. National Vital Statistics Reports
#        1998;47(3), Table 1 (即 NCHS "2000 U.S. standard population",
#        全年龄合计 274,633,642)。单岁数值经 NCI SEER 公布表逐岁核对:
#        https://seer.cancer.gov/stdpopulations/stdpop.singleages.html
#        (2000 U.S. Standard Population, Census P25-1130)
#   [S2] 官方标准无 18-24 组(官方为 15-24), 按单岁标准人口派生:
#        share = Σ(18-24)/Σ(15-24) = 26,258,428 / 38,076,743 = 0.68961854
#        应用于官方 15-24 分性别值 (男 19,508,972 / 女 18,567,771)
#        -> 男 13,453,749 / 女 12,804,679 (合计 26,258,428, 与官方单岁合计一致)
#   [S3] 交叉核对: NCHS bridged-race 2000-07-01 人口 (pcenv2001.txt, 控制合计
#        282,124,631) 给出 18-24/15-24 = 男 69.22% / 女 69.52%, 与 [S2] 一致
#   数据文件与完整说明: code/standards/2000US_standard_18plus.csv 与
#                       code/standards/README_2000US_standard.md
# =============================================================================
std_file <- file.path(BASE_DIR, "code", "standards", "2000US_standard_18plus.csv")
if (!file.exists(std_file))
  stop("找不到官方标准人口文件: ", std_file,
       "\n请确认 code/standards/2000US_standard_18plus.csv 存在 (来源见该目录 README)")
std_tab <- read.csv(std_file, stringsAsFactors = FALSE)
stopifnot(all(c("age_grp", "sex", "pop", "both_sex_pop") %in% names(std_tab)))
std_tab$age_grp <- factor(std_tab$age_grp,
                          levels = c("18-24","25-34","35-44","45-54","55-64","65-74","75-84","85+"))
stopifnot(!any(is.na(std_tab$age_grp)))

# 后分层加权目标 (年龄 × 性别)
census_2000 <- data.frame(age_grp = as.character(std_tab$age_grp),
                          sex     = as.integer(std_tab$sex),
                          pop     = as.numeric(std_tab$pop),
                          stringsAsFactors = FALSE)
census_2000$cell_wt <- census_2000$pop / sum(census_2000$pop)

# 年龄标化死亡率 ASMR 标准 (男女合并)
std_pop <- unique(data.frame(age_grp_py = as.character(std_tab$age_grp),
                             std_wt     = as.numeric(std_tab$both_sex_pop),
                             stringsAsFactors = FALSE))
std_pop$std_prop <- std_pop$std_wt / sum(std_pop$std_wt)

# 统一 std_pop join: 左表 age_grp_py 转 character, join 后校验无 NA std_prop
join_std <- function(d) {
  d$age_grp_py <- as.character(d$age_grp_py)
  out <- dplyr::left_join(d, std_pop[, c("age_grp_py", "std_prop")], by = "age_grp_py")
  if (anyNA(out$std_prop)) {
    bad <- unique(out$age_grp_py[is.na(out$std_prop)])
    stop("std_pop join produced NA std_prop for age_grp_py: ",
         paste(bad, collapse = ", "),
         " | valid levels: ", paste(std_pop$age_grp_py, collapse = ", "))
  }
  out
}

# 一致性校验: 每个年龄组男女合计须等于官方合计
.std_chk <- tapply(census_2000$pop, census_2000$age_grp, sum)
stopifnot(all(as.numeric(.std_chk[std_pop$age_grp_py]) == std_pop$std_wt))
message(sprintf("标准人口(18+, 官方): 合计 %s (男 %s / 女 %s); 18-24 = %s",
                format(sum(census_2000$pop), big.mark = ","),
                format(sum(census_2000$pop[census_2000$sex == 1]), big.mark = ","),
                format(sum(census_2000$pop[census_2000$sex == 2]), big.mark = ","),
                format(sum(census_2000$pop[census_2000$age_grp == "18-24"]), big.mark = ",")))

# 年龄分组切点 (8 组)
AGE_BREAKS <- c(17, 24, 34, 44, 54, 64, 74, 84, Inf)
AGE_LABELS <- c("18-24","25-34","35-44","45-54","55-64","65-74","75-84","85+")
stopifnot(identical(sort(unique(as.character(census_2000$age_grp))), sort(AGE_LABELS)))

message("\n===== 第 0 节完成: 环境设置就绪 =====\n")


# =============================================================================
# 第 1 节: 数据导入与合并 (问卷 + 死亡链接数据)
#   - 按固定宽度格式解析每年 PERSONSX.DAT
#   - 按时代构造 PUBLICID (1997 年前后编码规则不同)
#   - 与死亡数据 inner_join, 保留 eligstat==1 且基线年龄 >= 18
#   - 检查点: intermediate/merged/nhis_XXXX_merged.rds (已存在则跳过该年)
# =============================================================================

read_field <- function(lines, start, end) {
  trimws(substr(lines, start, end))
}

read_person_year <- function(year) {
  yr <- as.character(year)
  layout <- layout_all[[yr]]
  if (is.null(layout)) {
    message(sprintf("  [%d] layout_table.json 中无该年布局, 跳过", year))
    return(NULL)
  }
  
  person_file <- find_person_file(year)
  if (is.null(person_file)) {
    message(sprintf("  [%d] 找不到 Person 文件", year)); return(NULL)
  }
  
  message(sprintf("  [%d] 读取 %s ...", year, basename(person_file)))
  lines <- readLines(person_file, warn = FALSE)
  message(sprintf("  [%d] %d 条记录", year, length(lines)))
  
  srvy_yr_col <- layout$srvy_yr_col
  srvy_yr_raw <- read_field(lines, srvy_yr_col[1], srvy_yr_col[2])
  
  if (layout$era == "pre1997") {
    # 1986-1996: PUBLICID = 年份(2位)+季度+PSU+周+段+户号+人号
    qtr     <- read_field(lines, layout$quarter[1], layout$quarter[2])
    psunumr <- read_field(lines, layout$psunumr[1], layout$psunumr[2])
    weekcen <- read_field(lines, layout$weekcen[1], layout$weekcen[2])
    segnum  <- read_field(lines, layout$segnum[1],  layout$segnum[2])
    hhnum   <- read_field(lines, layout$hhnum[1],   layout$hhnum[2])
    pnum    <- read_field(lines, layout$pnum[1],    layout$pnum[2])
    publicid <- paste0(srvy_yr_raw, qtr, psunumr, weekcen, segnum, hhnum, pnum)
    intv_qrt <- as.integer(qtr)
    srvy_yr  <- as.integer(paste0("19", srvy_yr_raw))
  } else {
    # 1997-2018: PUBLICID = 年份(4位)+HHX+FMX+FPX
    hhx <- read_field(lines, layout$hhx[1], layout$hhx[2])
    fmx <- read_field(lines, layout$fmx[1], layout$fmx[2])
    fpx <- read_field(lines, layout$fpx[1], layout$fpx[2])
    publicid <- paste0(srvy_yr_raw, hhx, fmx, fpx)
    srvy_yr  <- as.integer(srvy_yr_raw)
    if (!is.null(layout$quarter)) {
      intv_qrt <- as.integer(read_field(lines, layout$quarter[1], layout$quarter[2]))
    } else {
      intv_qrt <- NA_integer_
    }
  }
  
  # 必有变量
  sex      <- as.integer(read_field(lines, layout$sex[1],  layout$sex[2]))
  age      <- as.integer(read_field(lines, layout$age[1],  layout$age[2]))
  educ_raw <- as.integer(read_field(lines, layout$educ[1], layout$educ[2]))
  wtfa     <- as.numeric(read_field(lines, layout$wtfa[1], layout$wtfa[2]))
  
  # 不一定有的变量
  race_raw   <- if (!is.null(layout$race))   as.integer(read_field(lines, layout$race[1],   layout$race[2]))   else NA_integer_
  hispan_raw <- if (!is.null(layout$hispan)) as.integer(read_field(lines, layout$hispan[1], layout$hispan[2])) else NA_integer_
  stratum    <- if (!is.null(layout$stratum)) read_field(lines, layout$stratum[1], layout$stratum[2]) else NA_character_
  psu        <- if (!is.null(layout$psu))    read_field(lines, layout$psu[1],    layout$psu[2])    else NA_character_
  
  # 每年NHIS数据返回列名同意的df，便于后续合并
  data.frame(
    publicid = publicid, srvy_yr = srvy_yr, intv_qrt = intv_qrt,
    sex = sex, age = age, race_raw = race_raw, hispan_raw = hispan_raw,
    educ_raw = educ_raw, wtfa = wtfa, stratum = stratum, psu = psu,
    stringsAsFactors = FALSE
  )
}

read_mort_year <- function(year) {
  # 死亡公开数据固定宽度格式 (所有年份一致)
  mort_file <- file.path(MORT_DIR, sprintf("NHIS_%d_MORT_2019_PUBLIC.dat", year))
  if (!file.exists(mort_file)) return(NULL)
  read_fwf(file = mort_file, col_types = "ciiiiiiidd",
           fwf_cols(publicid=c(1,14), eligstat=c(15,15), mortstat=c(16,16),
                    ucod_leading=c(17,19), diabetes=c(20,20), hyperten=c(21,21),
                    dodqtr=c(22,22), dodyear=c(23,26), wgt_new=c(27,34),
                    sa_wgt_new=c(35,42)),
           na = c("", ".", " "))
}

run_section1 <- function() {
  summary_list <- list()
  for (year in years_all) {
    ckpt <- file.path(MERGED_DIR, sprintf("nhis_%d_merged.rds", year))
    if (file.exists(ckpt)) {
      message(sprintf("=== %d === 检查点已存在, 跳过", year)); next
    }
    message(sprintf("\n=== %d ===", year))
    person_df <- tryCatch(read_person_year(year),
                          error = function(e) { message(e$message); NULL })
    if (is.null(person_df)) next
    mort_df <- tryCatch(read_mort_year(year),
                        error = function(e) { message(e$message); NULL })
    if (is.null(mort_df)) next
    
    merged <- inner_join(person_df, mort_df, by = "publicid")
    n_merged <- nrow(merged)
    merge_rate <- round(100 * n_merged / nrow(mort_df), 1)
    message(sprintf("  合并: %d / %d (%.1f%%)", n_merged, nrow(mort_df), merge_rate))
    
    merged_filtered <- merged %>% filter(eligstat == 1, age >= 18)
    message(sprintf("  符合资格且年龄>=18: %d", nrow(merged_filtered)))
    
    saveRDS(merged_filtered, ckpt)
    summary_list[[as.character(year)]] <- data.frame(
      year = year, n_person = nrow(person_df), n_mort = nrow(mort_df),
      n_merged = n_merged, merge_rate = merge_rate,
      n_eligible = nrow(merged_filtered)
    )
  }
  if (length(summary_list) > 0) {
    summary_df <- do.call(rbind, summary_list)
    write.csv(summary_df, file.path(MERGED_DIR, "merge_summary.csv"),
              row.names = FALSE)
    print(summary_df)
  }
  n_done <- length(list.files(MERGED_DIR, pattern = "^nhis_\\d{4}_merged\\.rds$"))
  message(sprintf("\n===== 第 1 节完成: %d/33 个年份已合并 =====\n", n_done))
}
## 逐年合并，而非合并成33年大数据集，因后续也要展开人年成CP（counting process）format
## 如果用大数据集每次分析都要读大表很占内存；按年份存 py_YYYY.rds文件独立可按需读取
## Poisson 回归、率计算可以按年份分层or用CP format
## 需要大表的情况可能有：要用 coxph() 做跨年份的统一模型，且模型里有日历年平滑项（如 spline）；要做年龄-时期-队列（APC）分析
run_section1()


# =============================================================================
# 第 2 节: 变量协调与人年展开
#   - 种族/民族按 7 个时代不同的编码规则统一为 4 类 (NHW/NHB/Hispanic/Other)
#   - 教育程度统一为 3 类 (<高中 / 高中或部分大学 / 大学毕业+)
#   - 将每个人从访谈时间到死亡或 2019-12-31 展开为日历年人年记录
#   - 检查点: intermediate/person_year/py_XXXX.rds (已存在则跳过该年)
# =============================================================================

# 目标编码: 1=非西班牙裔白人(NHW), 2=非西班牙裔黑人(NHB), 3=西班牙裔, 4=其他/未知
harmonize_race_eth <- function(df, year) {
  r <- df$race_raw
  h <- df$hispan_raw
  
  if (year <= 1991) {
    # 时代1-2 (1986-1991): 1位种族编码 4=White, 3=Black; 西班牙裔 1-8=是, 10=否
    is_hisp    <- h %in% 1:8
    is_nonhisp <- h == 10
    case_when(
      is_hisp                    ~ 3L,
      is_nonhisp & r == 4        ~ 1L,
      is_nonhisp & r == 3        ~ 2L,
      TRUE                       ~ 4L
    )
  } else if (year <= 1996) {
    # 时代3-4 (1992-1996): 2位种族编码 01=White, 02=Black
    is_hisp    <- h %in% 1:8
    is_nonhisp <- h == 10
    case_when(
      is_hisp                    ~ 3L,
      is_nonhisp & r == 1        ~ 1L,
      is_nonhisp & r == 2        ~ 2L,
      TRUE                       ~ 4L
    )
  } else if (year %in% 1997:1998) {
    # 时代5 (1997-1998): 无西班牙裔变量; 1=White, 2=Black
    # 注意: 此时白人中含西班牙裔白人 (方法学局限, 论文中已注明)
    case_when(
      r == 1  ~ 1L,
      r == 2  ~ 2L,
      TRUE    ~ 4L
    )
  } else if (year %in% 1999:2002) {
    # 时代6 (1999-2002): RACREC_I 1=White,2=Black,3=Other; HISPAN_I 1-11=是,12=否
    is_hisp    <- h %in% 1:11
    is_nonhisp <- h == 12
    case_when(
      is_hisp                    ~ 3L,
      is_nonhisp & r == 1        ~ 1L,
      is_nonhisp & r == 2        ~ 2L,
      TRUE                       ~ 4L
    )
  } else {
    # 时代7 (2003+): RACERPI2 01=White,02=Black; HISPAN_I 1-11=是,12=否
    is_hisp    <- h %in% 1:11
    is_nonhisp <- h == 12
    case_when(
      is_hisp                    ~ 3L,
      is_nonhisp & r == 1        ~ 1L,
      is_nonhisp & r == 2        ~ 2L,
      TRUE                       ~ 4L
    )
  }
}

harmonize_educ <- function(df, year) {
  # 1=高中以下, 2=高中/部分大学, 3=大学毕业及以上
  # ----- 依据 [C3][C4] 官方值标签 -----
  #  1986-1996 (NHIS 旧版, 位置 51-52 "completed years"):
  #    00 未上学/幼儿园; 01-12 年级 1-12; 13-16 大学 1-4 年; 17-18 大学 5-6 年;
  #    19 = Unknown (不是"19 年以上"); 空白 = 5 岁以下
  #  1997-2018 (改版后学历类别):
  #    00 未上学/幼儿园; 01-11 年级; 12 十二年级无文凭; 13/14 高中毕业或 GED (1997 年 13=高中毕业,
  #    14=GED; 2015 年 13=GED, 14=高中毕业, 两者互换但同属高中毕业组);
  #    15 大学肄业; 16-17 副学士; 18 学士; 19 硕士; 20 专业学位; 21 博士
  e <- df$educ_raw
  if (year <= 1996) {
    case_when(
      e %in% 0:11                    ~ 1L,
      e %in% 12:15                   ~ 2L,
      e >= 16 & e <= 18              ~ 3L,
      TRUE                           ~ NA_integer_
    )
  } else {
    case_when(
      e %in% 0:12                    ~ 1L,
      e %in% 13:17                   ~ 2L,
      e %in% 18:21                   ~ 3L,
      TRUE                           ~ NA_integer_
    )
  }
}

# 把访谈时间放在季度中点，是生存分析中常见的近似，避免把所有人都放在年初或年末
expand_to_person_years <- function(df, year) {
  # 访谈时间 t0 = 调查年 + (季度-0.5)*0.25; 死亡时间 t1 = 死亡年 + (死亡季度-0.5)*0.25
  qtr <- df$intv_qrt
  qtr[is.na(qtr)] <- 2L
  t0 <- year + (as.numeric(qtr) - 0.5) * 0.25
  t1 <- ifelse(
    df$mortstat == 1 & !is.na(df$dodyear),
    df$dodyear + (ifelse(is.na(df$dodqtr), 2L, as.integer(df$dodqtr)) - 0.5) * 0.25,
    2019.999
  ) # 未死亡或死亡信息缺失：t1 = 2019.999，即随访截止到 2019 年底
  df$t0 <- t0
  df$t1 <- pmax(t1, t0 + 0.001)
  df$follow_up <- df$t1 - df$t0
  df$age_grp <- cut(df$age, breaks = AGE_BREAKS, labels = AGE_LABELS, right = TRUE)
  
  cal_start <- as.integer(floor(t0))
  cal_end   <- as.integer(floor(df$t1))
  n_yrs     <- cal_end - cal_start + 1L
  
  person_idx <- rep(seq_len(nrow(df)), times = n_yrs)
  total_rows <- sum(n_yrs)
  cal_year   <- integer(total_rows)
  pos <- 1L
  for (i in seq_len(nrow(df))) {
    ny <- n_yrs[i]
    if (ny > 0L) {
      cal_year[pos:(pos + ny - 1L)] <- seq.int(cal_start[i], cal_end[i])
      pos <- pos + ny
    }
  }
  
  py <- df[person_idx, , drop = FALSE]
  py$cal_year <- cal_year
  py$pt  <- pmin(py$t1, py$cal_year + 1.0) - pmax(py$t0, as.numeric(py$cal_year))
  py$pt  <- pmax(py$pt, 0.0)
  py$died <- as.integer(py$mortstat == 1 & !is.na(py$dodyear) & py$dodyear == py$cal_year)
  py$age_at_year <- pmax(py$age + (py$cal_year - year), 18L)
  py[py$pt > 0, ]
}

run_section2 <- function() {
  all_summary <- list()
  for (year in years_all) {
    ckpt <- file.path(PY_DIR, sprintf("py_%d.rds", year))
    if (file.exists(ckpt)) {
      message(sprintf("=== %d === 检查点已存在, 跳过", year)); next
    }
    cat(sprintf("\n=== %d ===\n", year))
    df <- tryCatch(readRDS(file.path(MERGED_DIR, sprintf("nhis_%d_merged.rds", year))),
                   error = function(e) { cat(e$message, "\n"); NULL })
    if (is.null(df) || nrow(df) == 0) next
    
    df$race_eth <- harmonize_race_eth(df, year)
    df$educ3    <- harmonize_educ(df, year)
    
    py <- expand_to_person_years(df, year)
    
    race_tab <- table(py$race_eth)
    cat(sprintf("  %d 人 -> %d 人年, %d 死亡\n", nrow(df), nrow(py), sum(py$died)))
    cat(sprintf("  种族: NHW=%d(%.0f%%) NHB=%d(%.0f%%) Hisp=%d(%.0f%%) Other=%d(%.0f%%)\n",
                race_tab[1], 100*race_tab[1]/nrow(py),
                race_tab[2], 100*race_tab[2]/nrow(py),
                race_tab[3], 100*race_tab[3]/nrow(py),
                race_tab[4], 100*race_tab[4]/nrow(py)))
    
    saveRDS(py, ckpt)
    all_summary[[as.character(year)]] <- data.frame(
      year = year, n_persons = nrow(df), n_py = nrow(py), n_deaths = sum(py$died),
      pct_female = round(100*mean(df$sex==2), 1),
      pct_nhw  = round(100*mean(py$race_eth==1, na.rm=TRUE), 1),
      pct_nhb  = round(100*mean(py$race_eth==2, na.rm=TRUE), 1),
      pct_hisp = round(100*mean(py$race_eth==3, na.rm=TRUE), 1),
      pct_other= round(100*mean(py$race_eth==4, na.rm=TRUE), 1)
    )
  }
  if (length(all_summary) > 0) {
    summary_df <- do.call(rbind, all_summary)
    write.csv(summary_df, file.path(PY_DIR, "py_summary.csv"), row.names = FALSE)
    print(summary_df)
  }
  n_done <- length(list.files(PY_DIR, pattern = "^py_\\d{4}\\.rds$"))
  message(sprintf("\n===== 第 2 节完成: %d/33 个年份已展开 =====\n", n_done))
}

run_section2()


# =============================================================================
# 第 3 节: 合并人年数据 + 后分层加权 + 准泊松回归 (全因 + 10 类死因)
#   方法: 加权离散 Poisson —— 结局为加权死亡数 deaths_wt = sum(died*wgt_ps),
#         offset 为 log(加权人时 pt_wt), 不加 GLM weights; 准泊松 + HC3 稳健标准误
#         (未加权死亡数 deaths_obs 仅用于报告; 详见 2026-09-12 追加修订 R7)
#   检查点: results/pooled_ps.rds (约 2-3 GB, 已存在则直接加载跳过合并)
#   注意: 本节内存峰值约 10-12 GB, 建议 32 GB 内存
# =============================================================================

# 检查点版本标记: 规格变更后必须重建, 避免误用旧规格的 pooled_ps.rds
# v3: 标准人口改为官方 2000 年美国标准人口 (18+), 见修订 R9/R10
# v4: 后分层改为 WTFA 人口目标 x 年龄 x 性别 x 种族/族裔, 去截断 + Σ 断言 (修订 R12)
# v5 (2026-11-06): 加载 py 时去重 (publicid, cal_year) 并用 merged 权威字段回填
#                  mortstat/dodyear/dodqtr, 消除重复死亡行导致的死亡数不一致
POOLED_VERSION <- "v5_dedup_py"

run_section3 <- function() {
  pooled_ckpt <- file.path(RES_DIR, "pooled_ps.rds")
  
  if (file.exists(pooled_ckpt)) {
    pooled <- readRDS(pooled_ckpt)
    v <- attr(pooled, "pipeline_version")
    if (identical(v, POOLED_VERSION)) {
      cat("发现检查点 pooled_ps.rds (版本 ", v, "), 直接加载 (跳过合并与后分层)...\n", sep = "")
      need_build <- FALSE
    } else {
      cat(sprintf(paste0("检查点 pooled_ps.rds 版本为 '%s', 与当前所需 '%s' 不一致;\n",
                         "  已忽略旧检查点, 本次将重新合并与后分层 (结果会被覆盖)。\n"),
                  if (is.null(v)) "缺失" else v, POOLED_VERSION))
      rm(pooled); need_build <- TRUE
    }
  } else {
    need_build <- TRUE
  }
  
  if (need_build) {
    # ----- 3.1 加载并合并全部 33 年人年数据 -----
    cat("加载各年人年文件...\n")
    all_py <- list()
    for (yr in years_all) {
      f <- file.path(PY_DIR, sprintf("py_%d.rds", yr))
      if (!file.exists(f)) next
      py <- readRDS(f)
      # ---- 数据一致性修复 (2026-11-06): 旧 py 检查点可能存在重复人年行或
      #      mortstat/died 不一致 (实测 864 人出现 2 条 died=1 行; 242 人 died=1
      #      但 mortstat!=1)。以 merged 检查点 (每年 publicid 唯一) 的权威字段回填:
      #      (a) 删除重复的 (publicid, cal_year) 人年行;
      #      (b) 用 merged 的 mortstat/dodyear/dodqtr 覆盖 py 中的对应列;
      #      (c) 重新计算 died = mortstat==1 & dodyear==cal_year。
      mr_file <- file.path(MERGED_DIR, sprintf("nhis_%d_merged.rds", yr))
      if (file.exists(mr_file)) {
        mr <- readRDS(mr_file)
        mr <- mr[!duplicated(mr$publicid), c("publicid", "mortstat", "dodyear", "dodqtr")]
        py <- py[!duplicated(py[, c("publicid", "cal_year")]), ]
        py <- py[, setdiff(names(py), c("mortstat", "dodyear", "dodqtr"))]
        py <- merge(py, mr, by = "publicid", all.x = TRUE)
        py$died <- as.integer(py$mortstat == 1 & !is.na(py$dodyear) &
                                py$dodyear == py$cal_year)
      }
      # ----- R1 [C1] 官方权重选择 -----
      # WGT_NEW    : 仅 1987-2014 (person-level, 已校正死亡链接不合格者)
      # SA_WGT_NEW : 仅 1997-2018 (sample adult); 2015-2018 只有 sample adult
      #              参与死亡链接, 必须使用该权重
      # 1986       : 两权重均无, 官方建议使用 NHIS 的 WTFA 问卷权重
      py$wgt_base <- ifelse(!is.na(py$wgt_new)     & py$wgt_new     > 0, py$wgt_new,
                            ifelse(!is.na(py$sa_wgt_new)  & py$sa_wgt_new  > 0, py$sa_wgt_new,
                                   ifelse(!is.na(py$wtfa)        & py$wtfa        > 0, py$wtfa, NA_real_)))
      py <- py[!is.na(py$wgt_base) & py$wgt_base > 0, ]
      # 注意: 保留 t0/t1/follow_up 列, 第 6 节 Table 1 需要
      all_py[[as.character(yr)]] <- py[, c("publicid","srvy_yr","cal_year","sex",
                                           "age","age_grp","age_at_year","race_eth","educ3","wgt_base","pt","died",
                                           "mortstat","ucod_leading","diabetes","hyperten","dodyear","dodqtr",
                                           "t0","t1","follow_up")]
    }
    pooled <- do.call(rbind, all_py)
    rm(all_py); gc()
    cat(sprintf("合并后: %d 行人年, %d 死亡, %d 独立个体\n",
                nrow(pooled), sum(pooled$died), length(unique(pooled$publicid))))
    
    # 人年水平的年龄组 (按 attained age, 即该日历年时的年龄)
    pooled$age_grp_py <- cut(pooled$age_at_year,
                             breaks = AGE_BREAKS, labels = AGE_LABELS, right = TRUE)
    
    # ----- 3.2 后分层加权 (照 Cheng 2016 / Gregg 2018) -----
    # 目标 = NHIS WTFA 加权的美国成人人口, 维度 = 日历年 × 年龄组(8) × 性别(2) × 种族/族裔(4)
    #   目标表 code/standards/nhis_wtfa_targets.csv: 1986-2018 取自各年 NHIS 全部成人
    #   (非仅可链接子样本) 的 WTFA 加权人口, 2019 沿用 2018。
    # ps_factor = 目标人口 / 该格子加权样本量和  =>  加权后 Σw = 目标人口 (不截断)
    # 说明: 目标表来自"全部成人"而分析样本是"可链接成人", 两者子组支撑一致 (前者包含后者),
    #       故每个观测格子都能找到目标; 目标量纲=美国成人人口, 使结果成为人口尺度率。
    cat("计算后分层因子 (WTFA 目标, 含种族/族裔维度)...\n")
    tgt_file <- file.path(BASE_DIR, "code", "standards", "nhis_wtfa_targets.csv")
    if (!file.exists(tgt_file)) stop("找不到目标人口表: ", tgt_file)
    targets_wt <- read.csv(tgt_file, stringsAsFactors = FALSE)
    stopifnot(all(c("year", "age_grp", "sex", "race_eth", "target_population") %in%
                    names(targets_wt)))
    targets_wt$age_grp_py <- factor(targets_wt$age_grp, levels = AGE_LABELS)
    
    obs_pop <- pooled %>%
      group_by(cal_year, age_grp_py, sex, race_eth) %>%
      summarise(obs_w  = sum(wgt_base, na.rm = TRUE),
                obs_pt = sum(wgt_base * pt, na.rm = TRUE), .groups = "drop")
    
    ps_factors <- obs_pop %>%
      left_join(targets_wt[, c("year", "age_grp_py", "sex", "race_eth", "target_population")],
                by = c("cal_year" = "year", "age_grp_py" = "age_grp_py",
                       "sex" = "sex", "race_eth" = "race_eth")) %>%
      mutate(no_target = is.na(target_population),
             ps_factor = ifelse(!no_target & obs_w > 0, target_population / obs_w, 1.0),
             ps_factor = ifelse(is.finite(ps_factor) & ps_factor > 0, ps_factor, 1.0))
    
    n_no_target <- sum(ps_factors$no_target)
    if (n_no_target > 0)
      cat(sprintf("  提示: %d 个观测格子无目标人口 (其加权量占该年样本权重 %.3f%%), 这些格子 ps_factor=1\n",
                  n_no_target,
                  100 * sum(ps_factors$obs_w[ps_factors$no_target]) / sum(ps_factors$obs_w)))
    
    # ---- Σ 断言: (a) 每格加权后 Σw = 目标人口; (b) 每年 Σw = 当年目标总人口 ----
    cell_chk <- ps_factors %>%
      mutate(w_after = obs_w * ps_factor) %>%
      filter(!no_target) %>%
      mutate(rel_err = abs(w_after - target_population) / pmax(target_population, 1))
    yr_chk <- ps_factors %>%
      mutate(w_after = obs_w * ps_factor) %>%
      group_by(cal_year) %>%
      summarise(sum_w = sum(w_after),
                target = sum(target_population, na.rm = TRUE), .groups = "drop") %>%
      mutate(rel_err = abs(sum_w - target) / pmax(target, 1))
    cat(sprintf("  断言(a) 格级 |Σw-目标|/目标: 最大 %.3g, 中位 %.3g (n=%d)\n",
                max(cell_chk$rel_err), stats::median(cell_chk$rel_err), nrow(cell_chk)))
    cat(sprintf("  断言(b) 年级 |Σw-目标|/目标: 最大 %.3g (n=%d 年)\n",
                max(yr_chk$rel_err), nrow(yr_chk)))
    if (max(yr_chk$rel_err) > 1e-6) {
      bad <- yr_chk[order(-yr_chk$rel_err), ][1:3, ]
      cat("  偏差最大的年份: ",
          paste(sprintf("%d(%.2g)", bad$cal_year, bad$rel_err), collapse = ", "), "\n")
      cat("  (偏差来源于无目标格子的权重; 目标覆盖率 = ",
          sprintf("%.4f%%", 100 * sum(ps_factors$obs_w[!ps_factors$no_target]) / sum(ps_factors$obs_w)), ")\n", sep = "")
    }
    cat(sprintf("  ps_factor 范围 (未截断): %.4f - %.4f, 中位 %.4f\n",
                min(ps_factors$ps_factor), max(ps_factors$ps_factor),
                stats::median(ps_factors$ps_factor)))
    
    ps_factors_out <- ps_factors %>%
      select(cal_year, age_grp_py, sex, race_eth, obs_w, obs_pt, target_population, ps_factor)
    saveRDS(ps_factors_out, file.path(RES_DIR, "ps_factors.rds"))  # 供第 9 节复用
    
    pooled <- pooled %>%
      left_join(ps_factors_out[, c("cal_year", "age_grp_py", "sex", "race_eth", "ps_factor")],
                by = c("cal_year", "age_grp_py", "sex", "race_eth")) %>%
      mutate(
        ps_factor = ifelse(is.na(ps_factor), 1.0, ps_factor),
        wgt_ps    = wgt_base * ps_factor
      )
    
    # 验证: 后分层后粗率应接近美国全国水平
    for (yr_check in c(2000, 2005, 2010, 2015)) {
      d <- pooled[pooled$cal_year == yr_check, ]
      if (nrow(d) == 0) next
      rate_raw <- 1000 * sum(d$died * d$wgt_base, na.rm=TRUE) / sum(d$pt * d$wgt_base, na.rm=TRUE)
      rate_ps  <- 1000 * sum(d$died * d$wgt_ps,   na.rm=TRUE) / sum(d$pt * d$wgt_ps,   na.rm=TRUE)
      cat(sprintf("  日历年 %d: 原始粗率=%.2f, 后分层后=%.2f /1000 人年\n",
                  yr_check, rate_raw, rate_ps))
    }
    
    attr(pooled, "pipeline_version") <- POOLED_VERSION
    saveRDS(pooled, pooled_ckpt)
    cat("已保存检查点: ", pooled_ckpt, " (版本 ", POOLED_VERSION, ")\n", sep = "")
  }
  
  # ----- 3.3 聚合到单元格用于泊松回归 -----
  cat("\n聚合到回归单元格...\n")
  model_agg <- pooled %>%
    filter(!is.na(sex), !is.na(age_at_year), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
    mutate(
      sex_f      = factor(sex, levels = c(1L, 2L), labels = c("Male", "Female")),
      cal_year_c = (cal_year - 2002L) / 10,
      race_eth_f = factor(race_eth, levels = 1:4,
                          labels = c("NHW","NHB","Hispanic","Other")),
      educ3_f    = factor(educ3, levels = 1:3,
                          labels = c("LessHS","HS","College"))
    ) %>%
    group_by(sex_f, age_grp_py, race_eth_f, educ3_f, cal_year, cal_year_c) %>%
    summarise(
      deaths_obs = sum(died),                             # 未加权死亡数
      deaths_wt  = sum(died * wgt_ps, na.rm = TRUE),      # R7: 加权死亡数 (回归响应)
      pt_wt      = sum(pt * wgt_ps, na.rm = TRUE),        # 加权人时
      age_mean   = weighted.mean(age_at_year, wgt_ps, na.rm = TRUE),
      .groups    = "drop"
    ) %>%
    filter(pt_wt > 0, deaths_obs >= 0) %>%
    mutate(
      age_c = (age_mean - 50) / 10,
      log_pt_wt = log(pt_wt)
    )
  
  cat(sprintf("单元格数: %d, 总未加权死亡: %d\n",
              nrow(model_agg), sum(model_agg$deaths_obs)))
  
  # ----- 3.4 准泊松回归函数 -----
  run_poisson <- function(data, cause_label = "all-cause") {
    cat(sprintf("\n=== %s (死亡数=%d) ===\n", cause_label, sum(data$deaths_obs)))
    if (sum(data$deaths_obs) < 100) {
      cat("  死亡数过少, 跳过\n"); return(NULL)
    }
    # R7: 显式剔除模型变量缺失的格子, 并报告真正进入模型的死亡数
    vars_need <- c("deaths_wt","deaths_obs","sex_f","age_c","race_eth_f","educ3_f",
                   "cal_year_c","log_pt_wt")
    ok <- stats::complete.cases(data[, vars_need])
    n_drop_cells <- sum(!ok); d_drop <- sum(data$deaths_obs[!ok])
    data <- data[ok, , drop = FALSE]
    if (n_drop_cells > 0)
      cat(sprintf("  剔除缺失格子 %d 个 (死亡 %d); 进入模型死亡 %d\n",
                  n_drop_cells, d_drop, sum(data$deaths_obs)))
    # 模型假设日历年效应用三次多项式平滑捕捉
    fit <- tryCatch(
      glm(deaths_wt ~ sex_f + age_c + I(age_c^2) + race_eth_f + educ3_f +
            cal_year_c + I(cal_year_c^2) + I(cal_year_c^3) +
            offset(log_pt_wt),
          data = data, family = quasipoisson(link = "log")),
      error = function(e) { cat("  ERROR:", e$message, "\n"); NULL }
    )
    if (is.null(fit)) return(NULL)
    
    rob_se <- tryCatch(sqrt(diag(vcovHC(fit, type = "HC3"))),
                       error = function(e) sqrt(diag(vcov(fit))))
    coefs  <- coef(fit)
    
    # 男性 vs 女性 MRR = exp(-女性系数)
    sex_coef <- coefs["sex_fFemale"]
    sex_se   <- rob_se["sex_fFemale"]
    mrr_mf   <- exp(-sex_coef)
    ci_lo    <- exp(-(sex_coef + 1.96 * sex_se))
    ci_hi    <- exp(-(sex_coef - 1.96 * sex_se))
    p_val    <- 2 * stats::pnorm(-abs(sex_coef / sex_se))
    cat(sprintf("  男性 vs 女性 MRR: %.3f (95%% CI: %.3f-%.3f, p=%.4g)\n",
                mrr_mf, ci_lo, ci_hi, p_val))
    
    list(fit = fit, rob_se = rob_se, mrr_mf = mrr_mf, ci_lo = ci_lo,
         ci_hi = ci_hi, p_value = p_val, cause = cause_label,
         n_deaths = sum(data$deaths_obs), n_cells = nrow(data),
         n_drop_cells = n_drop_cells)
  }
  
  # ----- 3.5 全因死亡模型 -----
  res_allcause <- run_poisson(model_agg, "All-cause")
  
  # ----- 3.6 10 类死因别模型 -----
  results_list <- list(allcause = res_allcause)
  
  for (code in names(cause_labels)) {
    label <- cause_labels[code]
    yr_max <- cause_max_yr[[code]]
    cause_agg <- pooled %>%
      # R2: 该死因仅在可用年份内分析 (006-010 -> 1986-2014 队列)
      filter(srvy_yr <= yr_max) %>%
      filter(!is.na(sex), !is.na(age_at_year), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
      mutate(
        died_cause = as.integer(died == 1L & !is.na(ucod_leading) &
                                  ucod_leading == as.integer(code)),
        sex_f      = factor(sex, levels = c(1L, 2L), labels = c("Male", "Female")),
        cal_year_c = (cal_year - 2002L) / 10,
        race_eth_f = factor(race_eth, levels = 1:4,
                            labels = c("NHW","NHB","Hispanic","Other")),
        educ3_f    = factor(educ3, levels = 1:3,
                            labels = c("LessHS","HS","College"))
      ) %>%
      group_by(sex_f, age_grp_py, race_eth_f, educ3_f, cal_year, cal_year_c) %>%
      summarise(
        deaths_obs = sum(died_cause),
        deaths_wt  = sum(died_cause * wgt_ps, na.rm = TRUE),
        pt_wt      = sum(pt * wgt_ps, na.rm = TRUE),
        age_mean   = weighted.mean(age_at_year, wgt_ps, na.rm = TRUE),
        .groups    = "drop"
      ) %>%
      filter(pt_wt > 0) %>%
      mutate(age_c = (age_mean - 50) / 10, log_pt_wt = log(pt_wt))
    
    if (!is.null(yr_max) && yr_max < 2018)
      cat(sprintf("  [R2] %s 仅使用 1986-%d 队列 (2015-2018 公开文件未发布该死因)\n",
                  label, yr_max))
    res <- run_poisson(cause_agg, label)
    results_list[[code]] <- res
  }
  
  # ----- 3.7 汇总表 -----
  summary_rows <- list()
  for (nm in names(results_list)) {
    r <- results_list[[nm]]
    if (!is.null(r)) {
      summary_rows[[nm]] <- data.frame(
        cause    = r$cause,
        n_deaths = r$n_deaths,
        MRR_male_vs_female = round(r$mrr_mf, 3),
        CI_lo    = round(r$ci_lo, 3),
        CI_hi    = round(r$ci_hi, 3),
        p_value  = signif(r$p_value, 3),
        n_cells  = r$n_cells
      )
    }
  }
  summary_df <- do.call(rbind, summary_rows)
  cat("\n=== 汇总: 男性 vs 女性 MRR (按死因) ===\n")
  print(summary_df, row.names = FALSE)
  
  write.csv(summary_df, file.path(RES_DIR, "mrr_by_cause.csv"), row.names = FALSE)
  saveRDS(results_list, file.path(RES_DIR, "results_list.rds"))
  cat("\n===== 第 3 节完成 =====\n\n")
  invisible(pooled)
}

pooled <- run_section3()


# =============================================================================
# 第 4 节: 年龄标化死亡率 (ASMR) 与时间趋势
#   - 分性别×日历年的 ASMR (2000 年标准人口, 直接标化法)
#   - 含 性别×日历年 交互项的泊松模型 -> 各年调整后 MRR
#   - 10 类死因的分性别 ASMR 时间序列
#   - 4.4 分时期死因别 ASMR + 分时期调整后 MRR (Table 2, R10)
# =============================================================================

# ----- R10: 分时期分析的两个顶层辅助函数 (定义为顶层以便独立单元测试) -----

# 分时期/全期 ASMR 聚合: 输入需含 died_c, period, sex, age_grp_py, wgt_ps, pt 列;
# 方差沿用 4.3 节泊松近似 (var_rate = rate^2 / 未加权死亡数), 描述性 CI
compute_period_asmr <- function(d, std_pop) {
  d %>%
    filter(!is.na(sex), !is.na(age_grp_py), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
    group_by(period, sex, age_grp_py) %>%
    summarise(deaths_obs = sum(died_c, na.rm = TRUE),
              deaths_wt  = sum(died_c * wgt_ps, na.rm = TRUE),
              pt_wt      = sum(pt * wgt_ps, na.rm = TRUE),
              .groups = "drop") %>%
    mutate(rate = deaths_wt / pt_wt * 1000,
           var_rate = ifelse(deaths_obs > 0, rate^2 / deaths_obs, 0)) %>%
    join_std() %>%
    group_by(period, sex) %>%
    summarise(deaths  = sum(deaths_obs),
              asmr    = sum(rate * std_prop, na.rm = TRUE),
              asmr_se = sqrt(sum(std_prop^2 * var_rate, na.rm = TRUE)),
              .groups = "drop")
}

# 分时期调整后 MRR: 输入人年数据 (需含 died_c 列); 时期内日历年用线性项,
# 其余调整集 (年龄二次 + 种族 + 教育) 与第 3 节主分析相同; HC3 稳健 SE;
# 死亡数 < min_deaths 或模型失败时返回 NA 行 (ASMR/RD 仍照常报告)
run_poisson_period <- function(data_sub, min_deaths = 100) {
  n_d <- sum(data_sub$died_c, na.rm = TRUE)
  na_row <- data.frame(MRR = NA_real_, CI_lo = NA_real_, CI_hi = NA_real_,
                       p_value = NA_real_, n_deaths_model = n_d)
  if (n_d < min_deaths) return(na_row)
  agg <- data_sub %>%
    filter(!is.na(sex), !is.na(age_at_year), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
    mutate(sex_f = factor(sex, levels = c(1L, 2L), labels = c("Male","Female")),
           race_eth_f = factor(race_eth, levels = 1:4,
                               labels = c("NHW","NHB","Hispanic","Other")),
           educ3_f = factor(educ3, levels = 1:3,
                            labels = c("LessHS","HS","College"))) %>%
    group_by(sex_f, age_grp_py, race_eth_f, educ3_f, cal_year) %>%
    summarise(deaths_obs = sum(died_c, na.rm = TRUE),
              deaths_wt  = sum(died_c * wgt_ps, na.rm = TRUE),
              pt_wt      = sum(pt * wgt_ps, na.rm = TRUE),
              age_mean   = weighted.mean(age_at_year, wgt_ps, na.rm = TRUE),
              .groups = "drop") %>%
    filter(pt_wt > 0) %>%
    mutate(age_c = (age_mean - 50) / 10,
           cal_year_c = (cal_year - 2002L) / 10,
           log_pt_wt = log(pt_wt))
  vars_need <- c("deaths_wt","sex_f","age_c","race_eth_f","educ3_f",
                 "cal_year_c","log_pt_wt")
  agg <- agg[stats::complete.cases(agg[, vars_need]), , drop = FALSE]
  fit <- tryCatch(
    glm(deaths_wt ~ sex_f + age_c + I(age_c^2) + race_eth_f + educ3_f +
          cal_year_c + offset(log_pt_wt),
        data = agg, family = quasipoisson(link = "log")),
    error = function(e) NULL)
  if (is.null(fit)) return(na_row)
  rob_se <- tryCatch(sqrt(diag(vcovHC(fit, type = "HC3"))),
                     error = function(e) sqrt(diag(vcov(fit))))
  b  <- coef(fit)["sex_fFemale"]; se <- rob_se["sex_fFemale"]
  if (is.na(b) || is.na(se)) return(na_row)
  data.frame(MRR = exp(-b), CI_lo = exp(-(b + 1.96 * se)),
             CI_hi = exp(-(b - 1.96 * se)),
             p_value = 2 * stats::pnorm(-abs(b / se)),
             n_deaths_model = sum(agg$deaths_obs))
}

# 死因别逐年 adjusted MRR: 性别 x 日历年(三次) 交互模型, 预测逐年 MRR 及 95% CI
# 与 Figure 1B 的全因模型规格一致; 每个死因单独拟合
# 输入 data_sub 需含 died_c 列 (0/1); yr_seq 为该死因可用年份序列
run_poisson_cause_trend <- function(data_sub, cause_label, yr_seq) {
  agg <- data_sub %>%
    filter(!is.na(sex), !is.na(age_at_year), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
    mutate(sex_f = factor(sex, levels = c(1L, 2L), labels = c("Male","Female")),
           race_eth_f = factor(race_eth, levels = 1:4,
                               labels = c("NHW","NHB","Hispanic","Other")),
           educ3_f = factor(educ3, levels = 1:3,
                            labels = c("LessHS","HS","College"))) %>%
    group_by(sex_f, age_grp_py, race_eth_f, educ3_f, cal_year) %>%
    summarise(deaths_obs = sum(died_c, na.rm = TRUE),
              deaths_wt  = sum(died_c * wgt_ps, na.rm = TRUE),
              pt_wt      = sum(pt * wgt_ps, na.rm = TRUE),
              age_mean   = weighted.mean(age_at_year, wgt_ps, na.rm = TRUE),
              .groups = "drop") %>%
    filter(pt_wt > 0) %>%
    mutate(age_c = (age_mean - 50) / 10,
           cal_year_c = (cal_year - 2002L) / 10,
           log_pt_wt = log(pt_wt))
  if (sum(agg$deaths_obs) < 100) return(NULL)
  
  vars_need <- c("deaths_wt","sex_f","age_c","race_eth_f","educ3_f",
                 "cal_year_c","log_pt_wt")
  agg <- agg[stats::complete.cases(agg[, vars_need]), , drop = FALSE]
  
  fit <- tryCatch(
    glm(deaths_wt ~ sex_f * (cal_year_c + I(cal_year_c^2) + I(cal_year_c^3)) +
          age_c + I(age_c^2) + race_eth_f + educ3_f + offset(log_pt_wt),
        data = agg, family = quasipoisson(link = "log")),
    error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  
  V <- tryCatch(vcovHC(fit, type = "HC3"),
                error = function(e) vcov(fit))
  
  pred_years <- yr_seq
  pred_m <- data.frame(sex_f = factor("Male", levels = c("Male","Female")),
                       cal_year = pred_years, cal_year_c = (pred_years - 2002) / 10, age_c = 0,
                       race_eth_f = factor("NHW", levels = c("NHW","NHB","Hispanic","Other")),
                       educ3_f = factor("HS", levels = c("LessHS","HS","College")),
                       log_pt_wt = 0)
  pred_f <- pred_m
  pred_f$sex_f <- factor("Female", levels = c("Male","Female"))
  
  # model.matrix 列必须与 coef 对齐 (含 Intercept 与所有 dummy)
  X_m <- model.matrix(delete.response(terms(fit)), pred_m)
  X_f <- model.matrix(delete.response(terms(fit)), pred_f)
  cn  <- names(coef(fit))
  if (!all(cn %in% colnames(X_m)))
    stop("model.matrix 列与 coef 不匹配: ", setdiff(cn, colnames(X_m)))
  X_m <- X_m[, cn, drop = FALSE]
  X_f <- X_f[, cn, drop = FALSE]
  
  eta_m <- as.numeric(X_m %*% coef(fit))
  eta_f <- as.numeric(X_f %*% coef(fit))
  v_m   <- rowSums((X_m %*% V) * X_m)
  v_f   <- rowSums((X_f %*% V) * X_f)
  cov_mf <- rowSums((X_m %*% V) * X_f)   # 同一模型内 Male/Female 预测协方差
  log_mrr    <- eta_m - eta_f
  se_log_mrr <- sqrt(pmax(v_m + v_f - 2 * cov_mf, 0))
  
  out <- data.frame(
    cause   = cause_label,
    cal_year = pred_years,
    MRR     = exp(log_mrr),
    CI_lo   = exp(log_mrr - 1.96 * se_log_mrr),
    CI_hi   = exp(log_mrr + 1.96 * se_log_mrr),
    stringsAsFactors = FALSE)
  cat(sprintf("    [trend] %s: MRR range %.2f-%.2f\n",
              cause_label, min(out$MRR), max(out$MRR)))
  out
}

run_section4 <- function(pooled) {
  # ----- 4.1 分性别×日历年 ASMR -----
  # 注意: 分子必须用加权死亡数 deaths_wt = sum(died*wgt_ps),
  #       分母 pt_wt = sum(pt*wgt_ps) 是加权人年, 两者权重尺度必须一致,
  #       否则 ASMR 会缩小约 1/wgt 倍 (接近 0, 图 1A 会贴平在横轴上)。
  cat("\n计算分性别×日历年 ASMR...\n")
  asmr_cells <- pooled %>%
    filter(!is.na(sex), !is.na(age_grp_py), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
    group_by(sex, age_grp_py, cal_year) %>%
    summarise(deaths_obs = sum(died, na.rm = TRUE),
              deaths_wt  = sum(died * wgt_ps, na.rm = TRUE),
              pt_wt = sum(pt * wgt_ps, na.rm = TRUE), .groups = "drop") %>%
    mutate(rate_raw = deaths_wt / pt_wt * 1000,
           var_rate = ifelse(deaths_obs > 0, rate_raw^2 / deaths_obs, 0)) %>%
    join_std()
  
  asmr_by_sex_year <- asmr_cells %>%
    group_by(sex, cal_year) %>%
    summarise(asmr = sum(rate_raw * std_prop, na.rm = TRUE),
              asmr_se = sqrt(sum(std_prop^2 * var_rate, na.rm = TRUE)),
              total_deaths = sum(deaths_obs), .groups = "drop") %>%
    mutate(sex_label = ifelse(sex == 1, "Male", "Female"),
           ci_lo = pmax(asmr - 1.96 * asmr_se, 0),
           ci_hi = asmr + 1.96 * asmr_se)
  
  cat("ASMR 概览 (每 1000 人年):\n")
  print(asmr_by_sex_year %>% select(cal_year, sex_label, asmr) %>%
          pivot_wider(names_from = sex_label, values_from = asmr) %>%
          mutate(MRR_crude = Male / Female) %>% arrange(cal_year), n = 40)
  
  # 合理性检查: 成人全死因 ASMR 应在 5-20/1000 人年量级; 若 < 1 说明上游数据异常
  if (max(asmr_by_sex_year$asmr, na.rm = TRUE) < 1)
    stop("ASMR 异常接近 0 (最大值为 ",
         signif(max(asmr_by_sex_year$asmr, na.rm = TRUE), 3),
         ")。\n可能原因: pooled_ps.rds 由旧版脚本生成或数据不完整。\n",
         "请删除 results/ 目录下的中间文件后从第 1 节重新运行。")
  
  write.csv(asmr_by_sex_year, file.path(RES_DIR, "asmr_by_sex_year.csv"),
            row.names = FALSE)
  
  # ----- 4.2 时间趋势模型: 性别 × 日历年(三次多项式) 交互 -----
  cat("\n=== 时间趋势模型 ===\n")
  model_agg <- pooled %>%
    filter(!is.na(sex), !is.na(age_at_year), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
    mutate(
      sex_f = factor(sex, levels = c(1L, 2L), labels = c("Male", "Female")),
      cal_year_c = (cal_year - 2002L) / 10,
      race_eth_f = factor(race_eth, levels = 1:4,
                          labels = c("NHW","NHB","Hispanic","Other")),
      educ3_f = factor(educ3, levels = 1:3, labels = c("LessHS","HS","College"))
    ) %>%
    group_by(sex_f, age_grp_py, race_eth_f, educ3_f, cal_year, cal_year_c) %>%
    summarise(
      deaths_obs = sum(died, na.rm = TRUE),
      deaths_wt  = sum(died * wgt_ps, na.rm = TRUE),
      pt_wt = sum(pt * wgt_ps, na.rm = TRUE),
      age_mean = weighted.mean(age_at_year, wgt_ps, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    filter(pt_wt > 0) %>%
    mutate(age_c = (age_mean - 50) / 10, log_pt_wt = log(pt_wt))
  
  fit_trend <- glm(
    deaths_wt ~ sex_f * (cal_year_c + I(cal_year_c^2) + I(cal_year_c^3)) +
      age_c + I(age_c^2) + race_eth_f + educ3_f + offset(log_pt_wt),
    data = model_agg, family = quasipoisson(link = "log")
  )
  vcov_hc3 <- vcovHC(fit_trend, type = "HC3")
  ct <- coeftest(fit_trend, vcov = vcov_hc3)
  cat("交互项系数:\n")
  print(ct[grep("sex_f|cal_year", rownames(ct)), ])
  
  # 预测各年 MRR (参考类别: NHW, HS 教育, 平均年龄)
  pred_years <- 1986:2018
  pred_m <- data.frame(sex_f = factor("Male", levels = c("Male","Female")),
                       cal_year = pred_years, cal_year_c = (pred_years - 2002) / 10, age_c = 0,
                       race_eth_f = factor("NHW", levels = c("NHW","NHB","Hispanic","Other")),
                       educ3_f = factor("HS", levels = c("LessHS","HS","College")),
                       log_pt_wt = 0)
  pred_f <- pred_m
  pred_f$sex_f <- factor("Female", levels = c("Male","Female"))
  mrr_by_year <- data.frame(cal_year = pred_years,
                            MRR = exp(predict(fit_trend, newdata = pred_m, type = "link") -
                                        predict(fit_trend, newdata = pred_f, type = "link")))
  cat("\n各年调整后 MRR:\n"); print(mrr_by_year, digits = 3)
  write.csv(mrr_by_year, file.path(RES_DIR, "mrr_by_year.csv"), row.names = FALSE)
  
  # ----- 4.3 死因别 ASMR 时间序列 -----
  cat("\n计算死因别 ASMR...\n")
  asmr_cause_list <- list()
  for (code in names(cause_labels)) {
    label <- cause_labels[code]
    yr_max <- cause_max_yr[[code]]
    cells <- pooled %>%
      # R2 [C1]: 2015-2018 公开文件未发布 006-009; 010 口径在 2015-2018 不同
      filter(srvy_yr <= yr_max) %>%
      filter(!is.na(sex), !is.na(age_grp_py), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
      mutate(died_cause = as.integer(died == 1L & !is.na(ucod_leading) &
                                       ucod_leading == as.integer(code))) %>%
      group_by(sex, age_grp_py, cal_year) %>%
      summarise(deaths_cause = sum(died_cause, na.rm = TRUE),
                deaths_cause_wt = sum(died_cause * wgt_ps, na.rm = TRUE),
                pt_wt = sum(pt * wgt_ps, na.rm = TRUE), .groups = "drop") %>%
      # 95% CI: 年龄组泊松近似 var(rate_g) ≈ rate_g²/d_g
      #   (d_g = 未加权死亡数, 反映有效信息量; d_g = 0 的格子方差贡献为 0;
      #    未纳入复杂抽样设计效应, CI 略偏窄, 仅作描述性展示)
      mutate(rate_raw = deaths_cause_wt / pt_wt * 1000,
             var_rate = ifelse(deaths_cause > 0,
                               rate_raw^2 / deaths_cause, 0)) %>%
      join_std() %>%
      group_by(sex, cal_year) %>%
      summarise(asmr = sum(rate_raw * std_prop, na.rm = TRUE),
                asmr_se = sqrt(sum(std_prop^2 * var_rate, na.rm = TRUE)),
                total_deaths = sum(deaths_cause), .groups = "drop") %>%
      mutate(ci_lo = pmax(asmr - 1.96 * asmr_se, 0),
             ci_hi = asmr + 1.96 * asmr_se,
             cause = label, sex_label = ifelse(sex == 1, "Male", "Female"))
    asmr_cause_list[[code]] <- cells
    cat(sprintf("  %s: %s 死亡\n", label,
                formatC(sum(cells$total_deaths), format = "f",
                        digits = 0, big.mark = ",")))
  }
  asmr_cause_all <- bind_rows(asmr_cause_list)
  write.csv(asmr_cause_all, file.path(RES_DIR, "asmr_cause_by_sex_year.csv"),
            row.names = FALSE)
  
  # ----- 4.3b 死因别逐年 adjusted MRR (供 Figure 5) -----
  cat("\n计算死因别逐年 adjusted MRR (性别 x 日历年三次交互)...\n")
  mrr_cause_year_list <- list()
  for (code in names(cause_labels)) {
    label  <- cause_labels[code]
    yr_max <- cause_max_yr[[code]]
    d <- pooled %>%
      filter(srvy_yr <= yr_max) %>%
      mutate(died_c = as.integer(died == 1L & !is.na(ucod_leading) &
                                   ucod_leading == as.integer(code))) %>%
      filter(!is.na(sex), !is.na(age_at_year), !is.na(wgt_ps), wgt_ps > 0, pt > 0)
    r <- run_poisson_cause_trend(d, label, 1986:yr_max)
    if (!is.null(r)) {
      mrr_cause_year_list[[code]] <- r
    } else {
      cat(sprintf("  [skip] %s: 死亡数不足 100, 跳过逐年 adjusted MRR\n", label))
    }
  }
  mrr_cause_year <- bind_rows(mrr_cause_year_list)
  write.csv(mrr_cause_year, file.path(RES_DIR, "mrr_by_cause_year.csv"),
            row.names = FALSE)
  cat("  mrr_by_cause_year.csv 已保存\n")
  
  # ----- 4.4 分时期死因别 ASMR 与调整后 MRR (R10: Table 2, 仿 Gregg 2018) -----
  cat("\n计算分时期死因别 ASMR 与 MRR (供 Table 2)...\n")
  # 时期划分 (按人年所属日历年, right=TRUE): 首个时期较宽以累积早期稀疏队列的死亡数
  PERIOD_BREAKS <- c(1985, 1994, 1999, 2004, 2009, 2014, 2019)
  PERIOD_LABELS <- c("1986-94", "1995-99", "2000-04", "2005-09",
                     "2010-14", "2015-19")
  
  asmr_period_list <- list()
  mrr_period_list  <- list()
  for (code in c("allcause", names(cause_labels))) {
    if (code == "allcause") {
      label <- "All-cause"; yr_max <- 2018L
    } else {
      label <- cause_labels[code]; yr_max <- cause_max_yr[[code]]
    }
    # R2: 006-010 死因限 1986-2014 队列 (所有时期均适用, 含 2015-19 时期,
    #     该时期反映 1986-2014 队列的存活者, 表注中声明)
    d <- pooled %>% filter(srvy_yr <= yr_max)
    if (code == "allcause") {
      d <- d %>% mutate(died_c = died)
    } else {
      d <- d %>% mutate(died_c = as.integer(died == 1L & !is.na(ucod_leading) &
                                              ucod_leading == as.integer(code)))
    }
    d <- d %>% filter(!is.na(sex), !is.na(age_grp_py),
                      !is.na(wgt_ps), wgt_ps > 0, pt > 0)
    d$period <- as.character(cut(d$cal_year, breaks = PERIOD_BREAKS,
                                 labels = PERIOD_LABELS, right = TRUE))
    # 4.4a ASMR: 分时期 + 全期合并 (period = "Overall"; 各年按加权人年贡献加权)
    asmr_period_list[[code]] <- bind_rows(d, d %>% mutate(period = "Overall")) %>%
      compute_period_asmr(std_pop) %>%
      mutate(cause = label)
    # 4.4b 分时期调整后 MRR (Overall 行的 MRR 在第 8 节取第 3 节主分析结果)
    for (per in PERIOD_LABELS) {
      r <- run_poisson_period(d[d$period == per, ])
      mrr_period_list[[paste(code, per)]] <- data.frame(cause = label,
                                                        period = per, r)
    }
    cat(sprintf("  %s 完成\n", label))
  }
  asmr_period_all <- bind_rows(asmr_period_list)
  mrr_period_all  <- bind_rows(mrr_period_list)
  write.csv(asmr_period_all, file.path(RES_DIR, "asmr_cause_by_sex_period.csv"),
            row.names = FALSE)
  write.csv(mrr_period_all, file.path(RES_DIR, "mrr_by_cause_period.csv"),
            row.names = FALSE)
  cat("  asmr_cause_by_sex_period.csv 与 mrr_by_cause_period.csv 已保存\n")
  
  cat("\n===== 第 4 节完成 =====\n\n")
}

run_section4(pooled)


# =============================================================================
# 第 5 节: 分层分析 (按种族/年龄组/教育程度)
#   - 简化模型: sex + 年龄(二次) + 日历年(二次), 不含种族/教育项
#   - 年龄分层按 attained age (人年水平): 18-44 / 45-64 / 65+
#   - 每层要求死亡数 >= 200
#   - 说明: 各层内仍沿用第 3 节的后分层权重 (wgt_ps) 与加权死亡数响应,
#           即在子样本内重复同一套加权离散 Poisson 规格; 因此层间差异来自
#           "分层" 而非权重口径变化, 各层估计可相互比较
# =============================================================================

run_section5 <- function(pooled) {
  cat("\n=== 分层分析 ===\n")
  
  run_poisson_strat <- function(data_sub, label) {
    agg <- data_sub %>%
      filter(!is.na(sex), !is.na(age_at_year), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
      mutate(sex_f = factor(sex, levels = c(1L, 2L), labels = c("Male","Female")),
             cal_year_c = (cal_year - 2002L) / 10,
             race_eth_f = factor(race_eth, levels = 1:4,
                                 labels = c("NHW","NHB","Hispanic","Other")),
             educ3_f = factor(educ3, levels = 1:3,
                              labels = c("LessHS","HS","College"))) %>%
      group_by(sex_f, age_grp_py, race_eth_f, educ3_f, cal_year, cal_year_c) %>%
      summarise(deaths_obs = sum(died, na.rm = TRUE),
                deaths_wt  = sum(died * wgt_ps, na.rm = TRUE),
                pt_wt = sum(pt * wgt_ps, na.rm = TRUE),
                age_mean = weighted.mean(age_at_year, wgt_ps, na.rm = TRUE),
                .groups = "drop") %>%
      filter(pt_wt > 0) %>%
      mutate(age_c = (age_mean - 50) / 10, log_pt_wt = log(pt_wt))
    
    if (sum(agg$deaths_obs) < 200) return(NULL)
    
    fit <- tryCatch(
      glm(deaths_wt ~ sex_f + age_c + I(age_c^2) + cal_year_c + I(cal_year_c^2) +
            offset(log_pt_wt),
          data = agg, family = quasipoisson()),
      error = function(e) NULL)
    if (is.null(fit)) return(NULL)
    
    vc <- vcovHC(fit, "HC3")
    ct <- coeftest(fit, vcov = vc)
    idx <- which(rownames(ct) == "sex_fFemale")
    if (length(idx) == 0) return(NULL)
    
    est <- ct[idx, "Estimate"]
    se  <- ct[idx, "Std. Error"]
    # 直接输出男性 vs 女性 MRR = exp(-est)
    data.frame(stratum = label,
               MRR = exp(-est),
               CI_lo = exp(-(est + 1.96 * se)),
               CI_hi = exp(-(est - 1.96 * se)),
               n_deaths = sum(agg$deaths_obs))
  }
  
  # 按种族/民族分层
  race_labels <- c("1" = "Non-Hispanic White", "2" = "Non-Hispanic Black",
                   "3" = "Hispanic", "4" = "Other/Unknown")
  res_race <- bind_rows(lapply(names(race_labels), function(r) {
    run_poisson_strat(pooled %>% filter(race_eth == as.integer(r)), race_labels[r])
  }))
  
  # 按年龄组分层 (attained age, 人年水平)
  pooled$age_broad <- cut(pooled$age_at_year, breaks = c(17, 44, 64, Inf),
                          labels = c("18-44", "45-64", "65+"))
  age_labels <- c("18-44" = "Age 18-44", "45-64" = "Age 45-64", "65+" = "Age 65+")
  res_age <- bind_rows(lapply(names(age_labels), function(a) {
    run_poisson_strat(pooled %>% filter(age_broad == a), age_labels[a])
  }))
  
  # 按教育程度分层
  educ_labels <- c("1" = "Less than high school",
                   "2" = "High school/some college",
                   "3" = "College graduate+")
  res_educ <- bind_rows(lapply(names(educ_labels), function(e) {
    run_poisson_strat(pooled %>% filter(educ3 == as.integer(e)), educ_labels[e])
  }))
  
  results <- bind_rows(
    data.frame(group = "Race/Ethnicity", res_race),
    data.frame(group = "Age group", res_age),
    data.frame(group = "Education", res_educ)
  )
  print(results, digits = 3)
  write.csv(results, file.path(RES_DIR, "mrr_stratified_corrected.csv"),
            row.names = FALSE)
  cat("\n===== 第 5 节完成 =====\n\n")
}

run_section5(pooled)


# =============================================================================
# 第 6 节: Table 1 —— 基线特征 (按性别)
#   基线 = 每个个体的第一个人年记录; 加权比例使用 wgt_base (R5)
#   人年行 (R9) 来自全人年数据 pooled 的未加权 sum(pt), 而非 baseline
# =============================================================================

run_section6 <- function(pooled) {
  cat("\n=== Table 1: 基线特征 ===\n")
  
  # R5 [C5]: 基线特征描述的是入组时的队列构成, 应使用基线年抽样权重 wgt_base,
  #          而不是含年龄×性别后分层因子的 wgt_ps (后者会把基线年龄分布拉向
  #          2000 年标准人口: 旧版 18-24 岁被高估到 36%, 实际约 13%)
  baseline <- pooled %>%
    group_by(publicid) %>%
    slice_min(cal_year, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    filter(!is.na(wgt_base), wgt_base > 0) %>%
    mutate(w_base = wgt_base)
  
  cat("基线人数:", nrow(baseline), "\n")
  
  baseline$age_grp_base <- cut(baseline$age, breaks = AGE_BREAKS,
                               labels = AGE_LABELS, right = TRUE)
  
  # 加权百分比 (分母为全部权重, 含缺失值个体; 故教育三组合计略小于100%)
  wt_pct <- function(x, w) {
    tapply(w, x, sum, na.rm = TRUE) / sum(w, na.rm = TRUE) * 100
  }
  fmt1 <- function(x) format(round(x, 1), nsmall = 1)
  
  # 按性别与合计计算
  get_stats <- function(sub) {
    list(
      n        = nrow(sub),
      deaths_n = sum(sub$mortstat == 1, na.rm = TRUE),
      age_mean = weighted.mean(sub$age, sub$w_base, na.rm = TRUE),
      age_pct  = wt_pct(sub$age_grp_base, sub$w_base),
      race_pct = wt_pct(sub$race_eth, sub$w_base),
      educ_pct = wt_pct(sub$educ3, sub$w_base),
      died_pct = weighted.mean(sub$mortstat == 1, sub$w_base, na.rm = TRUE) * 100,
      fu_med   = median(sub$t1 - sub$t0, na.rm = TRUE),
      fu_q1    = quantile(sub$t1 - sub$t0, 0.25, na.rm = TRUE),
      fu_q3    = quantile(sub$t1 - sub$t0, 0.75, na.rm = TRUE)
    )
  }
  s_m <- get_stats(baseline[baseline$sex == 1, ])
  s_f <- get_stats(baseline[baseline$sex == 2, ])
  s_t <- get_stats(baseline)
  
  fmt_n <- function(n) format(n, big.mark = ",", scientific = FALSE)
  fmt_fu <- function(s) sprintf("%.1f (%.1f-%.1f)", s$fu_med, s$fu_q1, s$fu_q3)
  
  race_names <- c("Non-Hispanic White", "Non-Hispanic Black", "Hispanic",
                  "Other/Unknown")
  educ_names <- c("Less than high school", "High school/some college",
                  "College graduate+")
  
  rows <- list()
  add_row <- function(label, vm, vf, vt) {
    rows[[length(rows) + 1]] <<- data.frame(
      Characteristic = label, Male = vm, Female = vf, Total = vt,
      stringsAsFactors = FALSE)
  }
  
  add_row("N (unweighted)", fmt_n(s_m$n), fmt_n(s_f$n), fmt_n(s_t$n))
  add_row("Age, mean (years)", fmt1(s_m$age_mean), fmt1(s_f$age_mean),
          fmt1(s_t$age_mean))
  add_row("Age group (%)", "", "", "")
  for (i in seq_along(AGE_LABELS)) {
    add_row(paste0("  ", AGE_LABELS[i]),
            fmt1(s_m$age_pct[AGE_LABELS[i]]),
            fmt1(s_f$age_pct[AGE_LABELS[i]]),
            fmt1(s_t$age_pct[AGE_LABELS[i]]))
  }
  add_row("Race/ethnicity (%)", "", "", "")
  for (i in 1:4) {
    add_row(paste0("  ", race_names[i]),
            fmt1(s_m$race_pct[as.character(i)]),
            fmt1(s_f$race_pct[as.character(i)]),
            fmt1(s_t$race_pct[as.character(i)]))
  }
  add_row("Education (%)", "", "", "")
  for (i in 1:3) {
    add_row(paste0("  ", educ_names[i]),
            fmt1(s_m$educ_pct[as.character(i)]),
            fmt1(s_f$educ_pct[as.character(i)]),
            fmt1(s_t$educ_pct[as.character(i)]))
  }
  add_row("Deaths (unweighted, n)", fmt_n(s_m$deaths_n), fmt_n(s_f$deaths_n),
          fmt_n(s_t$deaths_n))
  add_row("Died by 2019, weighted (%)", fmt1(s_m$died_pct), fmt1(s_f$died_pct),
          fmt1(s_t$died_pct))
  add_row("Follow-up, median years (IQR)", fmt_fu(s_m), fmt_fu(s_f), fmt_fu(s_t))
  
  # ----- R9: 人年行 (来自全人年数据 pooled, 未加权; baseline 每人仅首条记录) -----
  py_by_sex <- pooled %>%
    group_by(sex) %>%
    summarise(py = sum(pt, na.rm = TRUE), .groups = "drop")
  py_m <- py_by_sex$py[py_by_sex$sex == 1]
  py_f <- py_by_sex$py[py_by_sex$sex == 2]
  py_t <- sum(pooled$pt, na.rm = TRUE)
  add_row("Total person-years of follow-up",
          fmt_n(round(py_m)), fmt_n(round(py_f)), fmt_n(round(py_t)))
  add_row("Mean follow-up per person, years",
          fmt1(py_m / s_m$n), fmt1(py_f / s_f$n), fmt1(py_t / s_t$n))
  
  # 口径脚注: 加权死亡比例 vs 未加权死亡/N; 以及 N 与可链接成人数之差
  # 注意: merge_summary.csv 在"全部年份均命中检查点"时不会被重写, 可能只含部分年份;
  # 因此直接对 33 个 merged 检查点求和, 得到可链接成人数.
  mf <- list.files(MERGED_DIR, pattern = "^nhis_\\d{4}_merged\\.rds$", full.names = TRUE)
  elig_total <- if (length(mf)) sum(vapply(mf, function(x) nrow(readRDS(x)), numeric(1))) else NA_real_
  n_excl <- if (is.finite(elig_total)) elig_total - nrow(baseline) else NA_real_
  add_row(sprintf(paste0("Note: Died by 2019 (%%) is weighted by the baseline sample weight; ",
                         "unweighted deaths/N = %.1f%% (men %.1f%%, women %.1f%%). ",
                         "N excludes %s linkage-eligible adults with missing or zero weights (eligible total %s)."),
                  100 * s_t$deaths_n / s_t$n, 100 * s_m$deaths_n / s_m$n,
                  100 * s_f$deaths_n / s_f$n, fmt_n(n_excl), fmt_n(elig_total)), "", "", "")
  
  table1 <- do.call(rbind, rows)
  names(table1) <- c("Characteristic",
                     sprintf("Male\n(n=%s)", fmt_n(s_m$n)),
                     sprintf("Female\n(n=%s)", fmt_n(s_f$n)),
                     sprintf("Total\n(n=%s)", fmt_n(s_t$n)))
  print(table1)
  # fileEncoding="UTF-8" 保证 Windows 下 Excel 打开不乱码
  write.csv(table1, file.path(TAB_DIR, "Table1_baseline_characteristics.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  cat("\n===== 第 6 节完成 =====\n\n")
}

run_section6(pooled)


# =============================================================================
# 第 7 节: 敏感性分析 (5 种设定)
#   1. 主分析 (全队列)
#   2. 排除随访前 2 年
#   3. 仅 1997-2018 队列 (NHIS 重新设计后)
#   4. 仅 1986-2014 队列 (10 类死因均可用)
#   5. 不加权分析 (offset 为未加权人时, 无 GLM 权重)
#   注意: 表中 n_rows 为各自 data_sub 的行数 (主分析取 pooled 行数, 其余为筛选后
#         的行数), 不同设定之间不可直接比较; n_deaths 为进入模型的未加权死亡数
# =============================================================================

run_section7 <- function(pooled) {
  cat("\n=== 敏感性分析 ===\n")
  
  # 敏感性分析使用更细的单岁年龄聚合 (sex × 单岁年龄 × 种族 × 教育 × 日历年),
  # 与主分析的8组年龄聚合互为印证
  run_sens_weighted <- function(data_sub, label) {
    agg <- data_sub %>%
      filter(!is.na(sex), !is.na(age_at_year), !is.na(wgt_ps), wgt_ps > 0, pt > 0) %>%
      mutate(
        sex_f = factor(sex, levels = c(1L, 2L), labels = c("Male","Female")),
        race_eth_f = factor(race_eth, levels = 1:4,
                            labels = c("NHW","NHB","Hispanic","Other")),
        educ3_f = factor(educ3, levels = 1:3, labels = c("LessHS","HS","College"))
      ) %>%
      group_by(sex_f, age_at_year, race_eth_f, educ3_f, cal_year) %>%
      summarise(deaths_obs = sum(died, na.rm = TRUE),
                deaths_wt  = sum(died * wgt_ps, na.rm = TRUE),
                pt_wt = sum(pt * wgt_ps, na.rm = TRUE),
                .groups = "drop") %>%
      filter(pt_wt > 0) %>%
      mutate(age_c = (age_at_year - 50) / 10,
             cal_year_c = (cal_year - 2002L) / 10,
             log_pt_wt = log(pt_wt))
    
    fit <- glm(deaths_wt ~ sex_f + age_c + I(age_c^2) + race_eth_f + educ3_f +
                 cal_year_c + I(cal_year_c^2) + I(cal_year_c^3) +
                 offset(log_pt_wt),
               data = agg, family = quasipoisson(link = "log"))
    rob_se <- sqrt(diag(vcovHC(fit, type = "HC3")))
    est <- coef(fit)["sex_fFemale"]; se <- rob_se["sex_fFemale"]
    data.frame(sensitivity = label, MRR = exp(-est),
               CI_lo = exp(-(est + 1.96 * se)), CI_hi = exp(-(est - 1.96 * se)),
               n_deaths = sum(agg$deaths_obs), n_rows = nrow(data_sub))
  }
  
  # 不加权: 未加权死亡 + 未加权人时 offset, 无 GLM 权重
  run_sens_unweighted <- function(data_sub, label) {
    agg <- data_sub %>%
      filter(!is.na(sex), !is.na(age_at_year), pt > 0) %>%
      mutate(
        sex_f = factor(sex, levels = c(1L, 2L), labels = c("Male","Female")),
        race_eth_f = factor(race_eth, levels = 1:4,
                            labels = c("NHW","NHB","Hispanic","Other")),
        educ3_f = factor(educ3, levels = 1:3, labels = c("LessHS","HS","College"))
      ) %>%
      group_by(sex_f, age_at_year, race_eth_f, educ3_f, cal_year) %>%
      summarise(deaths_obs = sum(died, na.rm = TRUE),
                pt_sum = sum(pt, na.rm = TRUE),
                .groups = "drop") %>%
      filter(pt_sum > 0) %>%
      mutate(age_c = (age_at_year - 50) / 10,
             cal_year_c = (cal_year - 2002L) / 10,
             log_pt = log(pt_sum))
    
    fit <- glm(deaths_obs ~ sex_f + age_c + I(age_c^2) + race_eth_f + educ3_f +
                 cal_year_c + I(cal_year_c^2) + I(cal_year_c^3) +
                 offset(log_pt),
               data = agg, family = quasipoisson(link = "log"))
    rob_se <- sqrt(diag(vcovHC(fit, type = "HC3")))
    est <- coef(fit)["sex_fFemale"]; se <- rob_se["sex_fFemale"]
    data.frame(sensitivity = label, MRR = exp(-est),
               CI_lo = exp(-(est + 1.96 * se)), CI_hi = exp(-(est - 1.96 * se)),
               n_deaths = sum(agg$deaths_obs), n_rows = nrow(data_sub))
  }
  
  sens_list <- list()
  # [1/5] 主分析: 直接取第 3 节全因模型结果 (8 组年龄聚合 + HC3)
  cat("  [1/5] 主分析 (全队列, 取第 3 节全因模型结果)...\n")
  mrr_cause <- read.csv(file.path(RES_DIR, "mrr_by_cause.csv"))
  prim <- mrr_cause[mrr_cause$cause == "All-cause", ]
  sens_list[[1]] <- data.frame(
    sensitivity = "Primary analysis (full cohort)",
    MRR = prim$MRR_male_vs_female, CI_lo = prim$CI_lo, CI_hi = prim$CI_hi,
    n_deaths = prim$n_deaths, n_rows = nrow(pooled))
  cat("  [2/5] 排除随访前 2 年...\n")
  sens_list[[2]] <- run_sens_weighted(
    pooled %>% filter(cal_year >= srvy_yr + 2),
    "Exclude first 2 years of follow-up")
  cat("  [3/5] 仅 1997-2018 队列...\n")
  sens_list[[3]] <- run_sens_weighted(
    pooled %>% filter(srvy_yr >= 1997), "Restrict to 1997-2018 cohorts")
  cat("  [4/5] 仅 1986-2014 队列...\n")
  sens_list[[4]] <- run_sens_weighted(
    pooled %>% filter(srvy_yr <= 2014), "Restrict to 1986-2014 cohorts")
  cat("  [5/5] 不加权分析...\n")
  sens_list[[5]] <- run_sens_unweighted(pooled, "Unweighted analysis")
  
  sens_df <- bind_rows(sens_list)
  print(sens_df, digits = 3)
  write.csv(sens_df, file.path(TAB_DIR, "Table_S1_sensitivity_analyses.csv"),
            row.names = FALSE)
  cat("\n===== 第 7 节完成 =====\n\n")
}

run_section7(pooled)

# 释放大对象内存 (第 8 节只需要 CSV 结果)
rm(pooled); gc()


# =============================================================================
# 第 8 节: 图表绘制 (ggplot2) —— Figure 1-4 + Table 2-3
#   输入: results/ 下的 CSV (第 3-5 节生成)
#   输出: results/figures/Figure1-4.{png,svg}, results/tables/Table2-3.csv
# =============================================================================

run_section8 <- function() {
  suppressPackageStartupMessages({library(ggplot2); library(svglite)})
  
  asmr       <- read.csv(file.path(RES_DIR, "asmr_by_sex_year.csv"))
  if (!"asmr_se" %in% names(asmr))
    stop("asmr_by_sex_year.csv 缺少 asmr_se 列; 请先重跑第 4 节以生成 95% CI")
  mrr_cause  <- read.csv(file.path(RES_DIR, "mrr_by_cause.csv"))
  mrr_year   <- read.csv(file.path(RES_DIR, "mrr_by_year.csv"))
  mrr_cause_year <- read.csv(file.path(RES_DIR, "mrr_by_cause_year.csv"))
  if (!all(c("cause","cal_year","MRR","CI_lo","CI_hi") %in% names(mrr_cause_year)))
    stop("mrr_by_cause_year.csv 列不全; 请先重跑第 4 节")
  asmr_cause <- read.csv(file.path(RES_DIR, "asmr_cause_by_sex_year.csv"))
  strat      <- read.csv(file.path(RES_DIR, "mrr_stratified_corrected.csv"))
  cat("结果数据已加载\n")
  
  # 数据诊断: 成人全死因 ASMR 应在 5-20/1000 人年量级; 若 < 1 说明
  # asmr CSV 由旧版有 bug 的代码生成 (分子未加权), 需重跑第 4 节
  cat(sprintf("ASMR 范围: %.2f - %.2f (每 1000 人年)\n",
              min(asmr$asmr), max(asmr$asmr)))
  if (max(asmr$asmr, na.rm = TRUE) < 1)
    stop("ASMR 异常接近 0, asmr_by_sex_year.csv 异常。\n",
         "请用新版代码重新运行第 4 节 (分子需为加权死亡数 deaths_wt)。")
  
  theme_pub <- theme_classic(base_size = 11, base_family = FONT_FAMILY) +
    theme(plot.title = element_text(face = "bold", size = 12),
          legend.position = "right",
          legend.background = element_blank())
  
  save_fig <- function(p, name, w, h) {
    ggsave(file.path(FIG_DIR, paste0(name, ".png")), p,
           width = w, height = h, dpi = 300)
    ggsave(file.path(FIG_DIR, paste0(name, ".svg")), p,
           width = w, height = h, device = svglite::svglite)
    cat(sprintf("%s 已保存\n", name))
  }
  
  # ----- Figure 1: 分性别 ASMR 趋势 + 男女死亡率比 -----
  ## 因为 Adjusted MRR 不是每年单独估计的，而是从一个含“性别 × 日历年三次多项式”的单一模型里预测出来的。三次多项式本身是光滑函数，所以画出来就是一条平滑曲线
  asmr_plot <- asmr %>% filter(cal_year >= 1986, cal_year <= 2018)
  male   <- asmr_plot %>% filter(sex_label == "Male")   %>% arrange(cal_year)
  female <- asmr_plot %>% filter(sex_label == "Female") %>% arrange(cal_year)
  
  p1a <- ggplot(asmr_plot, aes(x = cal_year, y = asmr,
                               color = sex_label, shape = sex_label)) +
    geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi, fill = sex_label),
                alpha = 0.18, colour = NA) +
    geom_line(linewidth = 1.0) +
    geom_point(size = 1.8) +
    scale_color_manual(values = c("Male" = COL_MALE, "Female" = COL_FEMALE)) +
    scale_fill_manual(values = c("Male" = COL_MALE, "Female" = COL_FEMALE)) +
    scale_shape_manual(values = c("Male" = 16, "Female" = 15)) +
    annotate("text", x = 2018.4, y = tail(male$asmr, 1),
             label = sprintf("%.1f", tail(male$asmr, 1)),
             color = COL_MALE, hjust = 0, size = 3.5, family = FONT_FAMILY) +
    annotate("text", x = 2018.4, y = tail(female$asmr, 1),
             label = sprintf("%.1f", tail(female$asmr, 1)),
             color = COL_FEMALE, hjust = 0, size = 3.5, family = FONT_FAMILY) +
    coord_cartesian(xlim = c(1985, 2020), ylim = c(0, 18)) +
    labs(x = "Calendar year",
         y = "Age-standardized mortality rate\n(per 1,000 person-years)",
         title = "A. Age-standardized mortality rates by sex") +
    theme_pub +
    theme(legend.position = c(0.85, 0.85), legend.title = element_blank(),
          plot.title = element_text(hjust = -0.15))
  
  ratio <- data.frame(cal_year = male$cal_year, ratio = male$asmr / female$asmr)
  mrr_yr_plot <- mrr_year %>% filter(cal_year >= 1986, cal_year <= 2018)
  
  p1b <- ggplot() +
    geom_line(data = ratio, aes(x = cal_year, y = ratio,
                                color = "Crude ASMR ratio"),
              linewidth = 1.0) +
    geom_point(data = ratio, aes(x = cal_year, y = ratio,
                                 color = "Crude ASMR ratio"),
               shape = 18, size = 1.8) +
    geom_line(data = mrr_yr_plot, aes(x = cal_year, y = MRR,
                                      color = "Adjusted MRR (Poisson)"),
              linewidth = 0.9, linetype = "dashed") +
    geom_hline(yintercept = 1.0, linetype = "dotted", alpha = 0.5) +
    scale_color_manual(values = c("Crude ASMR ratio" = COL_ACCENT,
                                  "Adjusted MRR (Poisson)" = COL_MALE)) +
    coord_cartesian(xlim = c(1985, 2020), ylim = c(1.0, 2.5)) +
    labs(x = "Calendar year", y = "Male-to-female mortality rate ratio",
         title = "B. Male-to-female mortality rate ratio over time") +
    theme_pub +
    theme(legend.position = c(0.98, 0.98), legend.justification = c(1, 1),
          legend.title = element_blank(), plot.title = element_text(hjust = -0.15))
  
  p1 <- p1a + p1b + patchwork::plot_layout(ncol = 2)
  save_fig(p1, "Figure1_ASMR_trends", 14, 6)
  print(p1)
  
  # ----- Figure 2: 死因别 MRR 森林图 -----
  #   第一行: All-cause 单独展示 (带 95% CI 误差线与数值), 分隔线以下为 10 个死因
  causes_plot <- mrr_cause %>% filter(cause != "All-cause") %>%
    arrange(MRR_male_vs_female) %>%
    mutate(y = row_number(),
           sig = ifelse(CI_lo > 1.0, "Male excess (CI excludes 1.0)",
                        ifelse(CI_hi < 1.0, "Female excess (CI excludes 1.0)",
                               "No significant difference")))
  allcause_row <- mrr_cause %>% filter(cause == "All-cause")
  allcause_mrr <- allcause_row$MRR_male_vs_female[1]
  n_causes <- nrow(causes_plot)
  y_allcause <- n_causes + 1          # All-cause 行位置 (顶部, 与死因区间隔 1 行)
  
  allcause_pt <- data.frame(
    y = y_allcause, MRR = allcause_mrr,
    CI_lo = allcause_row$CI_lo[1], CI_hi = allcause_row$CI_hi[1])
  
  y_breaks <- c(causes_plot$y, y_allcause)
  y_labels <- c(causes_plot$cause, "All-cause (overall)")
  y_face   <- ifelse(y_breaks == y_allcause, "bold", "plain")
  
  p2 <- ggplot(causes_plot, aes(x = MRR_male_vs_female, y = y)) +
    geom_vline(xintercept = 1.0, linetype = "dashed", alpha = 0.7) +
    geom_errorbar(aes(xmin = CI_lo, xmax = CI_hi),
                  orientation = "y", width = 0,
                  color = "#333333", linewidth = 0.7) +
    geom_point(aes(color = sig), size = 3) +
    # All-cause 行: 红色菱形点 + 误差线, 突出显示
    geom_errorbar(data = allcause_pt,
                  aes(x = MRR, xmin = CI_lo, xmax = CI_hi, y = y),
                  orientation = "y", width = 0,
                  color = "black", linewidth = 0.7, inherit.aes = FALSE) +
    geom_point(data = allcause_pt, aes(x = MRR, y = y),
               shape = 16, size = 3, color = "#CC2222", inherit.aes = FALSE) +
    # CI 文本固定在右侧一栏 (含 All-cause 行)
    geom_text(aes(x = 3.0,
                  label = sprintf("%.2f (%.2f-%.2f)",
                                  MRR_male_vs_female, CI_lo, CI_hi)),
              hjust = 0, size = 3.2, color = "black", family = FONT_FAMILY) +
    geom_text(data = allcause_pt,
              aes(x = 3.0, y = y,
                  label = sprintf("%.2f (%.2f-%.2f)", MRR, CI_lo, CI_hi)),
              hjust = 0, size = 3.2, color = "black",
              family = FONT_FAMILY, inherit.aes = FALSE) +
    scale_y_continuous(breaks = y_breaks, labels = y_labels) +
    scale_color_manual(values = c("Male excess (CI excludes 1.0)" = "#CC2222",
                                  "Female excess (CI excludes 1.0)" = "#2222CC",
                                  "No significant difference" = "#888888")) +
    coord_cartesian(xlim = c(0.7, 3.6), ylim = c(0.5, y_allcause + 0.5)) +
    labs(x = "Male-to-female mortality rate ratio (95% CI)", y = NULL,
         title = "Male-to-female mortality rate ratio by cause of death",
         subtitle = "NHIS 1986-2018, follow-up through 2019",
         caption = "* Cause codes 006-010: data available for 1986-2014 only.",
         color = NULL) +
    theme_pub +
    theme(legend.position = "bottom",
          axis.text.y = element_text(face = "plain"))
  save_fig(p2, "Figure2_MRR_by_cause", 11, 7.5)
  print(p2)
  
  # ----- Figure 3: 全部 10 个死因别 ASMR 时间序列 (3 列 x 4 行) -----
  # 面板按 UCOD 死因编码 001-010 顺序排列; 95% CI 以半透明色带展示
  if (!all(c("ci_lo", "ci_hi") %in% names(asmr_cause)))
    stop("asmr_cause_by_sex_year.csv 缺少 ci_lo/ci_hi 列。\n",
         "请用新版代码重新运行第 4 节以生成置信区间。")
  cause_order <- unname(cause_labels)   # 001 -> 010
  
  # 前五类 (001-005): 1986-2018 = 33 年; 006-010: 1986-2014 = 29 年
  # (2015-2018 队列的公开文件未发布 006-009, 010 的口径也不同)
  full_causes <- unname(cause_labels[1:5])
  partial_causes_cal <- unname(cause_labels[6:10])
  asmr_c <- asmr_cause %>%
    filter(cal_year >= 1986) %>%
    filter((cause %in% full_causes    & cal_year <= 2018) |
             (cause %in% partial_causes_cal & cal_year <= 2014)) %>%
    mutate(cause = factor(cause, levels = cause_order))
  
  p3 <- ggplot(asmr_c, aes(x = cal_year, y = asmr,
                           color = sex_label, shape = sex_label)) +
    geom_ribbon(aes(ymin = ci_lo, ymax = ci_hi, fill = sex_label),
                alpha = 0.2, colour = NA) +
    geom_line(linewidth = 0.9) +
    geom_point(size = 1.2) +
    facet_wrap(~ cause, ncol = 3, scales = "free_y") +
    scale_color_manual(values = c("Male" = COL_MALE, "Female" = COL_FEMALE)) +
    scale_fill_manual(values = c("Male" = COL_MALE, "Female" = COL_FEMALE)) +
    scale_shape_manual(values = c("Male" = 16, "Female" = 15)) +
    scale_x_continuous(breaks = c(1990, 2000, 2010)) +
    labs(x = "Year", y = "ASMR (per 1,000 PY)",
         title = "Age-standardized cause-specific mortality rates by sex",
         subtitle = "NHIS 1986-2018, follow-up through 2019; causes 006-010 shown through 2014",
         caption = "Cause codes 006-010: public-use data available for the 1986-2014 cohorts only.") +
    theme_pub +
    theme(legend.position = "top", legend.title = element_blank(),
          strip.text = element_text(face = "bold", size = 10),
          axis.text.x = element_text(angle = 0, vjust = 1, hjust = 0.5, size = 6.5),
          plot.title = element_text(hjust = 0.5),
          plot.subtitle = element_text(hjust = 0.5))
  save_fig(p3, "Figure3_cause_specific_ASMR", 15, 12)
  print(p3)
  
  # ----- Figure 4: 分层 MRR 森林图 -----
  group_order <- c("Race/Ethnicity", "Age group", "Education")
  y_labels <- c(); y_pos <- c(); y_rows <- list(); y <- 0
  for (grp in group_order) {
    sub <- strat %>% filter(group == grp)
    if (nrow(sub) == 0) next
    y <- y + 1                                  # 组标题行
    y_labels <- c(y_labels, grp); y_pos <- c(y_pos, y)
    for (j in seq_len(nrow(sub))) {
      y <- y + 1
      y_labels <- c(y_labels, paste0("  ", sub$stratum[j]))
      y_pos <- c(y_pos, y)
      y_rows[[length(y_rows) + 1]] <- data.frame(
        y = y, MRR = sub$MRR[j], CI_lo = sub$CI_lo[j], CI_hi = sub$CI_hi[j])
    }
    y <- y + 0.5
  }
  strat_pts <- bind_rows(y_rows)
  y_map <- data.frame(y = y_pos, label = y_labels)
  is_header <- !grepl("^  ", y_labels)
  
  p4 <- ggplot(strat_pts, aes(x = MRR, y = y)) +
    geom_vline(xintercept = 1.0, linetype = "dashed", alpha = 0.7) +
    geom_vline(xintercept = allcause_mrr, linetype = "dotted",
               color = COL_ACCENT, linewidth = 0.9) +
    geom_errorbar(aes(xmin = CI_lo, xmax = CI_hi),
                  orientation = "y", width = 0,
                  color = COL_MALE, linewidth = 0.7) +
    geom_point(color = COL_MALE, size = 2.8) +
    # CI 文本固定在右侧一栏, 避免与参考线重叠
    geom_text(aes(x = 2.25,
                  label = sprintf("%.2f (%.2f-%.2f)", MRR, CI_lo, CI_hi)),
              hjust = 0, size = 3.2, color = "#333333", family = FONT_FAMILY) +
    scale_y_continuous(breaks = y_map$y, labels = y_map$label,
                       trans = "reverse") +
    coord_cartesian(xlim = c(0.9, 2.5)) +
    labs(x = "Male-to-female mortality rate ratio (95% CI)", y = NULL,
         title = "Stratified male-to-female mortality rate ratios",
         subtitle = "NHIS 1986-2018, follow-up through 2019") +
    annotate("text", x = allcause_mrr, y = max(strat_pts$y) + 0.8,
             label = sprintf("Overall MRR = %.2f", allcause_mrr),
             color = COL_ACCENT, size = 3.5, hjust = -0.05,
             family = FONT_FAMILY) +
    theme_pub +
    theme(axis.text.y = element_text(face = "plain"))
  save_fig(p4, "Figure4_stratified_MRR", 10, 8)
  print(p4)
  
  # ----- Figure 5: cause-specific adjusted MRR (逐年, 平滑) + crude ASMR ratio -----
  # adjusted MRR 来自 mrr_by_cause_year.csv (每个死因一个 性别 x 日历年三次交互模型,
  # 预测逐年 MRR 及其 95% CI), 与 Figure 1B 视觉语言一致;
  # crude ASMR ratio 仍为逐年 Male/Female ASMR 比值。
  mrr_cause_year_plot <- mrr_cause_year %>%
    filter(cal_year >= 1986, cal_year <= 2018) %>%
    mutate(cause = factor(cause, levels = cause_order))
  asmr_ratio_plot <- asmr_cause %>%
    filter(cal_year >= 1986, cause != "All-cause") %>%
    filter(cal_year <= ifelse(cause %in% unname(cause_labels[6:10]), 2014, 2018)) %>%
    select(cause, cal_year, sex_label, asmr) %>%
    pivot_wider(names_from = sex_label, values_from = asmr) %>%
    mutate(ratio = Male / Female,
           cause = factor(cause, levels = cause_order))
  
  p5 <- ggplot(asmr_ratio_plot, aes(x = cal_year, y = ratio)) +
    # adjusted MRR 逐年 95% CI 带 (半透明蓝) — 不再延伸到 2018, 006-010 止于 2014
    geom_ribbon(data = mrr_cause_year_plot,
                aes(x = cal_year, ymin = CI_lo, ymax = CI_hi),
                fill = COL_MALE, alpha = 0.12, inherit.aes = FALSE) +
    # adjusted MRR 逐年平滑曲线 (蓝虚线)
    geom_line(data = mrr_cause_year_plot,
              aes(x = cal_year, y = MRR, color = "Adjusted MRR (annual, Poisson)"),
              linetype = "dashed", linewidth = 0.9, inherit.aes = FALSE) +
    # crude ASMR ratio 逐年 (绿实线 + 点)
    geom_line(aes(color = "Crude ASMR ratio (annual)"), linewidth = 0.9) +
    geom_point(aes(color = "Crude ASMR ratio (annual)"), size = 1.2) +
    geom_hline(yintercept = 1.0, linetype = "dotted", alpha = 0.5) +
    facet_wrap(~ cause, ncol = 3, scales = "free_y") +
    scale_color_manual(values = c(
      "Crude ASMR ratio (annual)"      = COL_ACCENT,
      "Adjusted MRR (annual, Poisson)" = COL_MALE)) +
    labs(x = "Calendar year", y = "Male-to-female mortality rate ratio",
         title = "Cause-specific mortality: crude ASMR ratio vs adjusted MRR over time",
         subtitle = paste("Green solid = crude annual ASMR ratio;",
                          "blue dashed = adjusted MRR from sex x calendar-year (cubic) interaction;",
                          "blue band = 95% CI of adjusted MRR"),
         color = NULL,
         caption = paste("Adjusted MRR: weighted discrete Poisson, adjusted for age (quadratic),",
                         "race/ethnicity, and education; HC3 robust SE; 95% CI via delta method on",
                         "the log scale (Male - Female). Cause codes 006-010 available through 2014 only.")) +
    theme_pub +
    theme(legend.position = "top",
          legend.title = element_blank(),
          strip.text = element_text(face = "bold", size = 10),
          plot.title = element_text(hjust = 0.5),
          plot.subtitle = element_text(hjust = 0.5, size = 9),
          plot.caption = element_text(size = 8, hjust = 0))
  save_fig(p5, "Figure5_cause_MRR_ratio", 15, 12)
  print(p5)
  
  # ----- Table 2: 分时期死因别 死亡数/ASMR/MRR/RD (R10, 仿 Gregg 2018 Lancet) -----
  #   死亡数 = 未加权观测死亡; ASMR = 2000 标准人口直接标化 (/1000 PY);
  #   分时期 MRR = 时期内调整模型 (线性日历年项); Overall 行 MRR 取第 3 节主分析;
  #   RD = ASMR_M - ASMR_F, delta 法 CI (与 ASMR CI 同为描述性, 不含设计效应)
  asmr_per <- read.csv(file.path(RES_DIR, "asmr_cause_by_sex_period.csv"))
  mrr_per  <- read.csv(file.path(RES_DIR, "mrr_by_cause_period.csv"))
  
  aw <- asmr_per %>%
    mutate(sex_label = ifelse(sex == 1, "M", "F")) %>%
    select(cause, period, sex_label, deaths, asmr, asmr_se) %>%
    pivot_wider(names_from = sex_label, values_from = c(deaths, asmr, asmr_se),
                names_sep = "_")
  
  # Overall 行的 MRR 取主分析 (第 3 节, 三次日历年项), 与 Figure 2/摘要一致
  mrr_overall <- mrr_cause %>%
    transmute(cause = cause, period = "Overall",
              MRR = MRR_male_vs_female, CI_lo = CI_lo, CI_hi = CI_hi)
  mrr_all <- bind_rows(
    mrr_per %>% select(cause, period, MRR, CI_lo, CI_hi), mrr_overall)
  
  t2 <- aw %>%
    left_join(mrr_all, by = c("cause", "period")) %>%
    mutate(
      RD    = asmr_M - asmr_F,
      RD_se = sqrt(asmr_se_M^2 + asmr_se_F^2),
      `Deaths, M` = format(deaths_M, big.mark = ",", scientific = FALSE),
      `Deaths, F` = format(deaths_F, big.mark = ",", scientific = FALSE),
      `ASMR, M (95% CI)` = sprintf("%.2f (%.2f-%.2f)", asmr_M,
                                   pmax(asmr_M - 1.96 * asmr_se_M, 0),
                                   asmr_M + 1.96 * asmr_se_M),
      `ASMR, F (95% CI)` = sprintf("%.2f (%.2f-%.2f)", asmr_F,
                                   pmax(asmr_F - 1.96 * asmr_se_F, 0),
                                   asmr_F + 1.96 * asmr_se_F),
      `MRR (95% CI)` = ifelse(is.na(MRR), "NA",
                              sprintf("%.2f (%.2f-%.2f)", MRR, CI_lo, CI_hi)),
      `RD (95% CI)` = sprintf("%.2f (%.2f to %.2f)", RD,
                              RD - 1.96 * RD_se, RD + 1.96 * RD_se)
    )
  cause_order_t2  <- c("All-cause", unname(cause_labels))
  period_order_t2 <- c("1986-94", "1995-99", "2000-04", "2005-09",
                       "2010-14", "2015-19", "Overall")
  t2_out <- t2 %>%
    mutate(cause  = factor(cause,  levels = cause_order_t2),
           period = factor(period, levels = period_order_t2)) %>%
    arrange(cause, period) %>%
    select(Cause = cause, Period = period, `Deaths, M`, `Deaths, F`,
           `ASMR, M (95% CI)`, `ASMR, F (95% CI)`, `MRR (95% CI)`,
           `RD (95% CI)`)
  # ---- 呈现修订: (1) 006-010 的 2015-19 期标记为部分队列期 (†)
  #                 (2) 增加 "Unclassified / not attributable" 行
  #                 (3) 增加解释性脚注行
  t2_out <- t2_out %>% mutate(Cause = as.character(Cause), Period = as.character(Period))
  partial_causes <- unname(cause_labels[c("006", "007", "008", "009", "010")])
  t2_out$Period <- ifelse(t2_out$Cause %in% partial_causes & t2_out$Period == "2015-19",
                          "2015-19*", t2_out$Period)
  
  ac_deaths <- t2 %>% filter(cause == "All-cause") %>%
    transmute(period, ac_M = deaths_M, ac_F = deaths_F)
  cause_sum <- t2 %>% filter(cause != "All-cause") %>%
    group_by(period) %>% summarise(s_M = sum(deaths_M), s_F = sum(deaths_F), .groups = "drop")
  uncl <- left_join(ac_deaths, cause_sum, by = "period") %>%
    mutate(M = ac_M - s_M, F = ac_F - s_F) %>%
    transmute(Cause = "Unclassified / not attributable", Period = period,
              `Deaths, M` = format(M, big.mark = ",", scientific = FALSE),
              `Deaths, F` = format(F, big.mark = ",", scientific = FALSE),
              `ASMR, M (95% CI)` = "—", `ASMR, F (95% CI)` = "—",
              `MRR (95% CI)` = "—", `RD (95% CI)` = "—")
  note_row <- data.frame(
    Cause = paste0("Note: 2015-19* for causes 006-010 includes only deaths in 2015-2019 among the ",
                   "1986-2014 cohorts; the 2015-2018 cohorts are not represented for these causes. ",
                   "Unclassified / not attributable = All-cause minus the sum of 001-010 (deaths with ",
                   "missing UCOD plus 010-coded deaths from 2015-2018 cohorts, which are excluded from ",
                   "the 010 row). All-cause and 001-005 include all cohorts."),
    Period = "", `Deaths, M` = "", `Deaths, F` = "",
    `ASMR, M (95% CI)` = "", `ASMR, F (95% CI)` = "",
    `MRR (95% CI)` = "", `RD (95% CI)` = "",
    check.names = FALSE, stringsAsFactors = FALSE)
  t2_out <- bind_rows(t2_out, uncl, note_row)
  write.csv(t2_out, file.path(TAB_DIR, "Table2_period_specific.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  cat("Table 2 (分时期) 已保存: Table2_period_specific.csv\n")
  
  # ----- Table 3: 分层 MRR (格式化) -----
  t3 <- strat %>%
    mutate(`MRR (95% CI)` = sprintf("%.2f (%.2f-%.2f)", MRR, CI_lo, CI_hi)) %>%
    select(group, stratum, n_deaths, MRR, CI_lo, CI_hi, `MRR (95% CI)`)
  write.csv(t3, file.path(TAB_DIR, "Table3_stratified_MRR.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  cat("Table 3 已保存\n")
  
  cat("\n===== 第 8 节完成: 全部图表已生成 =====\n")
  cat("图形位置: ", FIG_DIR, "\n")
  cat("表格位置: ", TAB_DIR, "\n")
}

run_section8()


# =============================================================================
# 第 9 节: 设计稳健性分析 —— 年 × PSU 聚类稳健方差
# -----------------------------------------------------------------------------
# 依据:
#  (a) NCHS 官方设计文档 (Design and Estimation for the NHIS 1985-94 / 1995-2004 /
#      2006-2015 / 2016-2025) 明确 public-use 文件提供 pseudo-stratum 与
#      pseudo-PSU, 供 SUDAAN/Stata/SAS survey 做设计校正方差估计;
#  (b) Gregg et al. 2018 (Lancet, 本研究参考方法): "We used Stata (version 15.1)
#      to account for the complex multistage sampling design and produce weighted
#      estimates, 95% CIs".
# 第 3 节主分析用加权离散 Poisson + 稳健方差(处理过度离散), 未使用设计变量;
# 本节用同一加权 Poisson 模型(简化调整集: 性别 + 年龄二次 + 日历年三次),
# 把方差改为按 调查年 × PSU 聚类的稳健方差, 并同时给出 HC3 方差以量化设计效应。
# 仅纳入 layout_table.json 同时提供 STRATUM 与 PSU 的队列年份(1997-2015);
# 1986、1995-1996、2016-2018 的公开 person 文件无可用设计变量(1986 年
# 179-181 全为空白), 不参与本节。
# =============================================================================

run_section9 <- function() {
  cat("\n=== 第 9 节: 设计稳健性 (年 × PSU 聚类) ===\n")
  design_years <- 1997:2015
  pf <- readRDS(file.path(RES_DIR, "ps_factors.rds"))
  
  # ---- 第 9 节说明: 分层与等权设计 ----
  # 每层的抽样权重已在第 3 节后分层时并入, 因此这里回归响应为加权死亡数
  # (deaths_wt = sum(died*wgt_ps))、offset 为 log(加权人时), 不再重复施加抽样权重;
  # 设计对象 (svydesign) 仅用 STRATUM/PSU 做方差估计, 采用等权 (equal probability),
  # 即 "权重点估计 + 设计校正方差" 的组合。
  cells_list <- list()
  for (yr in design_years) {
    f <- file.path(PY_DIR, sprintf("py_%d.rds", yr))
    if (!file.exists(f)) next
    py <- readRDS(f)
    if (all(is.na(py$psu)) || all(is.na(py$stratum))) {
      cat(sprintf("  [%d] 无 STRATUM/PSU, 跳过\n", yr)); next
    }
    py$wgt_base <- ifelse(!is.na(py$wgt_new)    & py$wgt_new    > 0, py$wgt_new,
                          ifelse(!is.na(py$sa_wgt_new) & py$sa_wgt_new > 0, py$sa_wgt_new,
                                 ifelse(!is.na(py$wtfa)       & py$wtfa       > 0, py$wtfa, NA_real_)))
    py <- py[!is.na(py$wgt_base) & py$wgt_base > 0 & py$pt > 0 &
               !is.na(py$sex) & !is.na(py$age_at_year), ]
    py$age_grp_py <- cut(py$age_at_year, breaks = AGE_BREAKS,
                         labels = AGE_LABELS, right = TRUE)
    py <- merge(py, pf[, c("cal_year", "age_grp_py", "sex", "race_eth", "ps_factor")],
                by = c("cal_year", "age_grp_py", "sex", "race_eth"), all.x = TRUE)
    py$ps_factor[is.na(py$ps_factor)] <- 1
    py$wgt_ps <- py$wgt_base * py$ps_factor
    py$sex_f  <- factor(py$sex, levels = c(1L, 2L), labels = c("Male", "Female"))
    py$race_eth_f <- factor(py$race_eth, levels = 1:4,
                            labels = c("NHW","NHB","Hispanic","Other"))
    py$educ3_f    <- factor(py$educ3, levels = 1:3,
                            labels = c("LessHS","HS","College"))
    cells_list[[as.character(yr)]] <- py %>%
      group_by(srvy_yr, stratum, psu, sex_f, age_grp_py, race_eth_f, educ3_f, cal_year) %>%
      summarise(deaths_obs = sum(died, na.rm = TRUE),
                deaths_wt  = sum(died * wgt_ps, na.rm = TRUE),
                pt_wt      = sum(pt * wgt_ps, na.rm = TRUE),
                age_mean   = weighted.mean(age_at_year, wgt_ps, na.rm = TRUE),
                .groups = "drop")
    rm(py); gc()
  }
  cells <- bind_rows(cells_list)
  cells <- cells %>% filter(pt_wt > 0, !is.na(sex_f), !is.na(race_eth_f), !is.na(educ3_f))
  # public-use 文件的 PSU 只在层内唯一 (1 或 2), 必须以 调查年 × 层 × PSU 唯一定义
  cells$psu_id     <- paste(cells$srvy_yr, cells$stratum, cells$psu, sep = "-")
  cells$stratum_id <- paste(cells$srvy_yr, cells$stratum, sep = "-")
  cells$cal_year_c <- (cells$cal_year - 2002) / 10
  cells$age_c      <- (cells$age_mean - 50) / 10
  cells$log_pt_wt  <- log(cells$pt_wt)
  cat(sprintf("  设计分析格子数: %d, 死亡: %d, 层数: %d, PSU 数: %d\n",
              nrow(cells), sum(cells$deaths_obs),
              length(unique(cells$stratum_id)), length(unique(cells$psu_id))))
  
  # R7: 响应变量为加权死亡数, offset = log(加权人时), 不再使用 GLM weights
  # 与第 3 节主分析保持同一调整集 (种族/教育)
  fit <- glm(deaths_wt ~ sex_f + age_c + I(age_c^2) + race_eth_f + educ3_f + cal_year_c +
               I(cal_year_c^2) + I(cal_year_c^3) + offset(log_pt_wt),
             data = cells, family = quasipoisson(link = "log"))
  est <- coef(fit)["sex_fFemale"]
  se_hc <- sqrt(diag(vcovHC(fit, type = "HC3")))["sex_fFemale"]
  se_cl <- tryCatch(sqrt(diag(vcovCL(fit, cluster = factor(cells$psu_id),
                                     type = "HC1")))["sex_fFemale"],
                    error = function(e) NA_real_)
  # 设计校正方差: 层 = 调查年 × 伪层, PSU = 调查年 × 伪层 × 伪PSU (NCHS 推荐做法)
  fit_svy <- tryCatch({
    # 响应已含权重 (deaths_wt), 故设计对象使用等权; strata/PSU 仅用于方差
    des <- survey::svydesign(ids = ~ psu_id, strata = ~ stratum_id,
                             data = cells, nest = TRUE)
    survey::svyglm(deaths_wt ~ sex_f + age_c + I(age_c^2) + race_eth_f + educ3_f +
                     cal_year_c +
                     I(cal_year_c^2) + I(cal_year_c^3) + offset(log_pt_wt),
                   design = des, family = quasipoisson(link = "log"))
  }, error = function(e) { cat("  svyglm 失败:", e$message, "\n"); NULL })
  se_svy <- if (is.null(fit_svy)) NA_real_ else
    sqrt(diag(vcov(fit_svy)))["sex_fFemale"]
  
  mrr  <- exp(-est)
  se_all <- c(HC3 = se_hc, cluster = se_cl, design = se_svy)
  res <- data.frame(
    analysis = c("Weighted Poisson with HC3 robust SE (as in main analysis)",
                 "Weighted Poisson with cluster-robust SE by survey year x PSU",
                 "Weighted Poisson with design-based variance (svyglm, strata x PSU)"),
    n_cohort_years = length(design_years),
    n_cells  = nrow(cells),
    n_deaths = sum(cells$deaths_obs),
    n_strata = length(unique(cells$stratum_id)),
    n_psu    = length(unique(cells$psu_id)),
    MRR      = mrr,
    SE_log   = as.numeric(se_all),
    CI_lo    = exp(-(est + 1.96 * as.numeric(se_all))),
    CI_hi    = exp(-(est - 1.96 * as.numeric(se_all))),
    design_effect = c(NA, (se_cl/se_hc)^2, (se_svy/se_hc)^2),
    row.names = NULL)
  print(res, digits = 3)
  write.csv(res, file.path(TAB_DIR, "Table_S2_design_robustness.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  cat("  Table S2 已保存\n\n")
  invisible(res)
}

run_section9()


# =============================================================================
# 第 10 节: Gregg 2018 风格表格 (Table 1-4) 与趋势指标 (修订 R11)
# -----------------------------------------------------------------------------
# 参照 Gregg EW, et al. Lancet 2018;391:2430-40:
#   (a) 10 年平均差 / 10 年百分比变化: 以日历年为连续变量的加权离散 Poisson 模型
#       ("Using calendar years as a continuous variable, we calculated absolute changes
#        (average differences) and relative changes (percentage), a derivative,
#        expressed in rate per 10-year period.")
#         10 年百分比变化 = 100 * (exp(10*beta) - 1)
#         10 年平均差     = r(加权平均日历年) * (exp(10*beta) - 1)   [每 1000 人年]
#       两指标的 SE 与 CI 由 delta 法得到 (Gregg: "We used the delta method, a
#       first-order Taylor expansion, to compute standard errors and CIs")
#   (b) 线性趋势 p: 对分时期估计率做正交多项式(线性)对比, 分值取时期中点
#       ("assessed the linear trend of estimated death rates ... by use of orthogonal
#        polynomial contrasts using the middle point of the time period")
#   (c) 同时给出连续斜率 Wald p (p_slope_continuous) 作为另一口径
# 输出 (results/tables/):
#   Table1_period_characteristics(_wide).csv   分性别 x 6 时期队列特征
#   Table2_cause_rates_trends(_tidy).csv       All-cause + 10 死因: 死亡率 + 3 趋势指标
#   Table3_allcause_trends_by_strata(_tidy).csv 分性别 x 种族/年龄/教育 全因趋势
#   Table4_cause_rates_by_sex_period.csv       死因 x 时期 x 性别 率矩阵 + 3 趋势指标
# =============================================================================

PERIOD_BREAKS <- c(1985, 1994, 1999, 2004, 2009, 2014, 2019)
PERIOD_LABELS <- c("1986-94", "1995-99", "2000-04", "2005-09", "2010-14", "2015-19")
PERIOD_MID <- c("1986-94" = 1990, "1995-99" = 1997, "2000-04" = 2002,
                "2005-09" = 2007, "2010-14" = 2012, "2015-19" = 2017)

# 加权均值与 SE (有效样本量按 Kish: n_eff = (sum w)^2 / sum w^2)
wmean_se <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  x <- x[ok]; w <- w[ok]
  if (length(x) < 2) return(c(mean = NA_real_, se = NA_real_))
  sw <- sum(w); m <- sum(w * x) / sw
  v <- sum(w * (x - m)^2) / sw
  c(mean = m, se = sqrt(v / (sw^2 / sum(w^2))))
}

wpct <- function(x, w, lev) {
  ok <- !is.na(x) & !is.na(w) & w > 0
  x <- x[ok]; w <- w[ok]
  sapply(lev, function(l) 100 * sum(w[x == l]) / sum(w))
}

# 正交多项式(线性)对比 p 值: 分值 = 时期中点
orth_linear_p <- function(rate, se, mid) {
  ok <- is.finite(rate) & is.finite(se) & se > 0
  if (sum(ok) < 3) return(NA_real_)
  r <- rate[ok]; s <- se[ok]; m <- mid[ok]
  L <- m - mean(m); L <- L / sqrt(sum(L^2))
  2 * stats::pnorm(-abs(sum(L * r) / sqrt(sum(L^2 * s^2))))
}

fmt_ci <- function(est, lo, hi, digits = 2)
  ifelse(is.na(est), "",
         sprintf(paste0("%.", digits, "f (%.", digits, "f-%.", digits, "f)"), est, lo, hi))

p_fmt <- function(p) ifelse(is.na(p) | p == 0, formatC(p, format = "g", digits = 3),
                            formatC(p, format = "g", digits = 3))

# 单次聚合生成分析格子 (cell): 调查年 x 日历年 x 性别 x 当期年龄组 x 基线年龄组 x 种族 x 教育
# cd = NULL 表示全因; 否则为 UCOD_LEADING 代码
cells_wrap <- function(pooled, cd = NULL, yr_max = 2018L) {
  d <- pooled %>%
    filter(srvy_yr <= yr_max, !is.na(sex), !is.na(wgt_ps), wgt_ps > 0, pt > 0,
           !is.na(age), !is.na(age_at_year), !is.na(age_grp_py))
  if (is.null(cd)) {
    d <- d %>% mutate(died_c = as.integer(died == 1L))
  } else {
    d <- d %>% mutate(died_c = as.integer(died == 1L & !is.na(ucod_leading) &
                                            ucod_leading == as.integer(cd)))
  }
  d %>%
    mutate(age_broad_base = as.character(cut(age, breaks = c(17, 44, 64, Inf),
                                             labels = c("18-44", "45-64", "65+"), right = TRUE))) %>%
    group_by(srvy_yr, cal_year, sex, age_grp_py, age_broad_base, race_eth, educ3) %>%
    summarise(deaths_obs = sum(died_c, na.rm = TRUE),
              deaths_wt  = sum(died_c * wgt_ps, na.rm = TRUE),
              pt_wt      = sum(pt * wgt_ps, na.rm = TRUE),
              age_wt     = sum(age_at_year * wgt_ps, na.rm = TRUE),
              .groups = "drop")
}

# 粗率 (每 1000 人年): 分性别 x 时期 + Overall
cells_period_rate <- function(cells) {
  c2 <- cells %>% mutate(period = as.character(cut(cal_year, PERIOD_BREAKS,
                                                   PERIOD_LABELS, right = TRUE)))
  per <- c2 %>% group_by(sex, period) %>%
    summarise(deaths_obs = sum(deaths_obs), deaths_wt = sum(deaths_wt),
              pt_wt = sum(pt_wt), .groups = "drop")
  ov <- c2 %>% group_by(sex) %>%
    summarise(deaths_obs = sum(deaths_obs), deaths_wt = sum(deaths_wt),
              pt_wt = sum(pt_wt), .groups = "drop") %>%
    mutate(period = "Overall") %>%
    relocate(period, .after = sex)
  bind_rows(per, ov) %>%
    mutate(rate = 1000 * deaths_wt / pt_wt,
           se = ifelse(deaths_obs > 0, rate / sqrt(deaths_obs), NA_real_))
}

# 年龄标化率 (2000 年标准人口): 分性别 x 时期 + Overall
cells_period_asmr <- function(cells) {
  cells <- cells %>%
    filter(!is.na(age_grp_py), !is.na(sex)) %>%
    mutate(age_grp_py = factor(as.character(age_grp_py), levels = AGE_LABELS))
  c2 <- cells %>%
    mutate(period = as.character(cut(cal_year, PERIOD_BREAKS, PERIOD_LABELS, right = TRUE))) %>%
    group_by(sex, period, age_grp_py) %>%
    summarise(deaths_obs = sum(deaths_obs), deaths_wt = sum(deaths_wt),
              pt_wt = sum(pt_wt), .groups = "drop") %>%
    mutate(rate = 1000 * deaths_wt / pt_wt,
           var_rate = ifelse(deaths_obs > 0, rate^2 / deaths_obs, 0)) %>%
    join_std()
  # 保留 join 后、未按 period 归一化的原始 std_prop (供 Overall 使用)
  c2_raw <- c2
  # 子集分析 (如按年龄分层) 时, 在可用年龄组内重新归一化标准人口权重 (仅用于 period 行)
  c2 <- c2 %>% group_by(sex, period) %>%
    mutate(std_prop = std_prop / sum(std_prop, na.rm = TRUE)) %>% ungroup()
  per <- c2 %>% group_by(sex, period) %>%
    summarise(deaths_obs = sum(deaths_obs), asmr = sum(rate * std_prop, na.rm = TRUE),
              asmr_se = sqrt(sum(std_prop^2 * var_rate, na.rm = TRUE)), .groups = "drop")
  # Overall: 使用 std_pop 的原始 std_prop, 先按 sex x age_grp_py 聚合 (std_prop 取 first),
  # 再计算 rate/var_rate, 最后按 sex 汇总; 不把 std_prop 当作分组变量
  ov <- c2_raw %>% group_by(sex, age_grp_py) %>%
    summarise(deaths_obs = sum(deaths_obs), deaths_wt = sum(deaths_wt),
              pt_wt = sum(pt_wt), std_prop = dplyr::first(std_prop), .groups = "drop") %>%
    mutate(rate = 1000 * deaths_wt / pt_wt,
           var_rate = ifelse(deaths_obs > 0, rate^2 / deaths_obs, 0)) %>%
    group_by(sex) %>%
    summarise(deaths_obs = sum(deaths_obs), asmr = sum(rate * std_prop, na.rm = TRUE),
              asmr_se = sqrt(sum(std_prop^2 * var_rate, na.rm = TRUE)), .groups = "drop") %>%
    mutate(period = "Overall") %>%
    relocate(period, .after = sex)
  bind_rows(per, ov)
}

# 连续日历年模型 -> 10 年平均差 / 10 年百分比变化 (delta 法) + 连续斜率 p
# 注意: 年龄必须按「年龄组因子」调整。若用格子平均年龄的线性/二次项 (age_c, age_c^2)
# 代替年龄组, 会与日历年趋势共线, 导致趋势方向反转 (实测 All-cause Men 由 -11.8%/10 年
# 变为 +7.9%/10 年), 故此处固定使用 age_grp_f 因子。
cells_ten_year <- function(cells, sxi, adj = c("age"), min_deaths = 50) {
  agg <- cells %>% filter(sex == sxi) %>%
    group_by(age_grp_py, race_eth, educ3, cal_year) %>%
    summarise(deaths_obs = sum(deaths_obs), deaths_wt = sum(deaths_wt),
              pt_wt = sum(pt_wt), age_wt = sum(age_wt), .groups = "drop") %>%
    filter(pt_wt > 0) %>%
    mutate(age_mean = age_wt / pt_wt, age_c = (age_mean - 50) / 10,
           cal_year_c = cal_year - 2002, log_pt_wt = log(pt_wt),
           age_grp_f = factor(as.character(age_grp_py),
                              levels = intersect(AGE_LABELS, unique(as.character(age_grp_py)))),
           race_eth_f = factor(race_eth, levels = 1:4,
                               labels = c("NHW", "NHB", "Hispanic", "Other")),
           educ3_f = factor(educ3, levels = 1:3,
                            labels = c("LessHS", "HS", "College")))
  if (nrow(agg) < 10 || sum(agg$deaths_obs) < min_deaths) return(NULL)
  terms <- character(0)
  if ("age" %in% adj)  terms <- c(terms, "age_grp_f")
  if ("race" %in% adj) terms <- c(terms, "race_eth_f")
  if ("educ" %in% adj) terms <- c(terms, "educ3_f")
  fml <- stats::as.formula(paste("deaths_wt ~", paste(c(terms, "cal_year_c"), collapse = " + "),
                                 "+ offset(log_pt_wt)"))
  fit <- tryCatch(stats::glm(fml, data = agg, family = stats::quasipoisson(link = "log")),
                  error = function(e) NULL)
  if (is.null(fit)) return(NULL)
  se_all <- tryCatch(sqrt(diag(vcovHC(fit, type = "HC3"))),
                     error = function(e) sqrt(diag(stats::vcov(fit))))
  b <- unname(stats::coef(fit)["cal_year_c"]); se_b <- unname(se_all["cal_year_c"])
  if (!is.finite(b) || !is.finite(se_b) || se_b <= 0) return(NULL)
  mid_year <- stats::weighted.mean(agg$cal_year, agg$pt_wt, na.rm = TRUE)
  # 参考率: 该性别全期加权粗率 (每 1000 人年), 作为 10 年平均差的基准水平
  rate_ref <- 1000 * sum(agg$deaths_wt, na.rm = TRUE) / sum(agg$pt_wt, na.rm = TRUE)
  # predict 仅用于得到平均日历年处的相对危险度 (诊断用);
  # cm$log_pt_wt = 0 使预测值成为每人年率, 不再用于 diff10 的绝对值
  cm <- agg; cm$cal_year_c <- mid_year - 2002; cm$log_pt_wt <- 0
  rate_pred <- stats::weighted.mean(stats::predict(fit, newdata = cm, type = "response"),
                                    w = cm$pt_wt, na.rm = TRUE)
  rr_at_mean_year <- 1000 * rate_pred / rate_ref
  diff10 <- rate_ref * (exp(10 * b) - 1)
  z <- mid_year - 2002
  # delta 法一阶近似: 将 rate_ref 视为常数
  diff10_se <- abs(rate_ref * (z * (exp(10 * b) - 1) + 10 * exp(10 * b))) * se_b
  data.frame(n_deaths_obs = sum(agg$deaths_obs), mid_year = mid_year,
             rate_ref_per1000PY = rate_ref, rr_at_mean_year = rr_at_mean_year,
             avg10_diff = diff10, avg10_diff_lo = diff10 - 1.96 * diff10_se,
             avg10_diff_hi = diff10 + 1.96 * diff10_se,
             pct10_change = 100 * (exp(10 * b) - 1),
             pct10_lo = 100 * (exp(10 * (b - 1.96 * se_b)) - 1),
             pct10_hi = 100 * (exp(10 * (b + 1.96 * se_b)) - 1),
             p_slope_continuous = 2 * stats::pnorm(-abs(b / se_b)),
             stringsAsFactors = FALSE)
}

run_section10 <- function() {
  cat("\n=== 第 10 节: Gregg 风格表格 (Table 1-4) ===\n")
  pooled <- readRDS(file.path(RES_DIR, "pooled_ps.rds"))
  pooled$sex_lab <- factor(pooled$sex, levels = c(1L, 2L), labels = c("Men", "Women"))
  
  # ---------- Table 1: 分性别 x 时期队列特征 ----------
  cat("  Table 1: 分性别 x 时期队列特征...\n")
  # pooled 按调查年递增拼接, 故每个 publicid 的首条记录即访谈年记录 (等价于取最早日历年)
  base <- pooled[!duplicated(pooled$publicid), ]
  base$period <- as.character(cut(base$srvy_yr, PERIOD_BREAKS, PERIOD_LABELS, right = TRUE))
  base$age_grp_base <- as.character(cut(base$age, AGE_BREAKS, AGE_LABELS, right = TRUE))
  t1_rows <- list()
  for (sx in c("Men", "Women")) for (per in PERIOD_LABELS) {
    sub <- base[base$sex_lab == sx & base$period == per, ]
    a <- wmean_se(sub$age, sub$wgt_base)
    t1_rows[[paste(sx, per)]] <- data.frame(
      sex = sx, period = per, n_unweighted = nrow(sub),
      age_mean = unname(a["mean"]), age_se = unname(a["se"]),
      age_18_24 = wpct(sub$age_grp_base, sub$wgt_base, "18-24"),
      age_25_34 = wpct(sub$age_grp_base, sub$wgt_base, "25-34"),
      age_35_44 = wpct(sub$age_grp_base, sub$wgt_base, "35-44"),
      age_45_54 = wpct(sub$age_grp_base, sub$wgt_base, "45-54"),
      age_55_64 = wpct(sub$age_grp_base, sub$wgt_base, "55-64"),
      age_65_74 = wpct(sub$age_grp_base, sub$wgt_base, "65-74"),
      age_75_84 = wpct(sub$age_grp_base, sub$wgt_base, "75-84"),
      age_85p   = wpct(sub$age_grp_base, sub$wgt_base, "85+"),
      nhw = wpct(sub$race_eth, sub$wgt_base, 1),
      nhb = wpct(sub$race_eth, sub$wgt_base, 2),
      hispanic = wpct(sub$race_eth, sub$wgt_base, 3),
      other = wpct(sub$race_eth, sub$wgt_base, 4),
      edu_lesshs = wpct(sub$educ3, sub$wgt_base, 1),
      edu_hs = wpct(sub$educ3, sub$wgt_base, 2),
      edu_college = wpct(sub$educ3, sub$wgt_base, 3),
      stringsAsFactors = FALSE)
  }
  t1_long <- do.call(rbind, t1_rows); rownames(t1_long) <- NULL
  write.csv(t1_long, file.path(TAB_DIR, "Table1_period_characteristics.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  t1_wide <- data.frame(Characteristic = c(
    "N (unweighted)", "Age, mean (years)", "Age, SE (years)",
    "18-24 (%)", "25-34 (%)", "35-44 (%)", "45-54 (%)", "55-64 (%)",
    "65-74 (%)", "75-84 (%)", "85+ (%)",
    "Non-Hispanic White (%)", "Non-Hispanic Black (%)", "Hispanic (%)", "Other (%)",
    "Less than high school (%)", "High school/some college (%)", "College graduate+ (%)"),
    stringsAsFactors = FALSE)
  for (sx in c("Men", "Women")) for (per in PERIOD_LABELS) {
    r <- t1_long[t1_long$sex == sx & t1_long$period == per, ]
    t1_wide[[paste(sx, per, sep = "_")]] <- c(
      format(r$n_unweighted, big.mark = ","), sprintf("%.1f", r$age_mean), sprintf("%.2f", r$age_se),
      sprintf("%.1f", r$age_18_24), sprintf("%.1f", r$age_25_34), sprintf("%.1f", r$age_35_44),
      sprintf("%.1f", r$age_45_54), sprintf("%.1f", r$age_55_64), sprintf("%.1f", r$age_65_74),
      sprintf("%.1f", r$age_75_84), sprintf("%.1f", r$age_85p),
      sprintf("%.1f", r$nhw), sprintf("%.1f", r$nhb), sprintf("%.1f", r$hispanic),
      sprintf("%.1f", r$other), sprintf("%.1f", r$edu_lesshs), sprintf("%.1f", r$edu_hs),
      sprintf("%.1f", r$edu_college))
  }
  write.csv(t1_wide, file.path(TAB_DIR, "Table1_period_characteristics_wide.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  
  # ---------- Table 2/4: 死因别率与趋势 ----------
  cat("  Table 2/4: 死因别率与趋势指标...\n")
  t2_rows <- list(); t4_rows <- list(); tidy_rows <- list()
  for (code in c("allcause", names(cause_labels))) {
    if (code == "allcause") {
      label  <- "All-cause"
      yr_max <- 2018L
      cells  <- cells_wrap(pooled, cd = NULL, yr_max = yr_max)
    } else {
      label  <- cause_labels[code]
      yr_max <- cause_max_yr[[code]]
      cells  <- cells_wrap(pooled, cd = as.integer(code), yr_max = yr_max)
    }
    pr <- cells_period_rate(cells)
    as_ <- cells_period_asmr(cells)
    cat(sprintf("    %-22s ok (deaths=%d)\n", label, sum(cells$deaths_obs)))
    for (sxi in c(1L, 2L)) {
      sx <- if (sxi == 1L) "Men" else "Women"
      r_sx <- pr[pr$sex == sxi, ]
      a_sx <- as_[as_$sex == sxi & as_$period != "Overall", ]
      a_ov <- as_[as_$sex == sxi & as_$period == "Overall", ]
      # 主口径: 仅按年龄组标准化, 与表中 ASMR 列口径一致;
      # 附加口径: 进一步调整种族/教育 (仅写入 tidy 表)
      m <- cells_ten_year(cells, sxi)
      m_adj <- cells_ten_year(cells, sxi, adj = c("age", "race", "educ"))
      p_trend <- orth_linear_p(a_sx$asmr[match(PERIOD_LABELS, a_sx$period)],
                               a_sx$asmr_se[match(PERIOD_LABELS, a_sx$period)],
                               unname(PERIOD_MID[PERIOD_LABELS]))
      key <- paste(label, sx, sep = " | ")
      t2_rows[[key]] <- data.frame(
        cause = label, sex = sx,
        deaths_overall = if (!is.null(m)) m$n_deaths_obs else NA_real_,
        crude_rate_per1000PY = r_sx$rate[match("Overall", r_sx$period)],
        ASMR_per1000PY = if (nrow(a_ov)) a_ov$asmr[1] else NA_real_,
        avg10y_difference = if (!is.null(m)) m$avg10_diff else NA_real_,
        avg10y_diff_lo = if (!is.null(m)) m$avg10_diff_lo else NA_real_,
        avg10y_diff_hi = if (!is.null(m)) m$avg10_diff_hi else NA_real_,
        pct10y_change = if (!is.null(m)) m$pct10_change else NA_real_,
        pct10y_lo = if (!is.null(m)) m$pct10_lo else NA_real_,
        pct10y_hi = if (!is.null(m)) m$pct10_hi else NA_real_,
        p_trend_linear = p_trend,
        p_slope_continuous = if (!is.null(m)) m$p_slope_continuous else NA_real_,
        avg10y_difference_adjRE = if (!is.null(m_adj)) m_adj$avg10_diff else NA_real_,
        pct10y_change_adjRE = if (!is.null(m_adj)) m_adj$pct10_change else NA_real_,
        p_slope_continuous_adjRE = if (!is.null(m_adj)) m_adj$p_slope_continuous else NA_real_,
        stringsAsFactors = FALSE)
      for (per in PERIOD_LABELS) {
        tidy_rows[[paste(key, per)]] <- data.frame(
          cause = label, sex = sx, period = per,
          deaths_obs = r_sx$deaths_obs[match(per, r_sx$period)],
          crude_rate = r_sx$rate[match(per, r_sx$period)],
          crude_rate_se = r_sx$se[match(per, r_sx$period)],
          ASMR = a_sx$asmr[match(per, a_sx$period)],
          ASMR_se = a_sx$asmr_se[match(per, a_sx$period)],
          stringsAsFactors = FALSE)
      }
      tr <- data.frame(cause = label, sex = sx, stringsAsFactors = FALSE)
      for (per in PERIOD_LABELS) tr[[per]] <- a_sx$asmr[match(per, a_sx$period)]
      tr$avg10y_difference <- if (!is.null(m)) m$avg10_diff else NA_real_
      tr$pct10y_change <- if (!is.null(m)) m$pct10_change else NA_real_
      tr$p_trend_linear <- p_trend
      t4_rows[[key]] <- tr
    }
  }
  t2_long <- do.call(rbind, t2_rows); rownames(t2_long) <- NULL
  write.csv(t2_long, file.path(TAB_DIR, "Table2_cause_rates_trends_tidy.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  t2_wide <- data.frame(cause = unique(t2_long$cause), stringsAsFactors = FALSE)
  for (sx in c("Men", "Women")) {
    r <- t2_long[t2_long$sex == sx, ]; idx <- match(t2_wide$cause, r$cause)
    t2_wide[[paste0(sx, "_deaths")]] <- format(r$deaths_overall[idx], big.mark = ",")
    t2_wide[[paste0(sx, "_crude_rate_per1000PY")]] <- sprintf("%.2f", r$crude_rate_per1000PY[idx])
    t2_wide[[paste0(sx, "_ASMR_per1000PY")]] <- sprintf("%.2f", r$ASMR_per1000PY[idx])
    t2_wide[[paste0(sx, "_avg10y_difference")]] <-
      fmt_ci(r$avg10y_difference[idx], r$avg10y_diff_lo[idx], r$avg10y_diff_hi[idx])
    t2_wide[[paste0(sx, "_10y_pct_change")]] <-
      paste0(fmt_ci(r$pct10y_change[idx], r$pct10y_lo[idx], r$pct10y_hi[idx]), " %")
    t2_wide[[paste0(sx, "_p_trend_linear")]] <- p_fmt(r$p_trend_linear[idx])
    t2_wide[[paste0(sx, "_p_slope_continuous")]] <- p_fmt(r$p_slope_continuous[idx])
  }
  write.csv(t2_wide, file.path(TAB_DIR, "Table2_cause_rates_trends.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  write.csv(do.call(rbind, tidy_rows), file.path(TAB_DIR, "Table2_period_rates_tidy.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  
  t4 <- do.call(rbind, t4_rows); rownames(t4) <- NULL
  t4_out <- data.frame(cause = unique(t4$cause), stringsAsFactors = FALSE)
  for (sx in c("Men", "Women")) {
    r <- t4[t4$sex == sx, ]; idx <- match(t4_out$cause, r$cause)
    for (per in PERIOD_LABELS) t4_out[[paste0(sx, "_", per)]] <- sprintf("%.2f", r[[per]][idx])
    t4_out[[paste0(sx, "_avg10y_difference")]] <- sprintf("%.2f", r$avg10y_difference[idx])
    t4_out[[paste0(sx, "_10y_pct_change")]] <- sprintf("%.1f", r$pct10y_change[idx])
    t4_out[[paste0(sx, "_p_trend_linear")]] <- p_fmt(r$p_trend_linear[idx])
  }
  write.csv(t4_out, file.path(TAB_DIR, "Table4_cause_rates_by_sex_period.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  
  # ---------- Table 3: 全因死亡率趋势 (分性别 x 种族/年龄/教育) ----------
  cat("  Table 3: 分性别 x 分层全因趋势...\n")
  cells_all <- cells_wrap(pooled, cd = NULL, yr_max = 2018L)
  strata_def <- list(
    list(group = "Race/Ethnicity", var = "race_eth", levs = c("NHW", "NHB", "Hispanic", "Other"),
         vals = 1:4, adj = c("age", "educ"), rate_type = "ASMR"),
    list(group = "Age group", var = "age_broad_base", levs = c("18-44", "45-64", "65+"),
         vals = c("18-44", "45-64", "65+"), adj = c("age", "race", "educ"), rate_type = "ASMR"),
    list(group = "Education", var = "educ3", levs = c("LessHS", "HS", "College"),
         vals = 1:3, adj = c("age", "race"), rate_type = "ASMR"))
  t3_rows <- list()
  for (sd in strata_def) {
    for (k in seq_along(sd$levs)) {
      lv <- sd$levs[k]; vv <- sd$vals[k]
      sub <- cells_all[as.character(cells_all[[sd$var]]) == as.character(vv), ]
      if (!nrow(sub)) next
      # 各层均使用层内标化的 ASMR (层内标准人口权重自动重新归一化)
      rt <- cells_period_asmr(sub)
      rcol <- "asmr"; scol <- "asmr_se"
      for (sxi in c(1L, 2L)) {
        sx <- if (sxi == 1L) "Men" else "Women"
        r_sx <- rt[rt$sex == sxi & rt$period != "Overall", ]
        m <- cells_ten_year(sub, sxi, adj = sd$adj)
        r6 <- r_sx[[rcol]][match(PERIOD_LABELS, r_sx$period)]
        s6 <- r_sx[[scol]][match(PERIOD_LABELS, r_sx$period)]
        row <- data.frame(group = sd$group, stratum = lv, sex = sx,
                          rate_type = sd$rate_type, stringsAsFactors = FALSE)
        for (per in PERIOD_LABELS) row[[per]] <- r6[match(per, PERIOD_LABELS)]
        row$avg10y_difference <- if (!is.null(m)) m$avg10_diff else NA_real_
        row$pct10y_change <- if (!is.null(m)) m$pct10_change else NA_real_
        row$p_trend_linear <- orth_linear_p(r6, s6, unname(PERIOD_MID[PERIOD_LABELS]))
        row$p_slope_continuous <- if (!is.null(m)) m$p_slope_continuous else NA_real_
        t3_rows[[paste(sd$group, lv, sx)]] <- row
      }
    }
  }
  t3 <- do.call(rbind, t3_rows); rownames(t3) <- NULL
  write.csv(t3, file.path(TAB_DIR, "Table3_allcause_trends_by_strata_tidy.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  t3_out <- unique(t3[, c("group", "stratum", "rate_type")])
  t3_out <- t3_out[order(match(t3_out$group, c("Race/Ethnicity", "Age group", "Education"))), ]
  for (sx in c("Men", "Women")) {
    r <- t3[t3$sex == sx, ]; idx <- match(paste(t3_out$group, t3_out$stratum), paste(r$group, r$stratum))
    for (per in PERIOD_LABELS) t3_out[[paste0(sx, "_", per)]] <- sprintf("%.2f", r[[per]][idx])
    t3_out[[paste0(sx, "_avg10y_difference")]] <- sprintf("%.2f", r$avg10y_difference[idx])
    t3_out[[paste0(sx, "_10y_pct_change")]] <- sprintf("%.1f", r$pct10y_change[idx])
    t3_out[[paste0(sx, "_p_trend_linear")]] <- p_fmt(r$p_trend_linear[idx])
  }
  write.csv(t3_out, file.path(TAB_DIR, "Table3_allcause_trends_by_strata.csv"),
            row.names = FALSE, fileEncoding = "UTF-8")
  
  cat("  已输出 Table1-4 (results/tables/)\n")
  cat("===== 第 10 节完成 =====\n\n")
}

run_section10()

cat("\n=========================================================\n")
cat("  全部分析完成!\n")
cat("  结果目录: ", RES_DIR, "\n")
cat("=========================================================\n")
