
setwd("C:/Users/user/Desktop/苦黄注射液上市后临床安全性再评价")


# ==================== 加载必要的包 ====================
library(readxl)
library(dplyr)
library(stringr)
library(tidyr)
library(purrr)
library(stringdist)

# ==================== 1. 读取数据 ====================
# MedDRA 层级文件
meddra <- read_excel("MedDRA.xlsx", sheet = 1)

# 不良反应数据（从文件读取 Excel 文件）
ae <- read_excel("adverse_events_from_text5.xlsx")

# 确认列名匹配：meddra 中有 llt_name_cn, pt_name_cn, soc_name_cn
# ae 中有 USUBJID, AESEQ, AETERM

# ==================== 2. 构建 LLT 到 SOC 的映射 ====================
llt_map <- meddra %>%
  select(llt_name_cn, pt_name_cn, soc_name_cn) %>%
  distinct()

# ==================== 3. 定义增强匹配函数 ====================
# 3.1 精确匹配
exact_match <- function(term, dict) {
  dict %>% filter(llt_name_cn == term)
}

# 3.2 模糊匹配（编辑距离 ≤ 2）
fuzzy_match <- function(term, dict, max_dist = 2) {
  dists <- stringdist::stringdist(term, dict$llt_name_cn, method = "lv")
  best_idx <- which.min(dists)
  if (length(best_idx) > 0 && dists[best_idx] <= max_dist) {
    return(dict[best_idx, ])
  } else {
    return(data.frame(llt_name_cn = character(), pt_name_cn = character(), soc_name_cn = character()))
  }
}

# 3.3 术语标准化：去除修饰词，统一同义词
normalize_term <- function(term) {
  term %>%
    str_replace_all("轻微", "") %>%
    str_replace_all("轻度", "") %>%
    str_replace_all("一过性", "") %>%
    str_replace_all("明显", "") %>%
    str_replace_all("加重", "") %>%
    str_replace_all("发红", "潮红") %>%          # 统一为“潮红”
    str_replace_all("张感", "胀感") %>%          # 错别字纠正
    str_replace_all("肿胀感", "肿胀") %>%
    str_trim()
}

# 3.4 按连接词拆分复合术语
split_compound <- function(term) {
  pattern <- "伴发|伴随|伴|及|和|与|并|合并|轻微|轻度|明显|加重"
  parts <- str_split(term, pattern, simplify = TRUE)
  parts <- str_trim(parts)
  parts <- parts[parts != "" & !grepl("^(轻微|轻度|明显|加重)$", parts)]
  if (length(parts) == 0) return(term)
  unique(parts)
}

# 3.5 增强版主匹配函数
match_term_enhanced <- function(term, dict) {
  clean_term <- normalize_term(term)
  
  # 先直接匹配
  direct <- exact_match(clean_term, dict)
  if (nrow(direct) > 0) return(direct[1, ])
  
  fuzzy <- fuzzy_match(clean_term, dict)
  if (nrow(fuzzy) > 0) return(fuzzy[1, ])
  
  # 拆分后再匹配
  sub_terms <- split_compound(clean_term)
  if (length(sub_terms) > 1) {
    results <- lapply(sub_terms, function(st) {
      res <- exact_match(st, dict)
      if (nrow(res) == 0) res <- fuzzy_match(st, dict)
      # 如果还不匹配，尝试去掉末尾的“感”字
      if (nrow(res) == 0 && str_detect(st, "感$")) {
        st2 <- str_replace(st, "感$", "")
        res <- exact_match(st2, dict)
        if (nrow(res) == 0) res <- fuzzy_match(st2, dict)
      }
      if (nrow(res) == 0) {
        return(data.frame(llt_name_cn = NA, pt_name_cn = NA, soc_name_cn = NA))
      } else {
        return(res[1, ])
      }
    })
    bind_rows(results)
  } else {
    return(data.frame(llt_name_cn = NA, pt_name_cn = NA, soc_name_cn = NA))
  }
}

# ==================== 4. 将 AE 术语映射到 MedDRA ====================
ae_mapped <- ae %>%
  rowwise() %>%
  mutate(matched = list(match_term_enhanced(AETERM, llt_map))) %>%
  ungroup() %>%
  unnest(cols = c(matched), keep_empty = TRUE)

# 查看未匹配的术语
unmatched <- ae_mapped %>% filter(is.na(soc_name_cn))
if(nrow(unmatched) > 0) {
  message("以下术语仍未匹配，请人工审核：")
  print(unique(unmatched$AETERM))
}

# 过滤掉未匹配的行（或人工修正后再合并）
ae_matched <- ae_mapped %>% filter(!is.na(soc_name_cn))

# ==================== 5. SOC 层面汇总 ====================
total_n <- nrow(ae_matched)

soc_summary <- ae_matched %>%
  group_by(soc_name_cn) %>%
  summarise(
    例次 = n(),
    构成比 = round(例次 / total_n * 100, 1)
  ) %>%
  ungroup() %>%
  arrange(desc(例次))

# ==================== 6. 按 PT 统计主要临床表现 ====================
pt_detail <- ae_matched %>%
  group_by(soc_name_cn, pt_name_cn) %>%
  summarise(pt例次 = n(), .groups = "drop") %>%
  group_by(soc_name_cn) %>%
  arrange(desc(pt例次), .by_group = TRUE) %>%
  summarise(
    主要临床表现 = paste0(pt_name_cn, "(", pt例次, ")", collapse = "，")
  ) %>%
  ungroup()

# ==================== 7. 合并生成最终汇总表 ====================
final_table <- soc_summary %>%
  left_join(pt_detail, by = "soc_name_cn") %>%
  rename(`系统-器官分类` = soc_name_cn,
         `构成比/%` = 构成比) %>%
  select(`系统-器官分类`, 例次, `构成比/%`, 主要临床表现)

# ==================== 8. 输出与保存 ====================
print(final_table)
write.csv(final_table, "MedDRA_汇总表1.4.xlsx", row.names = FALSE, fileEncoding = "UTF-8")



