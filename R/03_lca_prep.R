## Separate import for the latent class analysis (adds education and keeps 'don't know' as a category).
## Creates df_combined_lca.
suppressPackageStartupMessages({library(tidyverse); library(readxl); library(poLCA)})
pre <- read_excel("data/Bear_Bile_Demand_Reduction_Pre-Implementation_Survey_-_all_versions_-_Vietnamese_-_2025-06-17-20-07-41.xlsx")
post <- read_excel("data/Bear_Bile_Demand_Reduction_Post-Implementation_Survey_-_all_versions_-_English_en_-_2025-06-17-20-03-10.xlsx")
pre <- janitor::clean_names(pre)
post <- janitor::clean_names(post)


pre$interview_details_chon_xa_ban_dang_sinh_song <- as.factor(pre$interview_details_chon_xa_ban_dang_sinh_song)
pre$phan_2_thong_tin_ca_nhan_ban_co_phai_la_nguoi_dan_xa_nay_khong <- as.factor(pre$phan_2_thong_tin_ca_nhan_ban_co_phai_la_nguoi_dan_xa_nay_khong)
pre$phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_nuoi_tui_mat_gau_nuoi_la_khi_nao <- as.factor(pre$phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_nuoi_tui_mat_gau_nuoi_la_khi_nao)
pre$phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_hoang_da_tui_mat_gau_hoang_da_la_khi_nao <- as.factor(pre$phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_hoang_da_tui_mat_gau_hoang_da_la_khi_nao)
pre$phan_3_phuong_phap_crosswise_1_ban_sinh_tu_thang_8_den_thang_12_2_ban_da_su_dung_mat_gau <- as.factor(pre$phan_3_phuong_phap_crosswise_1_ban_sinh_tu_thang_8_den_thang_12_2_ban_da_su_dung_mat_gau)
pre$phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc <- as.factor(pre$phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc)
pre$phan_4_su_dung_mat_gau_ban_da_bao_gio_nhan_duoc_mon_qua_la_mat_gau_tui_mat_gau_tu_ai_do_chua <- as.factor(pre$phan_4_su_dung_mat_gau_ban_da_bao_gio_nhan_duoc_mon_qua_la_mat_gau_tui_mat_gau_tu_ai_do_chua)
pre$phan_4_su_dung_mat_gau_ban_da_bao_gio_tang_mat_gau_tui_mat_gau_cho_ai_do_chua <- as.factor(pre$phan_4_su_dung_mat_gau_ban_da_bao_gio_tang_mat_gau_tui_mat_gau_cho_ai_do_chua)
pre$phan_4_su_dung_mat_gau_ban_da_bao_gio_tang_mat_gau_tui_mat_gau_cho_ai_do_chua <- as.factor(pre$phan_4_su_dung_mat_gau_ban_da_bao_gio_tang_mat_gau_tui_mat_gau_cho_ai_do_chua)
pre$phan_4_su_dung_mat_gau_ban_da_bao_gio_nhan_duoc_mon_qua_la_mat_gau_tui_mat_gau_tu_ai_do_chua <- as.factor(pre$phan_4_su_dung_mat_gau_ban_da_bao_gio_nhan_duoc_mon_qua_la_mat_gau_tui_mat_gau_tu_ai_do_chua)


target <- c("Xã Quỳnh Thọ", "xã_quỳnh_thọ")
pre_control_lca <- pre %>% 
  dplyr::filter(phan_1_su_cho_phep_theo_dao_duc_ban_co_dong_y_tham_gia_cuoc_khao_sat_nay_khong == "Có") %>% 
  dplyr::filter(interview_details_chon_xa_ban_dang_sinh_song %in% target) %>% 
  dplyr::filter(phan_2_thong_tin_ca_nhan_ban_co_phai_la_nguoi_dan_xa_nay_khong == "Có") %>% 
  mutate(bb_farm_last_year_num = dplyr::recode(phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_nuoi_tui_mat_gau_nuoi_la_khi_nao,
                                 "a1" = 1,
                                 "b1" = 1,
                                 "c1" = 0,
                                 "e1" = 0,
                                 "Hơn 10 năm trước" = 0,
                                 "Không nhớ" = 0,
                                 "Không sử dụng mật gấu nuôi" = 0,
                                 "Trong vòng sáu tháng qua" = 1,
                                 "Từ 1-5 năm trước" = 0,
                                 "Từ 6-10 năm trước" = 0,
                                 "Từ 6-12 tháng qua" = 1)) %>% 
  mutate(bb_wild_last_year_num = dplyr::recode(phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_hoang_da_tui_mat_gau_hoang_da_la_khi_nao,
                                        "a2" = 1,
                                        "b2" = 1,
                                        "d2" = 0,
                                        "Hơn 10 năm trước" = 0,
                                        "Không nhớ" = 0,
                                        "Không sử dụng mật gấu hoang dã" = 0,
                                        "Từ 1-5 năm trước" = 0,
                                        "Từ 6-10 năm trước" = 0)) %>% 
  mutate(crosswise = dplyr::recode(phan_3_phuong_phap_crosswise_1_ban_sinh_tu_thang_8_den_thang_12_2_ban_da_su_dung_mat_gau,
                            "both" = 1,
                            "Cả hai hoặc không câu trả lời nào của tôi là \"có\"" = 1,
                            "Chỉ một câu trả lời của tôi là \"có\""= 0,
                            "one" = 0)) %>% 
  dplyr::filter(age <160) %>% 
  mutate(belief_farmed_medicinal = fct_recode(phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc,
                                          "Neither agree nor disagree" = "Bình thường",
                                          "Agree" = "Đồng ý" ,
                                          "Strongly agree" = "Hoàn toàn đồng ý",
                                          "DK" ="Không biết",
                                          "Disagree" = "Không đồng ý",
                                          "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_wild_medicinal = fct_recode(phan_5_niem_tin_mat_gau_hoang_da_tui_mat_gau_hoang_da_co_gia_tri_y_hoc,
                                          "Neither agree nor disagree" = "Bình thường",
                                          "Agree" = "Đồng ý" ,
                                          "Strongly agree" = "Hoàn toàn đồng ý",
                                          "DK" ="Không biết",
                                          "Disagree" = "Không đồng ý",
                                          "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_buy_wild = fct_recode(phan_5_niem_tin_rat_de_tim_noi_mua_mat_gau_hoang_da_tui_mat_gau_hoang_da,
                                          "Neither agree nor disagree" = "Bình thường",
                                          "Agree" = "Đồng ý" ,
                                          "Strongly agree" = "Hoàn toàn đồng ý",
                                          "DK" ="Không biết",
                                          "Disagree" = "Không đồng ý",
                                          "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_buy_farm = fct_recode(phan_5_niem_tin_rat_de_tim_noi_mua_mat_gau_nuoi_tui_mat_gau_nuoi,
                                      "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_give_respect = fct_recode(phan_5_niem_tin_mat_gau_la_mot_mon_qua_the_hien_su_ton_trong,
                                      "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_give_care = fct_recode(phan_5_niem_tin_mat_gau_la_mot_mon_qua_the_hien_su_quan_tam,
                                          "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_find_wild = fct_recode(phan_5_niem_tin_gau_thi_de_tim_thay_trong_tu_nhien,
                                       "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_harm_wild = fct_recode(phan_5_niem_tin_su_dung_mat_gau_khong_gay_hai_cho_loai_gau_trong_tu_nhien,
                                       "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(receive_bb = fct_recode(phan_4_su_dung_mat_gau_ban_da_bao_gio_nhan_duoc_mon_qua_la_mat_gau_tui_mat_gau_tu_ai_do_chua,
                                       "1" = "yes",
                                       "0" = "no" ,
                                       "1" = "Có",
                                       "0" = "Không")) %>% 
   mutate(give_bb = fct_recode(phan_4_su_dung_mat_gau_ban_da_bao_gio_tang_mat_gau_tui_mat_gau_cho_ai_do_chua,
                                       "1" = "yes",
                                       "0" = "no" ,
                                       "1" = "Có",
                                       "0" = "Không")) %>% 
  mutate(time = 0, group = 0)

treatment_target <- c("Xã Quỳnh Lương", "xã_quỳnh_lương")
pre_treatment_lca <- pre %>% 
  dplyr::filter(pre$phan_1_su_cho_phep_theo_dao_duc_ban_co_dong_y_tham_gia_cuoc_khao_sat_nay_khong == "Có") %>%
  dplyr::filter(interview_details_chon_xa_ban_dang_sinh_song %in% treatment_target) %>% 
  dplyr::filter(phan_2_thong_tin_ca_nhan_ban_co_phai_la_nguoi_dan_xa_nay_khong == "Có") %>% 
  mutate(bb_farm_last_year_num = dplyr::recode(phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_nuoi_tui_mat_gau_nuoi_la_khi_nao,
                                        "a1" = 1,
                                        "b1" = 1,
                                        "c1" = 0,
                                        "e1" = 0,
                                        "Hơn 10 năm trước" = 0,
                                        "Không nhớ" = 0,
                                        "Không sử dụng mật gấu nuôi" = 0,
                                        "Trong vòng sáu tháng qua" = 1,
                                        "Từ 1-5 năm trước" = 0,
                                        "Từ 6-10 năm trước" = 0,
                                        "Từ 6-12 tháng qua" = 1)) %>% 
  mutate(bb_wild_last_year_num = dplyr::recode(phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_hoang_da_tui_mat_gau_hoang_da_la_khi_nao,
                                        "a2" = 1,
                                        "b2" = 1,
                                        "d2" = 0,
                                        "Hơn 10 năm trước" = 0,
                                        "Không nhớ" = 0,
                                        "Không sử dụng mật gấu hoang dã" = 0,
                                        "Từ 1-5 năm trước" = 0,
                                        "Từ 6-10 năm trước" = 0)) %>% 
  mutate(crosswise = dplyr::recode(phan_3_phuong_phap_crosswise_1_ban_sinh_tu_thang_8_den_thang_12_2_ban_da_su_dung_mat_gau,
                            "both" = 1,
                            "Cả hai hoặc không câu trả lời nào của tôi là \"có\"" = 1,
                            "Chỉ một câu trả lời của tôi là \"có\""= 0,
                            "one" = 0)) %>% 
  dplyr::filter(age <160) %>% 
  mutate(belief_farmed_medicinal = fct_recode(phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc,
                                              "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_wild_medicinal = fct_recode(phan_5_niem_tin_mat_gau_hoang_da_tui_mat_gau_hoang_da_co_gia_tri_y_hoc,
                                              "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_buy_wild = fct_recode(phan_5_niem_tin_rat_de_tim_noi_mua_mat_gau_hoang_da_tui_mat_gau_hoang_da,
                                      "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_buy_farm = fct_recode(phan_5_niem_tin_rat_de_tim_noi_mua_mat_gau_nuoi_tui_mat_gau_nuoi,
                                      "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_give_respect = fct_recode(phan_5_niem_tin_mat_gau_la_mot_mon_qua_the_hien_su_ton_trong,
                                          "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_give_care = fct_recode(phan_5_niem_tin_mat_gau_la_mot_mon_qua_the_hien_su_quan_tam,
                                       "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_find_wild = fct_recode(phan_5_niem_tin_gau_thi_de_tim_thay_trong_tu_nhien,
                                       "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_harm_wild = fct_recode(phan_5_niem_tin_su_dung_mat_gau_khong_gay_hai_cho_loai_gau_trong_tu_nhien,
                                       "Neither agree nor disagree" = "Bình thường",
                                      "Agree" = "Đồng ý" ,
                                      "Strongly agree" = "Hoàn toàn đồng ý",
                                      "DK" ="Không biết",
                                      "Disagree" = "Không đồng ý",
                                      "Strongly disagree" = "Hoàn toàn không đồng ý")) %>% 
  mutate(receive_bb = fct_recode(phan_4_su_dung_mat_gau_ban_da_bao_gio_nhan_duoc_mon_qua_la_mat_gau_tui_mat_gau_tu_ai_do_chua,
                               "1" = "yes",
                               "0" = "no" ,
                               "1" = "Có",
                               "0" = "Không")) %>% 
  mutate(give_bb = fct_recode(phan_4_su_dung_mat_gau_ban_da_bao_gio_tang_mat_gau_tui_mat_gau_cho_ai_do_chua,
                               "1" = "yes",
                               "0" = "no" ,
                               "1" = "Có",
                               "0" = "Không")) %>% 
  mutate(time = 0, group = 1)

#Post
post_control_lca <- post %>% 
  dplyr::filter(post$do_you_agree_to_participate_in_this_survey == "Yes") %>% 
  dplyr::filter(select_which_commune_you_are_in == "Xã Quỳnh Thọ") %>% 
  dplyr::filter(is.na(if_so_when_did_you_last_live_in_this_commune_can_estimate_the_time) | year(if_so_when_did_you_last_live_in_this_commune_can_estimate_the_time) >= 2023) %>% 
  mutate(bb_farm_last_year_num = dplyr::recode(when_was_the_most_recent_time_you_used_farmed_bear_bile_farmed_gallbladder,
                                        "Between 1-5 years ago" = 0,
                                        "Between 6-10 years ago" = 0,
                                        "Between the last 6-12 months" = 1,
                                        "Don't remember" = 0,
                                        "More than 10 years ago" = 0,
                                        "Within the last six months" = 1)) %>% 
  mutate(crosswise = dplyr::recode(x1_you_were_born_between_august_and_december_2_you_have_used_bear_bile,
                            "Both or none of my answers are \"Yes\"." = 1,
                            "Only one of my answers is \"Yes\"." = 0)) %>% 
  dplyr::filter(age <160 & age >18) %>% 
  mutate(belief_farmed_medicinal = fct_recode(farmed_bear_bile_has_medicinal_value,
                                              "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_wild_medicinal = fct_recode(wild_bear_bile_bear_gallbladder_has_medicinal_value,
                                              "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_buy_wild = fct_recode(it_is_easy_to_find_places_to_buy_wild_bear_bile_bear_gallbladder,
                                            "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_buy_farm = fct_recode(it_is_easy_to_find_places_to_buy_farmed_bear_bile_bear_gallbladder,
                                     "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_give_respect = fct_recode(a_gift_of_bear_bile_shows_respect,
                                      "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_give_care = fct_recode(a_gift_of_bear_bile_shows_caring,
                                          "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_find_wild = fct_recode(bears_are_common_to_find_in_the_wild,
                                      "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_harm_wild = fct_recode(using_bear_bile_does_not_harm_bears_in_the_wild,
                                       "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(receive_bb = fct_recode(have_you_ever_received_a_gift_of_bear_bile_bear_gallbladder_from_someone_as_a_gift,
                               "1" = "Yes",
                               "0" = "No")) %>% 
  mutate(give_bb = fct_recode(have_you_ever_given_bear_bile_bear_gallbladder_to_someone_as_a_gift,
                               "1" = "Yes",
                               "0" = "No")) %>% 
  mutate(time = 1, group = 0)

post_treatment_lca <- post %>% 
  dplyr::filter(post$do_you_agree_to_participate_in_this_survey == "Yes") %>% 
  dplyr::filter(select_which_commune_you_are_in == "Xã Quỳnh Lương") %>% 
  dplyr::filter(is.na(if_so_when_did_you_last_live_in_this_commune_can_estimate_the_time) | year(if_so_when_did_you_last_live_in_this_commune_can_estimate_the_time) >= 2023) %>% 
  mutate(bb_farm_last_year_num = dplyr::recode(when_was_the_most_recent_time_you_used_farmed_bear_bile_farmed_gallbladder,
                                        "Between 1-5 years ago" = 0,
                                        "Between 6-10 years ago" = 0,
                                        "Between the last 6-12 months" = 1,
                                        "Don't remember" = 0,
                                        "More than 10 years ago" = 0,
                                        "Within the last six months" = 1)) %>% 
  mutate(crosswise = dplyr::recode(x1_you_were_born_between_august_and_december_2_you_have_used_bear_bile,
                            "Both or none of my answers are \"Yes\"." = 1,
                            "Only one of my answers is \"Yes\"." = 0)) %>% 
  dplyr::filter(age <150 & age >18) %>% 
  mutate(belief_farmed_medicinal = fct_recode(farmed_bear_bile_has_medicinal_value,
                                              "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_wild_medicinal = fct_recode(wild_bear_bile_bear_gallbladder_has_medicinal_value,
                                              "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_buy_wild = fct_recode(it_is_easy_to_find_places_to_buy_wild_bear_bile_bear_gallbladder,
                                      "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_buy_farm = fct_recode(it_is_easy_to_find_places_to_buy_farmed_bear_bile_bear_gallbladder,
                                      "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_give_respect = fct_recode(a_gift_of_bear_bile_shows_respect,
                                          "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_give_care = fct_recode(a_gift_of_bear_bile_shows_caring,
                                      "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_find_wild = fct_recode(bears_are_common_to_find_in_the_wild,
                                       "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(belief_harm_wild = fct_recode(using_bear_bile_does_not_harm_bears_in_the_wild,
                                       "Neutral" = "Neutral",
                                              "Agree" = "Agree" ,
                                              "Strongly agree" = "Strongly agree",
                                              "DK" ="I don't know",
                                              "Disagree" = "Disagree",
                                              "Strongly disagree" = "Strongly disagree")) %>% 
  mutate(receive_bb = fct_recode(have_you_ever_received_a_gift_of_bear_bile_bear_gallbladder_from_someone_as_a_gift,
                               "1" = "Yes",
                               "0" = "No")) %>% 
  mutate(give_bb = fct_recode(have_you_ever_given_bear_bile_bear_gallbladder_to_someone_as_a_gift,
                               "1" = "Yes",
                               "0" = "No")) %>% 
  mutate(time = 1, group = 1)


pre_control_lca <- pre_control_lca %>% 
  rename(medicine_used = phan_2_thong_tin_ca_nhan_ban_da_su_dung_hinh_thuc_cham_soc_y_te_nao_trong_12_thang_qua_danh_vao_tat_ca_su_lua_chon_phu_hop) %>% 
  rename(farmed_medicinal = phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc) %>% 
  rename(education = phan_2_thong_tin_ca_nhan_trinh_do_hoc_van_cao_nhat_ma_ban_da_hoan_thanh_la_gi) #5/14/26: currently adding in socio-demographic attributes

pre_treatment_lca <- pre_treatment_lca %>% 
  rename(medicine_used = phan_2_thong_tin_ca_nhan_ban_da_su_dung_hinh_thuc_cham_soc_y_te_nao_trong_12_thang_qua_danh_vao_tat_ca_su_lua_chon_phu_hop) %>% 
  rename(farmed_medicinal = phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc) %>% 
  rename(education = phan_2_thong_tin_ca_nhan_trinh_do_hoc_van_cao_nhat_ma_ban_da_hoan_thanh_la_gi)

post_control_lca <- post_control_lca %>% 
  rename(medicine_used = which_types_of_medical_care_have_you_used_in_the_last_12_months_mark_all_that_apply) %>% 
  rename(farmed_medicinal = farmed_bear_bile_has_medicinal_value) %>% 
  rename(education = what_is_the_highest_level_of_education_you_have_completed)
  
post_treatment_lca <- post_treatment_lca %>% 
  rename(medicine_used = which_types_of_medical_care_have_you_used_in_the_last_12_months_mark_all_that_apply) %>% 
  rename(farmed_medicinal = farmed_bear_bile_has_medicinal_value) %>% 
  rename(education = what_is_the_highest_level_of_education_you_have_completed)

#education level reclassification
pre_control_lca$education <- as.factor(pre_control_lca$education)
levels(pre_control_lca$education)

pre_control_lca <- pre_control_lca %>% 
  mutate(education = fct_recode(education,
                                       "None" = "Không",
                                        "College" = "Cao đẳng" ,
                                        "University" = "Đại học",
                                        "Middle School" ="THCS",
                                        "High School" = "THPT",
                                        "Elementary School" = "Tiểu học"))

pre_treatment_lca <- pre_treatment_lca %>% 
  mutate(education = fct_recode(education,
                                       "None" = "Không",
                                        "College" = "Cao đẳng" ,
                                        "University" = "Đại học",
                                        "Middle School" ="THCS",
                                        "High School" = "THPT",
                                        "Elementary School" = "Tiểu học"))


post_control_lca$education <-as.factor(post_control_lca$education)
levels(post_control_lca$education) 

post_control_lca <- post_control_lca %>% 
  mutate(education = fct_recode(education,
                                       "None" = "None",
                                        "College" = "College" ,
                                        "University" = "Bachelor's degree",
                                        "Middle School" ="Secondary school",
                                        "High School" = "High school",
                                        "Elementary School" = "Primary school"))
  
post_treatment_lca$education <-as.factor(post_treatment_lca$education)
levels(post_treatment_lca$education) 

post_treatment_lca <- post_treatment_lca %>% 
  mutate(education = fct_recode(education,
                                       "None" = "None",
                                        "College" = "College" ,
                                        "University" = "Bachelor's degree",
                                        "Middle School" ="Secondary school",
                                        "High School" = "High school",
                                        "Elementary School" = "Primary school"))


#bb use
pre_control_lca$bb_farm_last_year_num[is.na(pre_control_lca$bb_farm_last_year_num)] <- 0
pre_treatment_lca$bb_farm_last_year_num[is.na(pre_treatment_lca$bb_farm_last_year_num)] <- 0
post_control_lca$bb_farm_last_year_num[is.na(post_control_lca$bb_farm_last_year_num)] <- 0
post_treatment_lca$bb_farm_last_year_num[is.na(post_treatment_lca$bb_farm_last_year_num)] <- 0

#subset datasets prior to combination
pre_control_lca_sub <- pre_control_lca %>% 
  dplyr::select(group, time, age, medicine_used, gender, belief_farmed_medicinal, belief_wild_medicinal, belief_find_wild, give_bb, receive_bb, bb_farm_last_year_num, belief_buy_wild, belief_buy_farm, belief_give_respect, belief_give_care, belief_harm_wild, education)
pre_treatment_lca_sub <- pre_treatment_lca %>% 
  dplyr::select(group, time, age, medicine_used, gender, belief_farmed_medicinal, belief_wild_medicinal, belief_find_wild, give_bb, receive_bb, bb_farm_last_year_num, belief_buy_wild, belief_buy_farm, belief_give_respect, belief_give_care, belief_harm_wild, education)
post_control_lca_sub <- post_control_lca %>% 
  dplyr::select(group, time, age, medicine_used, gender, belief_farmed_medicinal, belief_wild_medicinal, belief_find_wild, give_bb, receive_bb, bb_farm_last_year_num, belief_buy_wild, belief_buy_farm, belief_give_respect, belief_give_care, belief_harm_wild, education)
post_treatment_lca_sub <- post_treatment_lca %>% 
  dplyr::select(group, time, age, medicine_used, gender, belief_farmed_medicinal, belief_wild_medicinal, belief_find_wild, give_bb, receive_bb, bb_farm_last_year_num, belief_buy_wild, belief_buy_farm, belief_give_respect, belief_give_care, belief_harm_wild, education)

#combine to one master dataset
df_combined_lca <- rbind(pre_control_lca_sub, pre_treatment_lca_sub, post_control_lca_sub, post_treatment_lca_sub)

#collpase medicine use
df_combined_lca$medicine_used_collapsed <- fct_collapse(df_combined_lca$medicine_used,
  Western = c("Western medicine", "Thuốc tây", "Western medicine Other"),
  Herbal = c("Herbal-based traditional medicine", 
                  "Y học cổ truyền dựa trên thực vật",
             "Herbal"),
  Animal = c("Y học cổ truyền dựa trên động vật"),
  Spiritual = c("Spiritual/Shaman", "Tâm linh/thầy cúng"),
  Mixed_non_animal = c("Western medicine Herbal-based traditional medicine",
            "Western medicine Spiritual/Shaman Herbal-based traditional medicine",
            "Herbal-based traditional medicine Western medicine",
            "Thuốc tây Khác Y học cổ truyền dựa trên thực vật",
            "Thuốc tây Tâm linh/thầy cúng",
            "Thuốc tây Tâm linh/thầy cúng Y học cổ truyền dựa trên thực vật",
            "Thuốc tây Y học cổ truyền dựa trên thực vật",
            "Y học cổ truyền dựa trên thực vật Thuốc tây"),
  Mixed_animal = c("Animal-based traditional medicine Herbal-based traditional medicine",
                   "Thuốc tây Y học cổ truyền dựa trên động vật Y học cổ truyền dựa trên thực vật",
                   "Thuốc tây Y học cổ truyền dựa trên thực vật Y học cổ truyền dựa trên động vật",
                   "Western medicine Animal-based traditional medicine",
                   "Western medicine Animal-based traditional medicine Herbal-based traditional medicine",
                   "Western medicine Herbal-based traditional medicine Animal-based traditional medicine",
                   "Y học cổ truyền dựa trên động vật Thuốc tây Y học cổ truyền dựa trên thực vật",
                   "Y học cổ truyền dựa trên thực vật Thuốc tây Y học cổ truyền dựa trên động vật"),
  None = c("Không", "None"),
  Other = c("Khác")
)

df_combined_lca$age_squared <- df_combined_lca$age^2

df_combined_lca$belief_farmed_medicinal <- fct_collapse(df_combined_lca$belief_farmed_medicinal,
  Strongly_disagree = c("Strongly disagree", "1"),
  Neither_agree_nor_disagree = c("Neither agree nor disagree", 
                  "Neutral",
             "3"),
  Strongly_agree = c("Strongly agree", "5"))

df_combined_lca$belief_wild_medicinal <- fct_collapse(df_combined_lca$belief_wild_medicinal,
  Neither_agree_nor_disagree = c("Neither agree nor disagree", 
                  "Neutral"))

df_combined_lca$belief_find_wild <- fct_collapse(df_combined_lca$belief_find_wild,
  Neither_agree_nor_disagree = c("Neither agree nor disagree", 
                  "Neutral"))

df_combined_lca$belief_buy_wild <- fct_collapse(df_combined_lca$belief_buy_wild,
  Neither_agree_nor_disagree = c("Neither agree nor disagree", 
                  "Neutral"))

df_combined_lca$belief_buy_farm <- fct_collapse(df_combined_lca$belief_buy_farm,
  Neither_agree_nor_disagree = c("Neither agree nor disagree", 
                  "Neutral"))

df_combined_lca$belief_give_respect <- fct_collapse(df_combined_lca$belief_give_respect,
  Neither_agree_nor_disagree = c("Neither agree nor disagree", 
                  "Neutral"))

df_combined_lca$belief_give_care <- fct_collapse(df_combined_lca$belief_give_care,
  Neither_agree_nor_disagree = c("Neither agree nor disagree", 
                  "Neutral"))

df_combined_lca$belief_harm_wild <- fct_collapse(df_combined_lca$belief_harm_wild,
  Neither_agree_nor_disagree = c("Neither agree nor disagree", 
                  "Neutral"))

## need to order factor levels
df_combined_lca <- df_combined_lca %>% 
  mutate(belief_wild_medicinal = fct_recode(belief_wild_medicinal,
                                        "Strongly_disagree" = "Strongly disagree",
                                        "Disagree" = "Disagree",
                                        "Neither_agree_nor_disagree" = "Neither_agree_nor_disagree" ,
                                        "Agree" = "Agree",
                                        "Strongly_agree" ="Strongly agree",
                                        "DK" = "DK")) %>% 
  mutate(belief_find_wild = fct_recode(belief_find_wild,
                                        "Strongly_disagree" = "Strongly disagree",
                                        "Disagree" = "Disagree",
                                        "Neither_agree_nor_disagree" = "Neither_agree_nor_disagree" ,
                                        "Agree" = "Agree",
                                        "Strongly_agree" ="Strongly agree",
                                        "DK" = "DK")) %>% 
  mutate(belief_buy_wild = fct_recode(belief_buy_wild,
                                        "Strongly_disagree" = "Strongly disagree",
                                        "Disagree" = "Disagree",
                                        "Neither_agree_nor_disagree" = "Neither_agree_nor_disagree" ,
                                        "Agree" = "Agree",
                                        "Strongly_agree" ="Strongly agree",
                                        "DK" = "DK")) %>% 
  mutate(belief_buy_farm = fct_recode(belief_buy_farm,
                                        "Strongly_disagree" = "Strongly disagree",
                                        "Disagree" = "Disagree",
                                        "Neither_agree_nor_disagree" = "Neither_agree_nor_disagree" ,
                                        "Agree" = "Agree",
                                        "Strongly_agree" ="Strongly agree",
                                        "DK" = "DK")) %>% 
    mutate(belief_give_respect = fct_recode(belief_give_respect,
                                        "Strongly_disagree" = "Strongly disagree",
                                        "Disagree" = "Disagree",
                                        "Neither_agree_nor_disagree" = "Neither_agree_nor_disagree" ,
                                        "Agree" = "Agree",
                                        "Strongly_agree" ="Strongly agree",
                                        "DK" = "DK")) %>% 
  mutate(belief_give_care = fct_recode(belief_give_care,
                                        "Strongly_disagree" = "Strongly disagree",
                                        "Disagree" = "Disagree",
                                        "Neither_agree_nor_disagree" = "Neither_agree_nor_disagree" ,
                                        "Agree" = "Agree",
                                        "Strongly_agree" ="Strongly agree",
                                        "DK" = "DK")) %>% 
  mutate(belief_harm_wild = fct_recode(belief_harm_wild,
                                        "Strongly_disagree" = "Strongly disagree",
                                        "Disagree" = "Disagree",
                                        "Neither_agree_nor_disagree" = "Neither_agree_nor_disagree" ,
                                        "Agree" = "Agree",
                                        "Strongly_agree" ="Strongly agree",
                                        "DK" = "DK"))


df_combined_lca <- df_combined_lca %>%
  mutate(across(
    starts_with("belief_"),
    ~ fct_relevel(.x,
      "Strongly_disagree",
      "Disagree",
      "Neither_agree_nor_disagree",
      "Agree",
      "Strongly_agree",
      "DK"
    )
  ))

