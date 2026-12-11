## Import, subset and combine the pre (2022, Vietnamese) and post (2025, English) survey exports.
## Creates pre_control, pre_treatment, post_control, post_treatment and df_combined.
suppressPackageStartupMessages({library(tidyverse); library(readxl)})
pre <- read_excel("data/Bear_Bile_Demand_Reduction_Pre-Implementation_Survey_-_all_versions_-_Vietnamese_-_2025-06-17-20-07-41.xlsx")
post <- read_excel("data/Bear_Bile_Demand_Reduction_Post-Implementation_Survey_-_all_versions_-_English_en_-_2025-06-17-20-03-10.xlsx")
pre <- janitor::clean_names(pre)
post <- janitor::clean_names(post)

#Pre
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
pre_control <- pre %>% 
  dplyr::filter(pre$phan_1_su_cho_phep_theo_dao_duc_ban_co_dong_y_tham_gia_cuoc_khao_sat_nay_khong == "Có") %>% 
  dplyr::filter(interview_details_chon_xa_ban_dang_sinh_song %in% target) %>% 
  dplyr::filter(phan_2_thong_tin_ca_nhan_ban_co_phai_la_nguoi_dan_xa_nay_khong == "Có") %>% 
  mutate(bb_farm_last_year_num = recode(phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_nuoi_tui_mat_gau_nuoi_la_khi_nao,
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
  mutate(bb_wild_last_year_num = recode(phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_hoang_da_tui_mat_gau_hoang_da_la_khi_nao,
                                        "a2" = 1,
                                        "b2" = 1,
                                        "d2" = 0,
                                        "Hơn 10 năm trước" = 0,
                                        "Không nhớ" = 0,
                                        "Không sử dụng mật gấu hoang dã" = 0,
                                        "Từ 1-5 năm trước" = 0,
                                        "Từ 6-10 năm trước" = 0)) %>% 
  mutate(crosswise = recode(phan_3_phuong_phap_crosswise_1_ban_sinh_tu_thang_8_den_thang_12_2_ban_da_su_dung_mat_gau,
                            "both" = 1,
                            "Cả hai hoặc không câu trả lời nào của tôi là \"có\"" = 1,
                            "Chỉ một câu trả lời của tôi là \"có\""= 0,
                            "one" = 0)) %>% 
  dplyr::filter(age <160) %>% 
  mutate(belief_farmed_medicinal = fct_recode(phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc,
                                          "3" = "Bình thường",
                                          "4" = "Đồng ý" ,
                                          "5" = "Hoàn toàn đồng ý",
                                          NULL ="Không biết",
                                          "2" = "Không đồng ý",
                                          "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_wild_medicinal = fct_recode(phan_5_niem_tin_mat_gau_hoang_da_tui_mat_gau_hoang_da_co_gia_tri_y_hoc,
                                              "3" = "Bình thường",
                                              "4" = "Đồng ý" ,
                                              "5" = "Hoàn toàn đồng ý",
                                              NULL ="Không biết",
                                              "2" = "Không đồng ý",
                                              "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_buy_wild = fct_recode(phan_5_niem_tin_rat_de_tim_noi_mua_mat_gau_hoang_da_tui_mat_gau_hoang_da,
                                            "3" = "Bình thường",
                                            "4" = "Đồng ý" ,
                                            "5" = "Hoàn toàn đồng ý",
                                            NULL ="Không biết",
                                            "2" = "Không đồng ý",
                                            "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_buy_farm = fct_recode(phan_5_niem_tin_rat_de_tim_noi_mua_mat_gau_nuoi_tui_mat_gau_nuoi,
                                      "3" = "Bình thường",
                                      "4" = "Đồng ý" ,
                                      "5" = "Hoàn toàn đồng ý",
                                      NULL ="Không biết",
                                      "2" = "Không đồng ý",
                                      "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_give_respect = fct_recode(phan_5_niem_tin_mat_gau_la_mot_mon_qua_the_hien_su_ton_trong,
                                      "3" = "Bình thường",
                                      "4" = "Đồng ý" ,
                                      "5" = "Hoàn toàn đồng ý",
                                      NULL ="Không biết",
                                      "2" = "Không đồng ý",
                                      "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_give_care = fct_recode(phan_5_niem_tin_mat_gau_la_mot_mon_qua_the_hien_su_quan_tam,
                                          "3" = "Bình thường",
                                          "4" = "Đồng ý" ,
                                          "5" = "Hoàn toàn đồng ý",
                                          NULL ="Không biết",
                                          "2" = "Không đồng ý",
                                          "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_find_wild = fct_recode(phan_5_niem_tin_gau_thi_de_tim_thay_trong_tu_nhien,
                                       "3" = "Bình thường",
                                       "4" = "Đồng ý" ,
                                       "5" = "Hoàn toàn đồng ý",
                                       NULL ="Không biết",
                                       "2" = "Không đồng ý",
                                       "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_harm_wild = fct_recode(phan_5_niem_tin_su_dung_mat_gau_khong_gay_hai_cho_loai_gau_trong_tu_nhien,
                                       "3" = "Bình thường",
                                       "4" = "Đồng ý" ,
                                       "5" = "Hoàn toàn đồng ý",
                                       NULL ="Không biết",
                                       "2" = "Không đồng ý",
                                       "1" = "Hoàn toàn không đồng ý")) %>% 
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
pre_treatment <- pre %>% 
  dplyr::filter(pre$phan_1_su_cho_phep_theo_dao_duc_ban_co_dong_y_tham_gia_cuoc_khao_sat_nay_khong == "Có") %>%
  dplyr::filter(interview_details_chon_xa_ban_dang_sinh_song %in% treatment_target) %>% 
  dplyr::filter(phan_2_thong_tin_ca_nhan_ban_co_phai_la_nguoi_dan_xa_nay_khong == "Có") %>% 
  mutate(bb_farm_last_year_num = recode(phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_nuoi_tui_mat_gau_nuoi_la_khi_nao,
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
  mutate(bb_wild_last_year_num = recode(phan_4_su_dung_mat_gau_lan_gan_day_nhat_ban_su_dung_mat_gau_hoang_da_tui_mat_gau_hoang_da_la_khi_nao,
                                        "a2" = 1,
                                        "b2" = 1,
                                        "d2" = 0,
                                        "Hơn 10 năm trước" = 0,
                                        "Không nhớ" = 0,
                                        "Không sử dụng mật gấu hoang dã" = 0,
                                        "Từ 1-5 năm trước" = 0,
                                        "Từ 6-10 năm trước" = 0)) %>% 
  mutate(crosswise = recode(phan_3_phuong_phap_crosswise_1_ban_sinh_tu_thang_8_den_thang_12_2_ban_da_su_dung_mat_gau,
                            "both" = 1,
                            "Cả hai hoặc không câu trả lời nào của tôi là \"có\"" = 1,
                            "Chỉ một câu trả lời của tôi là \"có\""= 0,
                            "one" = 0)) %>% 
  dplyr::filter(age <160) %>% 
  mutate(belief_farmed_medicinal = fct_recode(phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc,
                                              "3" = "Bình thường",
                                              "4" = "Đồng ý" ,
                                              "5" = "Hoàn toàn đồng ý",
                                              NULL ="Không biết",
                                              "2" = "Không đồng ý",
                                              "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_wild_medicinal = fct_recode(phan_5_niem_tin_mat_gau_hoang_da_tui_mat_gau_hoang_da_co_gia_tri_y_hoc,
                                              "3" = "Bình thường",
                                              "4" = "Đồng ý" ,
                                              "5" = "Hoàn toàn đồng ý",
                                              NULL ="Không biết",
                                              "2" = "Không đồng ý",
                                              "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_buy_wild = fct_recode(phan_5_niem_tin_rat_de_tim_noi_mua_mat_gau_hoang_da_tui_mat_gau_hoang_da,
                                      "3" = "Bình thường",
                                      "4" = "Đồng ý" ,
                                      "5" = "Hoàn toàn đồng ý",
                                      NULL ="Không biết",
                                      "2" = "Không đồng ý",
                                      "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_buy_farm = fct_recode(phan_5_niem_tin_rat_de_tim_noi_mua_mat_gau_nuoi_tui_mat_gau_nuoi,
                                      "3" = "Bình thường",
                                      "4" = "Đồng ý" ,
                                      "5" = "Hoàn toàn đồng ý",
                                      NULL ="Không biết",
                                      "2" = "Không đồng ý",
                                      "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_give_respect = fct_recode(phan_5_niem_tin_mat_gau_la_mot_mon_qua_the_hien_su_ton_trong,
                                          "3" = "Bình thường",
                                          "4" = "Đồng ý" ,
                                          "5" = "Hoàn toàn đồng ý",
                                          NULL ="Không biết",
                                          "2" = "Không đồng ý",
                                          "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_give_care = fct_recode(phan_5_niem_tin_mat_gau_la_mot_mon_qua_the_hien_su_quan_tam,
                                       "3" = "Bình thường",
                                       "4" = "Đồng ý" ,
                                       "5" = "Hoàn toàn đồng ý",
                                       NULL ="Không biết",
                                       "2" = "Không đồng ý",
                                       "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_find_wild = fct_recode(phan_5_niem_tin_gau_thi_de_tim_thay_trong_tu_nhien,
                                       "3" = "Bình thường",
                                       "4" = "Đồng ý" ,
                                       "5" = "Hoàn toàn đồng ý",
                                       NULL ="Không biết",
                                       "2" = "Không đồng ý",
                                       "1" = "Hoàn toàn không đồng ý")) %>% 
  mutate(belief_harm_wild = fct_recode(phan_5_niem_tin_su_dung_mat_gau_khong_gay_hai_cho_loai_gau_trong_tu_nhien,
                                       "3" = "Bình thường",
                                       "4" = "Đồng ý" ,
                                       "5" = "Hoàn toàn đồng ý",
                                       NULL ="Không biết",
                                       "2" = "Không đồng ý",
                                       "1" = "Hoàn toàn không đồng ý")) %>% 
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
post$select_which_commune_you_are_in <- as.factor(post$select_which_commune_you_are_in)
post$when_was_the_most_recent_time_you_used_farmed_bear_bile_farmed_gallbladder <- as.factor(post$when_was_the_most_recent_time_you_used_farmed_bear_bile_farmed_gallbladder)
post$when_was_the_most_recent_time_you_used_wild_bear_bile_wild_gallbladder <- as.factor(post$when_was_the_most_recent_time_you_used_wild_bear_bile_wild_gallbladder)
post$x1_you_were_born_between_august_and_december_2_you_have_used_bear_bile <- as.factor(post$x1_you_were_born_between_august_and_december_2_you_have_used_bear_bile)
post$have_you_ever_received_a_gift_of_bear_bile_bear_gallbladder_from_someone_as_a_gift <- as.factor(post$have_you_ever_received_a_gift_of_bear_bile_bear_gallbladder_from_someone_as_a_gift)
post$have_you_ever_given_bear_bile_bear_gallbladder_to_someone_as_a_gift <- as.factor(post$have_you_ever_given_bear_bile_bear_gallbladder_to_someone_as_a_gift)
post$have_you_ever_received_a_gift_of_bear_bile_bear_gallbladder_from_someone_as_a_gift <- as.factor(post$have_you_ever_received_a_gift_of_bear_bile_bear_gallbladder_from_someone_as_a_gift)

post_control <- post %>% 
  dplyr::filter(post$do_you_agree_to_participate_in_this_survey == "Yes") %>% 
  dplyr::filter(select_which_commune_you_are_in == "Xã Quỳnh Thọ") %>% 
  dplyr::filter(is.na(if_so_when_did_you_last_live_in_this_commune_can_estimate_the_time) | year(if_so_when_did_you_last_live_in_this_commune_can_estimate_the_time) >= 2023) %>% 
  mutate(bb_farm_last_year_num = recode(when_was_the_most_recent_time_you_used_farmed_bear_bile_farmed_gallbladder,
                                        "Between 1-5 years ago" = 0,
                                        "Between 6-10 years ago" = 0,
                                        "Between the last 6-12 months" = 1,
                                        "Don't remember" = 0,
                                        "More than 10 years ago" = 0,
                                        "Within the last six months" = 1)) %>% 
  mutate(crosswise = recode(x1_you_were_born_between_august_and_december_2_you_have_used_bear_bile,
                            "Both or none of my answers are \"Yes\"." = 1,
                            "Only one of my answers is \"Yes\"." = 0)) %>% 
  dplyr::filter(age <160 & age >18) %>% 
  mutate(belief_farmed_medicinal = fct_recode(farmed_bear_bile_has_medicinal_value,
                                              "3" = "Neutral",
                                              "4" = "Agree" ,
                                              "5" = "Strongly agree",
                                              NULL ="I don't know",
                                              "2" = "Disagree",
                                              "1" = "Strongly disagree")) %>% 
  mutate(belief_wild_medicinal = fct_recode(wild_bear_bile_bear_gallbladder_has_medicinal_value,
                                              "3" = "Neutral",
                                              "4" = "Agree" ,
                                              "5" = "Strongly agree",
                                              NULL ="I don't know",
                                              "2" = "Disagree",
                                              "1" = "Strongly disagree")) %>% 
  mutate(belief_buy_wild = fct_recode(it_is_easy_to_find_places_to_buy_wild_bear_bile_bear_gallbladder,
                                            "3" = "Neutral",
                                            "4" = "Agree" ,
                                            "5" = "Strongly agree",
                                            NULL ="I don't know",
                                            "2" = "Disagree",
                                            "1" = "Strongly disagree")) %>% 
  mutate(belief_buy_farm = fct_recode(it_is_easy_to_find_places_to_buy_farmed_bear_bile_bear_gallbladder,
                                      "3" = "Neutral",
                                      "4" = "Agree" ,
                                      "5" = "Strongly agree",
                                      NULL ="I don't know",
                                      "2" = "Disagree",
                                      "1" = "Strongly disagree")) %>% 
  mutate(belief_give_respect = fct_recode(a_gift_of_bear_bile_shows_respect,
                                      "3" = "Neutral",
                                      "4" = "Agree" ,
                                      "5" = "Strongly agree",
                                      NULL ="I don't know",
                                      "2" = "Disagree",
                                      "1" = "Strongly disagree")) %>% 
  mutate(belief_give_care = fct_recode(a_gift_of_bear_bile_shows_caring,
                                          "3" = "Neutral",
                                          "4" = "Agree" ,
                                          "5" = "Strongly agree",
                                          NULL ="I don't know",
                                          "2" = "Disagree",
                                          "1" = "Strongly disagree")) %>% 
  mutate(belief_find_wild = fct_recode(bears_are_common_to_find_in_the_wild,
                                       "3" = "Neutral",
                                       "4" = "Agree" ,
                                       "5" = "Strongly agree",
                                       NULL ="I don't know",
                                       "2" = "Disagree",
                                       "1" = "Strongly disagree")) %>% 
  mutate(belief_harm_wild = fct_recode(using_bear_bile_does_not_harm_bears_in_the_wild,
                                       "3" = "Neutral",
                                       "4" = "Agree" ,
                                       "5" = "Strongly agree",
                                       NULL ="I don't know",
                                       "2" = "Disagree",
                                       "1" = "Strongly disagree")) %>% 
  mutate(receive_bb = fct_recode(have_you_ever_received_a_gift_of_bear_bile_bear_gallbladder_from_someone_as_a_gift,
                               "1" = "Yes",
                               "0" = "No")) %>% 
  mutate(give_bb = fct_recode(have_you_ever_given_bear_bile_bear_gallbladder_to_someone_as_a_gift,
                               "1" = "Yes",
                               "0" = "No")) %>% 
  mutate(time = 1, group = 0)

post_treatment <- post %>% 
  dplyr::filter(post$do_you_agree_to_participate_in_this_survey == "Yes") %>% 
  dplyr::filter(select_which_commune_you_are_in == "Xã Quỳnh Lương") %>% 
  dplyr::filter(is.na(if_so_when_did_you_last_live_in_this_commune_can_estimate_the_time) | year(if_so_when_did_you_last_live_in_this_commune_can_estimate_the_time) >= 2023) %>% 
  mutate(bb_farm_last_year_num = recode(when_was_the_most_recent_time_you_used_farmed_bear_bile_farmed_gallbladder,
                                        "Between 1-5 years ago" = 0,
                                        "Between 6-10 years ago" = 0,
                                        "Between the last 6-12 months" = 1,
                                        "Don't remember" = 0,
                                        "More than 10 years ago" = 0,
                                        "Within the last six months" = 1)) %>% 
  mutate(crosswise = recode(x1_you_were_born_between_august_and_december_2_you_have_used_bear_bile,
                            "Both or none of my answers are \"Yes\"." = 1,
                            "Only one of my answers is \"Yes\"." = 0)) %>% 
  dplyr::filter(age <150 & age >18) %>% 
  mutate(belief_farmed_medicinal = fct_recode(farmed_bear_bile_has_medicinal_value,
                                              "3" = "Neutral",
                                              "4" = "Agree" ,
                                              "5" = "Strongly agree",
                                              NULL ="I don't know",
                                              "2" = "Disagree",
                                              "1" = "Strongly disagree")) %>% 
  mutate(belief_wild_medicinal = fct_recode(wild_bear_bile_bear_gallbladder_has_medicinal_value,
                                              "3" = "Neutral",
                                              "4" = "Agree" ,
                                              "5" = "Strongly agree",
                                              NULL ="I don't know",
                                              "2" = "Disagree",
                                              "1" = "Strongly disagree")) %>% 
  mutate(belief_buy_wild = fct_recode(it_is_easy_to_find_places_to_buy_wild_bear_bile_bear_gallbladder,
                                      "3" = "Neutral",
                                      "4" = "Agree" ,
                                      "5" = "Strongly agree",
                                      NULL ="I don't know",
                                      "2" = "Disagree",
                                      "1" = "Strongly disagree")) %>% 
  mutate(belief_buy_farm = fct_recode(it_is_easy_to_find_places_to_buy_farmed_bear_bile_bear_gallbladder,
                                      "3" = "Neutral",
                                      "4" = "Agree" ,
                                      "5" = "Strongly agree",
                                      NULL ="I don't know",
                                      "2" = "Disagree",
                                      "1" = "Strongly disagree")) %>% 
  mutate(belief_give_respect = fct_recode(a_gift_of_bear_bile_shows_respect,
                                          "3" = "Neutral",
                                          "4" = "Agree" ,
                                          "5" = "Strongly agree",
                                          NULL ="I don't know",
                                          "2" = "Disagree",
                                          "1" = "Strongly disagree")) %>% 
  mutate(belief_give_care = fct_recode(a_gift_of_bear_bile_shows_caring,
                                       "3" = "Neutral",
                                       "4" = "Agree" ,
                                       "5" = "Strongly agree",
                                       NULL ="I don't know",
                                       "2" = "Disagree",
                                       "1" = "Strongly disagree")) %>% 
  mutate(belief_find_wild = fct_recode(bears_are_common_to_find_in_the_wild,
                                       "3" = "Neutral",
                                       "4" = "Agree" ,
                                       "5" = "Strongly agree",
                                       NULL ="I don't know",
                                       "2" = "Disagree",
                                       "1" = "Strongly disagree")) %>% 
  mutate(belief_harm_wild = fct_recode(using_bear_bile_does_not_harm_bears_in_the_wild,
                                       "3" = "Neutral",
                                       "4" = "Agree" ,
                                       "5" = "Strongly agree",
                                       NULL ="I don't know",
                                       "2" = "Disagree",
                                       "1" = "Strongly disagree")) %>% 
  mutate(receive_bb = fct_recode(have_you_ever_received_a_gift_of_bear_bile_bear_gallbladder_from_someone_as_a_gift,
                               "1" = "Yes",
                               "0" = "No")) %>% 
  mutate(give_bb = fct_recode(have_you_ever_given_bear_bile_bear_gallbladder_to_someone_as_a_gift,
                               "1" = "Yes",
                               "0" = "No")) %>% 
  mutate(time = 1, group = 1)


pre_control <- pre_control %>% 
  rename(medicine_used = phan_2_thong_tin_ca_nhan_ban_da_su_dung_hinh_thuc_cham_soc_y_te_nao_trong_12_thang_qua_danh_vao_tat_ca_su_lua_chon_phu_hop)

pre_treatment <- pre_treatment %>% 
  rename(medicine_used = phan_2_thong_tin_ca_nhan_ban_da_su_dung_hinh_thuc_cham_soc_y_te_nao_trong_12_thang_qua_danh_vao_tat_ca_su_lua_chon_phu_hop)

post_control <- post_control %>% 
  rename(medicine_used = which_types_of_medical_care_have_you_used_in_the_last_12_months_mark_all_that_apply)
  
post_treatment <- post_treatment %>% 
  rename(medicine_used = which_types_of_medical_care_have_you_used_in_the_last_12_months_mark_all_that_apply)

pre_control <- pre_control %>% 
  rename(farmed_medicinal = phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc)
pre_treatment <- pre_treatment %>% 
  rename(farmed_medicinal = phan_5_niem_tin_mat_gau_nuoi_co_gia_tri_y_hoc)
post_control <- post_control %>% 
  rename(farmed_medicinal = farmed_bear_bile_has_medicinal_value)
post_treatment <- post_treatment %>% 
  rename(farmed_medicinal = farmed_bear_bile_has_medicinal_value)

pre_control <- pre_control %>% 
  rename(find_wild = phan_5_niem_tin_gau_thi_de_tim_thay_trong_tu_nhien)
pre_treatment <- pre_treatment %>% 
  rename(find_wild = phan_5_niem_tin_gau_thi_de_tim_thay_trong_tu_nhien)
post_control <- post_control %>% 
  rename(find_wild = bears_are_common_to_find_in_the_wild)
post_treatment <- post_treatment %>% 
  rename(find_wild = bears_are_common_to_find_in_the_wild)

#bb use
pre_control$bb_farm_last_year_num[is.na(pre_control$bb_farm_last_year_num)] <- 0
pre_treatment$bb_farm_last_year_num[is.na(pre_treatment$bb_farm_last_year_num)] <- 0
post_control$bb_farm_last_year_num[is.na(post_control$bb_farm_last_year_num)] <- 0
post_treatment$bb_farm_last_year_num[is.na(post_treatment$bb_farm_last_year_num)] <- 0

#subset datasets prior to combination
pre_control_sub <- pre_control %>% 
  dplyr::select(group, time, age, medicine_used, gender, farmed_medicinal, find_wild, give_bb, receive_bb, bb_farm_last_year_num, belief_buy_wild, belief_buy_farm, belief_give_respect, belief_give_care, belief_harm_wild)
pre_treatment_sub <- pre_treatment %>% 
  dplyr::select(group, time, age, medicine_used, gender, farmed_medicinal, find_wild, give_bb, receive_bb, bb_farm_last_year_num, belief_buy_wild, belief_buy_farm, belief_give_respect, belief_give_care, belief_harm_wild)
post_control_sub <- post_control %>% 
  dplyr::select(group, time, age, medicine_used, gender, farmed_medicinal, find_wild, give_bb, receive_bb, bb_farm_last_year_num, belief_buy_wild, belief_buy_farm, belief_give_respect, belief_give_care, belief_harm_wild)
post_treatment_sub <- post_treatment %>% 
  dplyr::select(group, time, age, medicine_used, gender, farmed_medicinal, find_wild, give_bb, receive_bb, bb_farm_last_year_num, belief_buy_wild, belief_buy_farm, belief_give_respect, belief_give_care, belief_harm_wild)

#combine to one master dataset
df_combined <- rbind(pre_control_sub, pre_treatment_sub, post_control_sub, post_treatment_sub)


#| label: prep-vars

# time is already numeric: 0 = pre (2022), 1 = post (2025)
df_combined %>% count(group, time)

df_combined$medicine_used_collapsed <- fct_collapse(df_combined$medicine_used,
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

df_combined$farmed_medicinal_collapsed <- fct_collapse(df_combined$farmed_medicinal,
  Strongly_agree = c("5", "Hoàn toàn đồng ý", "Strongly agree"),
  Agree = c("Đồng ý", "Agree"),
  Neither_agree_nor_disagree = c("3", "Neutral", "Bình thường"),
  Disagree = c("Không đồng ý", "Disagree"),
  Strongly_disagree = c("Strongly disagree", "Hoàn toàn không đồng ý", "1"),
  DK = c("Không biết", "I don't know"))

df_combined$find_wild_collapsed <- fct_collapse(df_combined$find_wild,
  Strongly_agree = c("5", "Hoàn toàn đồng ý", "Strongly agree"),
  Agree = c("Đồng ý", "Agree"),
  Neither_agree_nor_disagree = c("3", "Neutral", "Bình thường"),
  Disagree = c("Không đồng ý", "Disagree"),
  Strongly_disagree = c("Strongly disagree", "Hoàn toàn không đồng ý", "1"),
  DK = c("Không biết", "I don't know"))

df_combined$age_squared <- df_combined$age^2

# Outcome counts by cell: sparse cells are why the standard GLM struggles
df_combined %>%
  group_by(group, time) %>%
  summarise(n = n(), users = sum(bb_farm_last_year_num), .groups = "drop")
