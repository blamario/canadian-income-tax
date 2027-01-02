{-# LANGUAGE DisambiguateRecordFields, OverloadedStrings #-}

-- | The labels of the fields of the form BC479, read from the tooltips of the form
-- @data/pdf/479/5010-tc-fill-25e.pdf@ by @generate-field-labels@.  Regenerate the module, don't edit it.
module Tax.Canada.Province.BC.BC479.FieldLabels (bc479Labels) where

import Tax.FDF (FieldLabel (FieldLabel))
import Tax.Canada.Shared (SubCalculation (..))
import Tax.Canada.Province.BC.BC479.Types

bc479Labels :: BC479 FieldLabel
bc479Labels = BC479{
   page1 = Page1{
      line1_netIncome_self = FieldLabel ["1"] (Just "Column 1. You. Net income from line 23600 of the return. Or the amount you would have entered if the instructions on line 23600 said, if negative, show in brackets.") [],
      line1_netIncome_spouse = FieldLabel ["1"] (Just "Column 2. Your spouse or common-law partner. Net income from line 23600 of the return. Or the amount you would have entered if the instructions on line 23600 said, if negative, show in brackets.") [],
      line2_uccb_rdsp_repayment_self = FieldLabel ["2"] (Just "Column 1. You. Total of the universal child care benefit repayment, line 21300 of the return, and the registered disability savings plan income repayment, included on line 23200 of the return.") [],
      line2_uccb_rdsp_repayment_spouse = FieldLabel ["2"] (Just "Column 2. Your spouse or common-law partner. Total of the universal child care benefit repayment, line 21300 of the return, and the registered disability savings plan income repayment, included on line 23200 of the return.") [],
      line3_sum_self = FieldLabel ["3"] (Just "Column 1. You. Line 1 plus line 2.") [],
      line3_sum_spouse = FieldLabel ["3"] (Just "Column 2. Your spouse or common-law partner. Line 1 plus line 2.") [],
      line4_uccb_rdsp_income_self = FieldLabel ["4"] (Just "Column 1. You. Total of the universal child care benefit income, line 11700 of the return, and the registered disability savings plan income, line 12500 of the return.") [],
      line4_uccb_rdsp_income_spouse = FieldLabel ["4"] (Just "Column 2. Your spouse or common-law partner. Total of the universal child care benefit income, line 11700 of the return, and the registered disability savings plan income, line 12500 of the return.") [],
      line5_difference_self = FieldLabel ["5"] (Just "Column 1. You. Line 3 minus line 4. If negative, enter 0.") [],
      line5_difference_spouse = FieldLabel ["5"] (Just "Column 2. Your spouse or common-law partner. Line 3 minus line 4. If negative, enter 0.") [],
      line6_sum = FieldLabel ["6"] (Just "Adjusted family net income. Add the amounts from line 5 of columns 1 and 2.") [],
      line7_threshold = FieldLabel ["7"] (Just "If you had a spouse or common-law partner on December 31, 2025, enter $18,000. If not, enter $15,000.") [],
      line8_difference = FieldLabel ["8"] (Just "Income for the sales tax credit. Line 6 minus line 7. If negative, enter 0.") [],
      line_60330_sales = FieldLabel ["60330", "9"] (Just "Basic sales tax credit. Claim $75.") [],
      line_60350_spouse = FieldLabel ["60350", "10"] (Just "Additional credit for your spouse or common-law partner. Claim $75.") [],
      line11_sum = FieldLabel ["11"] (Just "Line 9 plus line 10.") [],
      line12_fraction = SubCalculation{
         calculation = FieldLabel [] (Just "Amount from line 8.") [],
         result = FieldLabel ["12"] (Just "Amount from line 8 multiplied by 2%.") []},
      line13_difference = FieldLabel ["13"] (Just "Sales tax credit. Line 11 minus line 12. If negative, enter 0.") [],
      line_60890_separate = FieldLabel ["60890"] (Just "Tick this box if, on December 31, 2025, you and your spouse or common-law partner occupied separate principal residences for medical reasons and you are both claiming the home renovation tax credit for seniors and persons with disabilities.") [],
      line_60480_renovation = FieldLabel ["60480"] (Just "Enter your home renovation expenses from line 5 of your Schedule BC(S12). Maximum $10,000.") [],
      line14_fraction = FieldLabel ["14"] (Just "Amount from line 60480 multiplied by 10%.") [],
      line15_sum = FieldLabel ["15"] (Just "Line 13 plus line 14.") []},
   page2 = Page2{
      line16_copy = FieldLabel ["16"] (Just "Enter the amount from line 15 of the previous page.") [],
      line17_venture = FieldLabel ["17"] (Just "Enter your unused venture capital tax credit from your most recent notice of assessment or reassessment.") [],
      line_60489_shares = FieldLabel ["60489", "18"] (Just "Enter the following information from your Certificate SBVC 10 for shares acquired from January 1, 2025 to March 3, 2025, that you did not elect to claim on you 2024 return. Tax credit amount.") [],
      line_60488_certificate = FieldLabel ["60488", "19"] (Just "Enter the following information from your Certificate SBVC 10 for shares acquired from January 1, 2025 to March 3, 2025, that you did not elect to claim on your 2024 return. Certificate number. 9 digits.") [],
      line20_sum = FieldLabel ["20"] (Just "Add lines 17 and 18. Maximum $120,000.") [],
      line_60490_shares = FieldLabel ["60490", "21"] (Just "Enter the following information from your Certificate SBVC 10 for shares acquired from March 4, 2025 to December 31, 2025. Tax credit amount.") [],
      line_60491_certificate = FieldLabel ["60491", "22"] (Just "Enter the following information from your Certificate SBVC 10 for shares acquired from March 4, 2025 to December 31, 2025. Certificate number. 9 digits.") [],
      line_60495_shares = FieldLabel ["60495", "23"] (Just "Enter the following information from your Certificate SBVC 10 for shares acquired in the first 60 days of 2026 that you elect to claim in 2025. Tax credit amount.") [],
      line_60496_certificate = FieldLabel ["60496", "24"] (Just "Enter the following information from your Certificate SBVC 10 for shares acquired in the fist 60 days of 2026 that you elect to claim in 2025. Certificate number. 9 digits.") [],
      line22_sum = SubCalculation{
         calculation = FieldLabel ["25"] (Just "Add lines 20, 21 and 23. Maximum $300,000.") [],
         result = FieldLabel ["25"] Nothing []},
      line_60510_fromT88 = FieldLabel ["60510", "26"] (Just "Enter the amount from line 23 of your Form T88.") [],
      line_60530_fromT88 = FieldLabel ["60530", "27"] (Just "Enter the amount from line 22 of your Form T88.") [],
      line_60545_buildings = FieldLabel ["60545", "28"] (Just "British Columbia clean buildings tax credit. Enter the amount from line 6 of your Form T1356.") [],
      line_60546_partnership = FieldLabel ["60546", "29"] (Just "Credit amount from a partnership. Enter the amount from line 14 of your Form T1356 or the credit amount allocated to you by a partnership.") [],
      line27_sum = SubCalculation{
         calculation = FieldLabel ["30"] (Just "Total allowable credit. Line 28 plus line 29.") [],
         result = FieldLabel ["30"] Nothing []},
      line_60550_training = FieldLabel ["60550", "31"] (Just "Training tax credit. Individuals. Complete Form T1014.") [],
      line_60560_training = FieldLabel ["60560", "32"] (Just "Training tax credit. Employers. Complete Form T1014-1.") [],
      line_60570_ships = FieldLabel ["60570", "33"] (Just "Shipbuilding and ship repair industry tax credit. Employers. Complete Form T1014-2.") [],
      line31_sum = SubCalculation{
         calculation = FieldLabel ["34"] (Just "Add lines 31 to 33.") [],
         result = FieldLabel ["34"] Nothing []},
      line32_credits = FieldLabel ["35"] (Just "Add lines 16, 25, 26, 30 and 34") []},
   page3 = Page3{
      line33_copy = FieldLabel ["36"] (Just "Enter the amount from line 35 of the previous page.") [],
      tenancy_months1 = FieldLabel [] (Just "Column C. Number of months of tenancy at this address. Row 1.") [],
      tenancy_months2 = FieldLabel [] (Just "Column C. Number of months of tenancy at this address. Row 2.") [],
      rent_paid1 = FieldLabel [] (Just "Column B. Rent paid at address. Row 1.") [],
      rent_paid2 = FieldLabel [] (Just "Column B. Rent paid at address. Row 2.") [],
      line_60575_sum = FieldLabel ["60575", "37"] (Just "Number of months rent was paid for all rental units. Total of column C from the table above.") [],
      line35_ceiling = FieldLabel ["38"] (Just "Renter's tax credit maximum amount.") [],
      line36_income_copy = FieldLabel ["39"] (Just "Enter your adjusted family net income from line 6 of page 1.") [],
      line37_threshold = FieldLabel ["40"] (Just "Income threshold.") [],
      line38_difference = FieldLabel ["41"] (Just "Line 39 minus line 40. If negative, enter 0.") [],
      line39_rate = FieldLabel ["42"] (Just "Applicable rate.") [],
      line40_fraction = SubCalculation{
         calculation = FieldLabel ["43"] (Just "Line 41 multiplied by the percentage from line 42.") [],
         result = FieldLabel ["43"] Nothing []},
      line_60576_difference = SubCalculation{
         calculation = FieldLabel ["60576"] (Just "Line 38 minus line 43. If negative, enter 0.") [],
         result = FieldLabel ["44"] (Just "Amount from Line 60576.") []},
      line42_credits = FieldLabel ["45"] (Just "British Columbia credits. Line 36 plus line 44. Enter this amount on line 47900 of your return.") []}}
