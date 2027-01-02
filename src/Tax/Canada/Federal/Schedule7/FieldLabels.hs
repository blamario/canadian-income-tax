{-# LANGUAGE DisambiguateRecordFields, OverloadedStrings #-}

-- | The labels of the fields of the federal Schedule 7, read from the tooltips of the form
-- @data/pdf/5000-s7-fill-25e.pdf@ by @generate-field-labels@.  Regenerate the module, don't edit it.
module Tax.Canada.Federal.Schedule7.FieldLabels (schedule7Labels) where

import Tax.FDF (FieldLabel (FieldLabel))
import Tax.Canada.Federal.Schedule7
import Tax.Canada.Shared (SubCalculation (..))

schedule7Labels :: Schedule7 FieldLabel
schedule7Labels = Schedule7{
   page2 = Page2{
      line1_pastUnused = FieldLabel ["1"] (Just "Enter your unused registered retirement savings plan contributions previously reported and available to deduct for 2025 as shown on your latest notice of assessment or reassessment, or Form T1028 for 2025. Unused registered retirement savings plan contributions also include your unused pooled registered pension plan and specified pension plan contributions.") [],
      line2_pastYearContributions = FieldLabel ["2"] (Just "Enter contributions made to your registered retirement savings plan, specified pension plan or pooled registered pension plan, or to your spouse's or common-law partner's registered retirement savings plan or specified pension plan from March 4, 2025, to December 31, 2025. Attach all receipts.") [],
      line3_thisYearContributions = FieldLabel ["3"] (Just "Enter contributions made to your registered retirement savings plan, specified pension plan or pooled registered pension plan, or to your spouse's or common-law partner's registered retirement savings plan or specified pension plan from January 1, 2026, to March 2, 2026. Attach all receipts.") [],
      line_24500_contributions_sum = SubCalculation{
         calculation = FieldLabel ["24500"] (Just "Line 2 plus line 3.") [],
         result = FieldLabel ["4"] (Just "Amount from line 24500.") []},
      line5_sum = FieldLabel ["5"] (Just "Total contributions. Line 1 plus line 4. Enter this amount on line 6 of the next page.") []},
   page3 = Page3{
      partB = PartB{
         line6_contributions_copy = FieldLabel ["6"] (Just "Total contributions from line 5 of the previous page.") [],
         line_24600_hbp = FieldLabel ["24600", "7"] (Just "Contribution designated as a repayment under the Home Buyers' Plan included at line 24500 of Part A.") [],
         line_24620_llp = FieldLabel ["24620", "8"] (Just "Contribution designated as a repayment under the Lifelong Learning Plan included at line 24500 of Part A.") [],
         line9_repayments_sum = SubCalculation{
            calculation = FieldLabel ["9"] (Just "Total repayments under the Home Buyers' Plan and Lifelong Learning Plan. Line 7 plus line 8.") [],
            result = FieldLabel ["9"] Nothing []},
         line10_difference = FieldLabel ["10"] (Just "Contributions available to deduct. Line 6 minus line 9.") []},
      partC = PartC{
         line11_deductionLimit = FieldLabel ["11"] (Just "Enter your registered retirement savings plan deduction limit for 2025 as shown on your latest notice of assessment or reassessment, or Form T1028 for 2025.") [],
         line12_prpp_copy = FieldLabel ["12"] (Just "Enter your 2025 employer pooled registered pension plan contributions from line 20810 of your return.") [],
         line13_difference = FieldLabel ["13"] (Just "Line 11 minus line 12.") [],
         line14_copy = FieldLabel ["14"] (Just "Contributions available to deduct from line 10 above.") [],
         line_24640_transfers = FieldLabel ["24640"] (Just "Transfers.") [],
         line15_cont = FieldLabel ["15"] (Just "Amount from line 24640.") [],
         line16_difference = FieldLabel ["16"] (Just "Line 14 minus line 15.") [],
         line17_lesser = FieldLabel ["17"] (Just "Enter whichever is less: amount from line 13 or line 16.") [],
         line18_deducting = FieldLabel ["18"] (Just "Enter your registered retirement savings plan, pooled registered pension plan, or specified pension plan contributions you are deducting for 2025. Cannot be more than the amount on line 17.") [],
         line19_sum = FieldLabel ["19"] (Just "Line 15 plus line 18.") [],
         line20_deduction = FieldLabel ["20"] (Just "Registered retirement savings plan deduction. Enter whichever is less: amount from line 10 or line 19. Enter this amount on line 20800 of your return.") []}},
   page4 = Page4{
      partD = PartD{
         line21_copy = FieldLabel ["21"] (Just "Enter your contributions available to deduct from line 10 of the previous page.") [],
         line22_copy = FieldLabel ["22"] (Just "Enter your registered retirement savings plan deduction from line 20 of the previous page.") [],
         line23_difference = FieldLabel ["23"] (Just "Your unused contributions available to carry forward to a future year. Line 21 minus line 22.") []},
      partE = PartE{
         line_24700_hbp = FieldLabel ["24700", "24"] (Just "Home Buyers' Plan. Amount from box 27 from all of your 2025 T4RSP slips.") [],
         line_25900_hbpSame = FieldLabel ["25900", "25"] (Just "Tick this box if the address on page 1 of your return is the same as the address of the home you purchased under the Home Buyers' Plan.") [],
         line_26300_llp = FieldLabel ["26300", "26"] (Just "Lifelong Learning Plan. Amount from box 25 of all of your 2025 T4RSP slips.") [],
         line_26400_llpSpouse = FieldLabel ["26400", "27"] (Just "Tick this box to designate your spouse or common-law partner as the student you withdrew the funds for under the Lifelong Learning Plan. You can only make this designation on the return for the year you make your first withdrawal under the Lifelong Learning Plan. If you do not tick this box, you will be considered the student for Lifelong Learning Plan purposes.") []},
      line_26700_athleteTrust = FieldLabel ["26700", "28"] (Just "Enter the amount of income that was contributed to an amateur athlete trust in 2025.") []}}
