{-# LANGUAGE DisambiguateRecordFields, OverloadedStrings #-}

-- | The labels of the fields of the federal Schedule 11, read from the tooltips of the form
-- @data/pdf/5000-s11-fill-25e.pdf@ by @generate-field-labels@.  Regenerate the module, don't edit it.
module Tax.Canada.Federal.Schedule11.FieldLabels (schedule11Labels) where

import Tax.FDF (FieldLabel (FieldLabel))
import Tax.Canada.Federal.Schedule11
import Tax.Canada.Shared (SubCalculation (..))

schedule11Labels :: Schedule11 FieldLabel
schedule11Labels = Schedule11{
   page1 = Page1{
      line_32000_tuition = FieldLabel ["32000", "1"] (Just "Eligible tuition fees paid to Canadian educational institutions for 2025. Fees for each institution must be more than $100.") [],
      line2_fraction = SubCalculation{
         calculation = FieldLabel [] (Just "Amount from line 1.") [],
         result = FieldLabel ["2"] (Just "Amount from line 1 multiplied by 50%.") []},
      line3_limit = FieldLabel ["3"] (Just "Your Canada training credit limit from your latest notice of assessment or reassessment.") [],
      line4_min = FieldLabel ["4"] (Just "Enter whichever is less. Amount from line 2 or line 3.") [],
      line5_trainingClaim = FieldLabel ["5"] (Just "Your Canada training credit. Enter the Canada training credit amount that you are claiming for 2025, cannot be more than the amount on line 4. Enter this amount on line 45350 of your return.") [],
      line6_difference = FieldLabel ["6"] (Just "Canadian tuition amount available for 2025. Line 1 minus line 5.") [],
      line_32001_eligible = FieldLabel ["32001", "7"] (Just "Eligible tuition fees paid to foreign educational institutions for 2025.") [],
      line8_sum = FieldLabel ["8"] (Just "Line 6 plus line 7.") [],
      line9_pastUnused = FieldLabel ["9"] (Just "Unused federal tuition from your 2024 notice of assessment or reassessment.") [],
      line10_sum = FieldLabel ["10"] (Just "Total tuition amount available for 2025. Line 8 plus line 9.") [],
      line11_copy = FieldLabel [] (Just "Amount from line 76 of your return.") [],
      line11_numerator = FieldLabel ["11"] (Just "Enter the amount from line 26000 of your return on line 11 if it is $57,375 or less. If it is more than $57,375, enter the result of the following calculation. Amount from line 76 of your return divided by 14. 5%.") [],
      line12_copy = FieldLabel ["12"] (Just "Enter the amount from line 101 of your return.") [],
      line13_difference = FieldLabel ["13"] (Just "Line 11 minus line 12. If negative, enter 0.") [],
      line14_minUnused = SubCalculation{
         calculation = FieldLabel ["14"] (Just "Unused tuition amount that you are claiming for 2025. Enter whichever is less. Amount from line 9 or line 13.") [],
         result = FieldLabel ["14"] Nothing []},
      line15_difference = FieldLabel ["15"] (Just "Line 13 minus line 14.") [],
      line16_min = FieldLabel ["16"] (Just "2025 tuition amount. Enter whichever is less. Amount from line 8 or line 15.") [],
      line17_sum = FieldLabel ["17"] (Just "Your federal tuition amount. Line 14 plus line 16. Enter this amount on line 32300 of your return.") []},
   page2 = Page2{
      line_32005_diability = FieldLabel ["32005"] (Just "Tick this box if you were eligible for the disability tax credit in 2025, or had a mental or physical impairment in 2025 and a medical practitioner has certified that you cannot reasonably be expected to be enrolled as a full-time student because of the effects of your impairment.") [],
      line_32010_partTimeMonths = FieldLabel ["32010"] (Just "Number of months you were enrolled as a part-time student. Box 24 of your Form T2202 and column B of your forms TL11A and TL11C. Maximum 12.") [],
      line_32020_fullTimeMonths = FieldLabel ["32020"] (Just "Number of months you were enrolled as a full-time student. Box 25 of your Form T2202 and column C of your forms TL11A and TL11C. Maximum 12.") [],
      line18_copy = FieldLabel ["18"] (Just "Amount from line 10 of the previous page.") [],
      line19_copy = FieldLabel ["19"] (Just "Amount from line 17 of the previous page.") [],
      line20_difference = FieldLabel ["20"] (Just "Total unused federal tuition amount. Line 18 minus line 19.") [],
      line21_copy = FieldLabel ["21"] (Just "Amount from line 8 of the previous page. Maximum $5,000.") [],
      line22_copy = FieldLabel ["22"] (Just "Amount from line 16 of the previous page.") [],
      line23_difference = FieldLabel ["23"] (Just "Unused federal tuition amount available to transfer. Line 21 minus line 22. If negative, enter 0.") [],
      line24_transferred = FieldLabel ["32700", "24"] (Just "Federal tuition amount transferred. Enter the amount you are transferring to a designated individual as shown on your tuition and enrolment certificate. Cannot be more than the amount at line 23.") [],
      line25_difference = FieldLabel ["25"] (Just "Unused federal tuition amount available to carry forward to a future year. Line 20 minus line 24.") []}}
