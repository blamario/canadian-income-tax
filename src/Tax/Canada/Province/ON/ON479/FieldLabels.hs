{-# LANGUAGE DisambiguateRecordFields, OverloadedStrings #-}

-- | The labels of the fields of the form ON479, read from the tooltips of the form
-- @data/pdf/479/5006-tc-fill-25e.pdf@ by @generate-field-labels@.  Regenerate the module, don't edit it.
module Tax.Canada.Province.ON.ON479.FieldLabels (on479Labels) where

import Tax.FDF (FieldLabel (FieldLabel))
import Tax.Canada.Shared (SubCalculation (..))
import Tax.Canada.Province.ON.ON479.Types

on479Labels :: ON479 FieldLabel
on479Labels = ON479{
   page1 = Page1{
      line_61268_fertility = FieldLabel ["61268"] (Just "Eligible medical expenses for fertility treatment.") [],
      line_61268_fraction = FieldLabel ["1"] (Just "Line 61268 multiplied by 25%. Maximum $5,000.") [],
      line_63050_childcare = FieldLabel ["63050", "2"] (Just "Complete Schedule ON479\8211A to calculate this amount.") [],
      line4_homecare_copy = FieldLabel ["3"] (Just "Medical expenses from line 58769 of your Form ON428.") [],
      line5_allowable = FieldLabel ["4"] (Just "Allowable percentage.") [],
      line6_fraction = FieldLabel ["5"] (Just "Line 3 multiplied by the percentage from line 4. Maximum $1,500.") [],
      line7_netIncome_copy = FieldLabel ["6"] (Just "Your net income from line 23600 of your return.") [],
      line8_spouse_copy = FieldLabel ["7"] (Just "Your spouse's or common-law partner's net income from line 23600 of their return, if applicable.") [],
      line9_sum = FieldLabel ["8"] (Just "Family net income. Line 6 plus line 7.") [],
      line10_base = FieldLabel ["9"] (Just "Base amount.") [],
      line11_difference = FieldLabel ["10"] (Just "Line 8 minus line 9. If negative, enter 0.") [],
      line12_rate = FieldLabel ["11"] (Just "Applicable rate.") [],
      line13_fraction = SubCalculation{
         calculation = FieldLabel ["12"] (Just "Line 10 multiplied by the percentage from line 11.") [],
         result = FieldLabel ["12"] Nothing []},
      line_63095_difference = SubCalculation{
         calculation = FieldLabel ["63095"] (Just "Line 5 minus line 12. If negative, enter 0.") [],
         result = FieldLabel ["13"] (Just "Amount from line 63095.") []},
      line_63100_transit = FieldLabel ["63100"] (Just "Amount paid in the year for eligible seniors' use of Ontario public transit services. Maximum $3,000.") [],
      line_63100_fraction = FieldLabel ["14"] (Just "Amount from line 63100 multiplied by 15%.") [],
      line_63110_contributions = FieldLabel ["63110", "15"] (Just "Ontario political contributions made in 2025.") [],
      line_63110_credit = FieldLabel ["16"] (Just "Enter $1,666. 82 if your total contributions are $3,793 or more. If not, use Worksheet ON479. Maximum $1,666. 82.") [],
      line_63220_fromT1221 = FieldLabel ["63220"] (Just "Enter your total expenses from your Form T1221.") [],
      line_63220_fraction = FieldLabel ["17"] (Just "Amount from line 63220 multiplied by 5%.") [],
      line18_sum = FieldLabel ["18"] (Just "Add lines 1, 2, 13, 14, 16, and 17.") []},
   page2 = Page2{
      line19_copy = FieldLabel ["19"] (Just "Amount from line 18 of the previous page.") [],
      line_63260_placements = FieldLabel ["63260"] (Just "Number of eligible work placements your business or partnership is claiming under the Ontario co-operative education tax credit program.") [],
      line_63270_business = FieldLabel ["63270"] (Just "If yes, enter your nine digit business number.") [],
      line_63300_total = FieldLabel ["63300", "20"] (Just "Enter the total amount claimed for all qualifying work placements. Maximum $3,000 per student.") [],
      line23_credits = FieldLabel ["21"] (Just "Ontario credits. Line 19 plus line 20. Enter this amount on line 47900 of your return.") []}}
