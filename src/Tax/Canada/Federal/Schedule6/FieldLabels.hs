{-# LANGUAGE DisambiguateRecordFields, OverloadedStrings #-}

-- | The labels of the fields of the federal Schedule 6, read from the tooltips of the form
-- @data/pdf/5000-s6-fill-25e.pdf@ by @generate-field-labels@.  Regenerate the module, don't edit it.
module Tax.Canada.Federal.Schedule6.FieldLabels (schedule6Labels) where

import Tax.FDF (FieldLabel (FieldLabel))
import Tax.Canada.Federal.Schedule6
import Tax.Canada.Shared (SubCalculation (..))

schedule6Labels :: Schedule6 FieldLabel
schedule6Labels = Schedule6{
   page2 = Page2{
      questions = Questions{
         line_38100 = FieldLabel ["38100"] (Just "Do you have an eligible dependant?") ["Yes", "No"],
         line_38101 = FieldLabel ["38101"] (Just "Do you have an eligible spouse?") ["Yes", "No"],
         line_38102 = FieldLabel ["38102"] (Just "Are you claiming the basic Canada workers benefit?") ["Yes. If yes, complete parts A and B, then, if applicable, complete Step 2", "No"],
         line_38103 = FieldLabel ["38103"] (Just "Are you eligible for the disability tax credit?") ["Yes. If yes, complete parts A and B, then, if applicable, complete Step 3", "No"],
         line_38104 = FieldLabel ["38104"] (Just "Is your eligible spouse eligible for the disability tax credit for themselves?") ["Yes. If yes, your eligible spouse must complete Steps 1 and 3 on a separate Schedule 6", "No"],
         line_38105 = FieldLabel ["38105"] (Just "Are you choosing to include tax-exempt income to calculate the Canada workers benefit?") ["Yes", "No"]},
      partA_self = PartAColumn{
         line1_employmentIncome_copy = FieldLabel ["1"] (Just "Column 1. You. Employment income and other employment income from line 10100 and line 10400 of the return.") [],
         line_38106_grants_copy = FieldLabel ["38106", "2"] (Just "Column 1. You. Taxable scholarships, fellowships, bursaries, and artists' project grants from line 13010 of the return.") [],
         line3_selfEmploymentIncome_sum = FieldLabel ["3"] (Just "Column 1. You. Total self-employment income from lines 13500, 13700, 13900, 14100, and 14300 of the return, excluding losses.") [],
         line_38107_exemptIncome = FieldLabel ["38107", "4"] (Just "Column 1. You. Tax-exempt working income earned on a reserve, from line 10000 of Form T90, Income Exempt from Tax under the Indian Act and the tax-exempt portion of any allowance received as an emergency volunteer from line 10105 of the return.") [],
         line_38108_sum = FieldLabel ["38108", "5"] (Just "Column 1. You. Working income. Add lines 1 to 4. Enter the result, even if it is 0.") []},
      partA_spouse = PartAColumn{
         line1_employmentIncome_copy = FieldLabel ["1"] (Just "Column 2. Your eligible spouse. Employment income and other employment income from line 10100 and line 10400 of the return.") [],
         line_38106_grants_copy = FieldLabel ["38106", "2"] (Just "Column 2. Your eligible spouse. Taxable scholarships, fellowships, bursaries, and artists' project grants from line 13010 of the return.") [],
         line3_selfEmploymentIncome_sum = FieldLabel ["3"] (Just "Column 2. Your eligible spouse. Total self-employment income from lines 13500, 13700, 13900, 14100, and 14300 of the return, excluding losses.") [],
         line_38107_exemptIncome = FieldLabel ["38107", "4"] (Just "Column 2. Your eligible spouse. Tax-exempt working income earned on a reserve, from line 10000 of Form T90, Income Exempt from Tax under the Indian Act, and the tax-exempt portion of any allowance received as an emergency volunteer from line 10105 of the return.") [],
         line_38108_sum = FieldLabel ["38108", "5"] (Just "Column 2. Your eligible spouse. Working income. Add lines 1 to 4. Enter the result, even if it is 0.") []},
      line6_sum = FieldLabel ["6"] (Just "Family working income. Add the amounts from line 5 in columns 1 and 2. Enter this amount on line 16.") []},
   page3 = Page3{
      partB_self = PartBColumn{
         line7_netIncome_copy = FieldLabel ["7"] (Just "Column 1. You. Net income from line 23600 of the return or the amount you would have entered if the instructions on line 23600 said if negative, show in brackets.") [],
         line_38109_exempt = FieldLabel ["38109", "8"] (Just "Column 1. You. Total of net exempt income earned on a reserve, line 10026 of Form T90, and the tax-exempt portion of any allowance received as an emergency volunteer, line 10105 of the return.") [],
         line9_uccbRdspRepayments = FieldLabel ["9"] (Just "Column 1. You. Total of universal child care benefit repayment, line 21300 of the return, and registered disability savings plan income repayment, included on line 23200 of the return.") [],
         line10_sum = FieldLabel ["10"] (Just "Column 1. You. Add lines 7 to 9.") [],
         line11_uccbRdspIncome = FieldLabel ["11"] (Just "Column 1. You. Total of universal child care benefit, line 11700 of the return, and registered disability savings plan income, line 12500 of the return.") [],
         line_38110_difference = FieldLabel ["38110", "12"] (Just "Column 1. You. Line 10 minus line 11. If negative, enter 0.") []},
      partB_spouse = PartBColumn{
         line7_netIncome_copy = FieldLabel ["7"] (Just "Column 2. Your eligible spouse. Net income from line 23600 of the return or the amount you would have entered if the instructions on line 23600 said if negative, show in brackets.") [],
         line_38109_exempt = FieldLabel ["38109", "8"] (Just "Column 2. Your eligible spouse. Total of net exempt income earned on a reserve, line 10026 of Form T90, and the tax-exempt portion of any allowance received as an emergency volunteer, line 10105 of the return.") [],
         line9_uccbRdspRepayments = FieldLabel ["9"] (Just "Column 2. Your eligible spouse. Total of universal child care benefit repayment, line 21300 of the return, and registered disability savings plan income repayment, included on line 23200 of the return.") [],
         line10_sum = FieldLabel ["10"] (Just "Column 2. Your eligible spouse. Add lines 7 to 9.") [],
         line11_uccbRdspIncome = FieldLabel ["11"] (Just "Column 2. Your eligible spouse. Total of universal child care benefit, line 11700 of the return, and registered disability savings plan income, line 12500 of the return.") [],
         line_38110_difference = FieldLabel ["38110", "12"] (Just "Column 2. Your eligible spouse. Line 10 minus line 11. If negative, enter 0.") []},
      line13_sum = FieldLabel ["13"] (Just "Add the amounts from line 12 in columns 1 and 2. If you had an eligible spouse, continue at line 14. If not, continue at line 15.") [],
      line14_least = FieldLabel ["14"] (Just "Secondary earner exemption. If your working income, line 5, is less than your eligible spouse's working income, enter whichever is less from column 1. Amount from line 5 or line 12. If your working income, line 5, is equal to or more than your eligible spouse's working income, enter whichever is less from column 2. Amount from line 5 or line 12. Maximum $16,386.") [],
      line15_difference = FieldLabel ["15"] (Just "Adjusted family net income. Line 13 minus line 14. Enter this amount on line 23 and line 35.") []},
   page4 = Page4{
      step2 = Step2{
         line16_copy = FieldLabel ["16"] (Just "Family working income from line 6.") [],
         line17_threshold = FieldLabel ["17"] (Just "Base amount.") [],
         line18_difference = FieldLabel ["18"] (Just "Line 16 minus line 17. If negative, enter 0.") [],
         line19_rate = FieldLabel ["19"] (Just "Rate.") [],
         line20_fraction = FieldLabel ["20"] (Just "Line 18 multiplied by the percentage from line 19.") [],
         line21_ceiling = FieldLabel ["21"] (Just "Maximum benefit. If you had an eligible spouse or an eligible dependant, enter $2,813. If not, enter $1,633.") [],
         line22_least = FieldLabel ["22"] (Just "Enter whichever is less. Amount from line 20 or line 21.") [],
         line23_copy = FieldLabel ["23"] (Just "Adjusted family net income from line 15.") [],
         line24_threshold = FieldLabel ["24"] (Just "Base amount. If you had an eligible spouse or an eligible dependant, enter $30,639. If not, enter $26,855.") [],
         line25_difference = FieldLabel ["25"] (Just "Line 23 minus line 24. If negative, enter 0.") [],
         line26_rate = FieldLabel ["26"] (Just "Rate.") [],
         line27_fraction = SubCalculation{
            calculation = FieldLabel ["27"] (Just "Line 25 multiplied by the percentage from line 26.") [],
            result = FieldLabel ["27"] Nothing []},
         line28_difference = FieldLabel ["28"] (Just "Line 22 minus line 27. If negative, enter 0. If you are not completing Step 3, enter this amount on line 45300 of your return.") []},
      step3 = Step3{
         line29_copy = FieldLabel ["29"] (Just "Amount from line 5 in column 1.") [],
         line30_threshold = FieldLabel ["30"] (Just "Base amount.") [],
         line31_difference = FieldLabel ["31"] (Just "Line 29 minus line 30. If negative, enter 0.") [],
         line32_rate = FieldLabel ["32"] (Just "Rate.") [],
         line33_fraction = FieldLabel ["33"] (Just "Line 31 multiplied by the percentage from line 32.") [],
         line34_capped = FieldLabel ["34"] (Just "Enter whichever is less. Amount from line 33 or $843.") [],
         line35_copy = FieldLabel ["35"] (Just "Adjusted family net income from line 15.") [],
         line36_threshold = FieldLabel ["36"] (Just "Base amount. If you had an eligible spouse or an eligible dependant, enter $49,389. If not, enter $37,740.") [],
         line37_difference = FieldLabel ["37"] (Just "Line 35 minus line 36. If negative, enter 0.") [],
         line38_rate = FieldLabel ["38"] (Just "Rate. If you had an eligible spouse who is also eligible for the disability tax credit, enter 7. 5 %. If not, enter 15 %.") [],
         line39_fraction = SubCalculation{
            calculation = FieldLabel ["39"] (Just "Line 37 multiplied by the percentage from line 38.") [],
            result = FieldLabel ["39"] Nothing []},
         line40_difference = FieldLabel ["40"] (Just "Line 34 minus line 39. If negative, enter 0.") [],
         line41_copy = FieldLabel ["41"] (Just "If you completed Step 2, enter the amount from line 28. If not, enter 0.") [],
         line42_sum = FieldLabel ["42"] (Just "Line 40 plus line 41. Enter this amount on line 45300 of your return.") []}},
   page5 = Page5{
      line43_greatest = FieldLabel ["43"] (Just "Enter whichever is more. Amount from line 28 or line 42. If you are not claiming the basic Canada workers benefit or the Canada workers benefit disability supplement, enter 0.") [],
      line_38120_acwb_self = FieldLabel ["38120", "44"] (Just "Total basic advanced Canada workers benefit paid to you. Box 10 of your RC210 slip.") [],
      line_38121_acwb_spouse = FieldLabel ["38121", "45"] (Just "Total basic advanced Canada workers benefit paid to your spouse or common-law partner. Box 10 of their RC210 slip.") [],
      line46_sum = FieldLabel ["46"] (Just "Line 44 plus line 45.") [],
      line_38122_acwb_disability = FieldLabel ["38122", "47"] (Just "Total advanced Canada workers benefit disability supplement paid to you. Box 11 of your RC210 slip.") [],
      line48_sum = FieldLabel ["48"] (Just "Line 46 plus line 47.") [],
      line49_least = FieldLabel ["49"] (Just "Advanced Canada workers benefit. Enter whichever is less. Amount from line 43 or line 48. Enter this amount on line 41500 of your return.") []}}
