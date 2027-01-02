{-# LANGUAGE DisambiguateRecordFields, OverloadedStrings #-}

-- | The labels of the fields of the federal Schedule 9, read from the tooltips of the form
-- @data/pdf/5000-s9-fill-25e.pdf@ by @generate-field-labels@.  Regenerate the module, don't edit it.
module Tax.Canada.Federal.Schedule9.FieldLabels (schedule9Labels) where

import Tax.FDF (FieldLabel (FieldLabel))
import Tax.Canada.Federal.Schedule9

schedule9Labels :: Schedule9 FieldLabel
schedule9Labels = Schedule9{
   page1 = Page1{
      line1_charities = FieldLabel ["1"] (Just "Donations made to registered charities, registered Canadian amateur athletic associations, registered journalism organizations and registered housing corporations resident in Canada set up only to provide low-cost housing for the aged.") [],
      line_32900_government = FieldLabel ["32900", "2"] (Just "Donations made to the Government of Canada or a province or territory, registered municipalities in Canada, or registered municipal or public bodies performing functions of government in Canada.") [],
      line_33300_universities = FieldLabel ["33300", "3"] (Just "Donations made to registered universities outside Canada.") [],
      line_33400_UN = FieldLabel ["33400", "4"] (Just "Donations made to the United Nations and its agencies, and registered foreign charities that have received a gift from the Government of Canada.") [],
      line5_sum = FieldLabel ["5"] (Just "Total eligible amount of charitable donations. Add lines 1 to 4.") [],
      line6_copy = FieldLabel ["A"] (Just "Enter your net income from line 23600 of your return.") [],
      line6_fraction = FieldLabel ["6"] (Just "Amount A multiplied by 75%.") [],
      line_33700_depreciable = FieldLabel ["33700", "B"] (Just "Gifts of capital property that are depreciable property. Complete the chart on page 2.") [],
      line_33900_capital = FieldLabel ["33900", "C"] (Just "Gifts of capital property. Complete the chart on page 2.") [],
      line7_sum = FieldLabel ["D"] (Just "Amount B plus amount C.") [],
      line7_fraction = FieldLabel ["7"] (Just "Amount D multiplied by 25%.") [],
      line8_sum = FieldLabel ["8"] (Just "Line 6 plus line 7.") [],
      line9_limit = FieldLabel ["9"] (Just "Total charitable donations limit. Enter whichever is less: amount A or line 8.") [],
      line_34000_allowable = FieldLabel ["34000", "10"] (Just "Enter whichever is less: amount from line 5 or line 9.") [],
      line_34200_ecocultural = FieldLabel ["34200", "11"] (Just "Eligible amount of ecological gifts and cultural gifts. See Guide P113.") [],
      line12_sum = FieldLabel ["12"] (Just "Line 10 plus line 11.") [],
      line13_min = FieldLabel ["13"] (Just "Enter whichever is less: amount from line 12 or $200.") [],
      line14_difference = FieldLabel ["14"] (Just "Line 12 minus line 13.") [],
      line_34210_ecological = FieldLabel ["34210", "15"] (Just "Total ecological gifts made after February 10, 2014, and before 2016 included in the amount on line 11.") [],
      line16_difference = FieldLabel ["16"] (Just "Line 14 minus line 15. If negative, enter 0.") [],
      line17_copy = FieldLabel ["17"] (Just "Enter your taxable income from line 26000 of your return.") [],
      line18_threshold = FieldLabel ["18"] (Just "Income threshold.") [],
      line19_difference = FieldLabel ["19"] (Just "Line 17 minus line 18. If negative, enter 0.") []},
   page2 = Page2{
      lineE_copy = FieldLabel ["E"] (Just "Amount from line 14 of the previous page.") [],
      line20_min = FieldLabel ["F"] (Just "Enter whichever is less: amount from line 16 or line 19.") [],
      line20_fraction = FieldLabel ["20"] (Just "Amount F multiplied by 33%.") [],
      line21_difference = FieldLabel ["G"] (Just "Amount E minus amount F.") [],
      line21_fraction = FieldLabel ["21"] (Just "Amount G multiplied by 29%.") [],
      line22_copy = FieldLabel ["H"] (Just "Amount from line 13 of the previous page.") [],
      line22_fraction = FieldLabel ["22"] (Just "Amount H multiplied by 14. 5%.") [],
      line23_sum = FieldLabel ["23"] (Just "Allowable donations for 2025. Add lines 20 to 22. Enter this amount on line 34900 of your return.") [],
      propertyClass = FieldLabel [] (Just "Class of property.") [],
      line1_depreciation = FieldLabel ["1"] (Just "Amount of recaptured depreciation included on your 2025 return.") [],
      line2_dispositionProceeds = FieldLabel ["2"] (Just "Net proceeds of disposition of property donated in 2025 for this class.") [],
      line3_capitalCost = FieldLabel ["3"] (Just "Capital cost of property donated in 2025 for this class.") [],
      line4_least = FieldLabel ["4"] (Just "Enter whichever is less: amount from line 2 or line 3.") [],
      line5_least = FieldLabel ["5"] (Just "Enter whichever is less: amount from line 1 or line 4. Enter this amount on line 33700 of the previous page.") [],
      line1_capitalGains = FieldLabel ["1"] (Just "Amount of current-year taxable capital gains from capital property donated in 2025.") [],
      line2_capitalGainsDeduction = FieldLabel ["2"] (Just "Amount of current-year capital gains deduction from capital property donated in 2025.") [],
      line3_difference = FieldLabel ["3"] (Just "Line 1 minus Line 2. Line 1 minus Line 2. Enter this amount on line 33900 on the previous page.") []}}
