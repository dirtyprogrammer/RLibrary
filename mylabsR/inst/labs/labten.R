data("gapminder", package = "gapminder")
head(gapminder)
## # A tibble: 6 x 6
## country continent year lifeExp pop gdpPercap
## <fct> <fct> <int> <dbl> <int> <dbl>
## 1 Afghanistan Asia 1952 28.8 8425333 779.
## 2 Afghanistan Asia 1957 30.3 9240934 821.
## 3 Afghanistan Asia 1962 32.0 10267083 853.
## 4 Afghanistan Asia 1967 34.0 11537966 836.
## 5 Afghanistan Asia 1972 36.1 13079460 740.
## 6 Afghanistan Asia 1977 38.4 14880372 786.
str(gapminder)
## tibble [1,704 x 6] (S3: tbl_df/tbl/data.frame)
## $ country : Factor w/ 142 levels "Afghanistan",..: 1 1 1 1 1 1 1 1 1 1 ...
## $ continent: Factor w/ 5 levels "Africa","Americas",..: 3 3 3 3 3 3 3 3 3 3 ...
## $ year : int [1:1704] 1952 1957 1962 1967 1972 1977 1982 1987 1992 1997 ...
## $ lifeExp : num [1:1704] 28.8 30.3 32 34 36.1 ...
## $ pop : int [1:1704] 8425333 9240934 10267083 11537966 13079460 14880372 12881816 13867957 16317921 22227415 ...
## $ gdpPercap: num [1:1704] 779 821 853 836 740 ...
summary(gapminder)
## country continent year lifeExp
## Afghanistan: 12 Africa :624 Min. :1952 Min. :23.60
## Albania : 12 Americas:300 1st Qu.:1966 1st Qu.:48.20
## Algeria : 12 Asia :396 Median :1980 Median :60.71
## Angola : 12 Europe :360 Mean :1980 Mean :59.47
## Argentina : 12 Oceania : 24 3rd Qu.:1993 3rd Qu.:70.85
## Australia : 12 Max. :2007 Max. :82.60
## (Other) :1632
## pop gdpPercap
## Min. :6.001e+04 Min. : 241.2
1

## 1st Qu.:2.794e+06 1st Qu.: 1202.1
## Median :7.024e+06 Median : 3531.8
## Mean :2.960e+07 Mean : 7215.3
## 3rd Qu.:1.959e+07 3rd Qu.: 9325.5
## Max. :1.319e+09 Max. :113523.1
##

2. Scatter Plot Using Plotly

scatter_plot <- plotly::plot_ly(
  data = gapminder,
  x = ~gdpPercap,
  y = ~lifeExp,
  color = ~continent,
  size = ~pop,
  sizes = c(5, 40),
  type = "scatter",
  mode = "markers",
  text = ~paste(
    "Country:", country,
    "<br>Continent:", continent,
    "<br>GDP per Capita:", round(gdpPercap, 2),
    "<br>Life Expectancy:", lifeExp
  ),
  hoverinfo = "text"
)
scatter_plot <- plotly::layout(
  scatter_plot,
  title = list(text = "GDP vs Life Expectancy by Continent"),
  xaxis = list(title = "GDP per Capita"),
  yaxis = list(title = "Life Expectancy")
)
scatter_plot

2

0 50k 100k
20
30
40
50
60
70
80

Africa
Americas
Asia
Europe
Oceania
GDP vs Life Expectancy by Continent

GDP per Capita

Life Expectancy

3

3. Bar Chart Using Plotly

gapminder_2007 <- gapminder %>%
  filter(year == 2007)
bar_chart <- plotly::plot_ly(
  data = gapminder_2007,
  x = ~country,
  y = ~lifeExp,
  type = "bar",
  marker = list(color = "steelblue"),
  text = ~paste(
    "Country:", country,
    "<br>Life Expectancy:", lifeExp
  ),
  hoverinfo = "text"
)
bar_chart <- plotly::layout(
  bar_chart,
  title = list(text = "Life Expectancy by Country in 2007"),
  xaxis = list(title = "Country", tickangle = -90),
  yaxis = list(title = "Life Expectancy")
)
bar_chart

4

Country: Afghanistan
Life Expectancy: 43.828
Country: Albania
Life Expectancy: 76.423
Country: Algeria
Life Expectancy: 72.301
Country: Angola
Life Expectancy: 42.731
Country: Argentina
Life Expectancy: 75.32
Country: Australia
Life Expectancy: 81.235
Country: Austria
Life Expectancy: 79.829
Country: Bahrain
Life Expectancy: 75.635
Country: Bangladesh
Life Expectancy: 64.062
Country: Belgium
Life Expectancy: 79.441
Country: Benin
Life Expectancy: 56.728
Country: Bolivia
Life Expectancy: 65.554
Country: Bosnia and Herzegovina
Life Expectancy: 74.852
Country: Botswana
Life Expectancy: 50.728
Country: Brazil
Life Expectancy: 72.39
Country: Bulgaria
Life Expectancy: 73.005
Country: Burkina Faso
Life Expectancy: 52.295
Country: Burundi
Life Expectancy: 49.58
Country: Cambodia
Life Expectancy: 59.723
Country: Cameroon
Life Expectancy: 50.43
Country: Canada
Life Expectancy: 80.653
Country: Central African Republic
Life Expectancy: 44.741
Country: Chad
Life Expectancy: 50.651
Country: Chile
Life Expectancy: 78.553
Country: China
Life Expectancy: 72.961
Country: Colombia
Life Expectancy: 72.889
Country: Comoros
Life Expectancy: 65.152
Country: Congo, Dem. Rep.
Life Expectancy: 46.462
Country: Congo, Rep.
Life Expectancy: 55.322
Country: Costa Rica
Life Expectancy: 78.782
Country: Cote d'Ivoire
Life Expectancy: 48.328
Country: Croatia
Life Expectancy: 75.748
Country: Cuba
Life Expectancy: 78.273
Country: Czech Republic
Life Expectancy: 76.486
Country: Denmark
Life Expectancy: 78.332
Country: Djibouti
Life Expectancy: 54.791
Country: Dominican Republic
Life Expectancy: 72.235
Country: Ecuador
Life Expectancy: 74.994
Country: Egypt
Life Expectancy: 71.338
Country: El Salvador
Life Expectancy: 71.878
Country: Equatorial Guinea
Life Expectancy: 51.579
Country: Eritrea
Life Expectancy: 58.04
Country: Ethiopia
Life Expectancy: 52.947
Country: Finland
Life Expectancy: 79.313
Country: France
Life Expectancy: 80.657
Country: Gabon
Life Expectancy: 56.735
Country: Gambia
Life Expectancy: 59.448
Country: Germany
Life Expectancy: 79.406
Country: Ghana
Life Expectancy: 60.022
Country: Greece
Life Expectancy: 79.483
Country: Guatemala
Life Expectancy: 70.259
Country: Guinea
Life Expectancy: 56.007
Country: Guinea-Bissau
Life Expectancy: 46.388
Country: Haiti
Life Expectancy: 60.916
Country: Honduras
Life Expectancy: 70.198
Country: Hong Kong, China
Life Expectancy: 82.208
Country: Hungary
Life Expectancy: 73.338
Country: Iceland
Life Expectancy: 81.757
Country: India
Life Expectancy: 64.698
Country: Indonesia
Life Expectancy: 70.65
Country: Iran
Life Expectancy: 70.964
Country: Iraq
Life Expectancy: 59.545
Country: Ireland
Life Expectancy: 78.885
Country: Israel
Life Expectancy: 80.745
Country: Italy
Life Expectancy: 80.546
Country: Jamaica
Life Expectancy: 72.567
Country: Japan
Life Expectancy: 82.603
Country: Jordan
Life Expectancy: 72.535
Country: Kenya
Life Expectancy: 54.11
Country: Korea, Dem. Rep.
Life Expectancy: 67.297
Country: Korea, Rep.
Life Expectancy: 78.623
Country: Kuwait
Life Expectancy: 77.588
Country: Lebanon
Life Expectancy: 71.993
Country: Lesotho
Life Expectancy: 42.592
Country: Liberia
Life Expectancy: 45.678
Country: Libya
Life Expectancy: 73.952
Country: Madagascar
Life Expectancy: 59.443
Country: Malawi
Life Expectancy: 48.303
Country: Malaysia
Life Expectancy: 74.241
Country: Mali
Life Expectancy: 54.467
Country: Mauritania
Life Expectancy: 64.164
Country: Mauritius
Life Expectancy: 72.801
Country: Mexico
Life Expectancy: 76.195
Country: Mongolia
Life Expectancy: 66.803
Country: Montenegro
Life Expectancy: 74.543
Country: Morocco
Life Expectancy: 71.164
Country: Mozambique
Life Expectancy: 42.082
Country: Myanmar
Life Expectancy: 62.069
Country: Namibia
Life Expectancy: 52.906
Country: Nepal
Life Expectancy: 63.785
Country: Netherlands
Life Expectancy: 79.762
Country: New Zealand
Life Expectancy: 80.204
Country: Nicaragua
Life Expectancy: 72.899
Country: Niger
Life Expectancy: 56.867
Country: Nigeria
Life Expectancy: 46.859
Country: Norway
Life Expectancy: 80.196
Country: Oman
Life Expectancy: 75.64
Country: Pakistan
Life Expectancy: 65.483
Country: Panama
Life Expectancy: 75.537
Country: Paraguay
Life Expectancy: 71.752
Country: Peru
Life Expectancy: 71.421
Country: Philippines
Life Expectancy: 71.688
Country: Poland
Life Expectancy: 75.563
Country: Portugal
Life Expectancy: 78.098
Country: Puerto Rico
Life Expectancy: 78.746
Country: Reunion
Life Expectancy: 76.442
Country: Romania
Life Expectancy: 72.476
Country: Rwanda
Life Expectancy: 46.242
Country: Sao Tome and Principe
Life Expectancy: 65.528
Country: Saudi Arabia
Life Expectancy: 72.777
Country: Senegal
Life Expectancy: 63.062
Country: Serbia
Life Expectancy: 74.002
Country: Sierra Leone
Life Expectancy: 42.568
Country: Singapore
Life Expectancy: 79.972
Country: Slovak Republic
Life Expectancy: 74.663
Country: Slovenia
Life Expectancy: 77.926
Country: Somalia
Life Expectancy: 48.159
Country: South Africa
Life Expectancy: 49.339
Country: Spain
Life Expectancy: 80.941
Country: Sri Lanka
Life Expectancy: 72.396
Country: Sudan
Life Expectancy: 58.556
Country: Swaziland
Life Expectancy: 39.613
Country: Sweden
Life Expectancy: 80.884
Country: Switzerland
Life Expectancy: 81.701
Country: Syria
Life Expectancy: 74.143
Country: Taiwan
Life Expectancy: 78.4
Country: Tanzania
Life Expectancy: 52.517
Country: Thailand
Life Expectancy: 70.616
Country: Togo
Life Expectancy: 58.42
Country: Trinidad and Tobago
Life Expectancy: 69.819
Country: Tunisia
Life Expectancy: 73.923
Country: Turkey
Life Expectancy: 71.777
Country: Uganda
Life Expectancy: 51.542
Country: United Kingdom
Life Expectancy: 79.425
Country: United States
Life Expectancy: 78.242
Country: Uruguay
Life Expectancy: 76.384
Country: Venezuela
Life Expectancy: 73.747
Country: Vietnam
Life Expectancy: 74.249
Country: West Bank and Gaza
Life Expectancy: 73.422
Country: Yemen, Rep.
Life Expectancy: 62.698
Country: Zambia
Life Expectancy: 42.384
Country: Zimbabwe
Life Expectancy: 43.487

Afghanistan
Australia
Benin
Bulgaria
Canada
Colombia
Cote d'Ivoire
Djibouti
Equatorial Guinea
Gabon
Guatemala
Hong Kong, China
Iran
Jamaica
Korea, Rep.
Lib
ya
Mauritania
Morocco
Netherlands
Norway
Peru
Reunion
Senegal
Slo
venia
Sudan
Taiwan
Tunisia
Urugua
y
Zambia

0
20
40
60
80
Life Expectancy by Country in 2007

Country

Life Expectancy

5

4. Line Chart Using Plotly

asia_data <- gapminder %>%
  filter(continent == "Asia")
line_chart <- plotly::plot_ly(
  data = asia_data,
  x = ~year,
  y = ~lifeExp,
  color = ~country,
  type = "scatter",
  mode = "lines",
  text = ~paste(
    "Country:", country,
    "<br>Year:", year,
    "<br>Life Expectancy:", lifeExp
  ),
  hoverinfo = "text"
)
line_chart <- plotly::layout(
  line_chart,
  title = list(text = "Life Expectancy Trend in Asia"),
  xaxis = list(title = "Year"),
  yaxis = list(title = "Life Expectancy")
)
line_chart

6

1960 1980 2000
30
40
50
60
70
80

Afghanistan
Bahrain
Bangladesh
Cambodia
China
Hong Kong, China
India
Indonesia
Iran
Iraq
Israel
Japan
Jordan
K D R
Life Expectancy Trend in Asia

Year

Life Expectancy

7

5. Combine All Plots into One Interactive Dashboard

dashboard <- plotly::subplot(
  scatter_plot,
  bar_chart,
  line_chart,
  nrows = 1,
  margin = 0.05
)
dashboard <- plotly::layout(
  dashboard,
  title = list(
    text = "Gapminder Data Visualization Dashboard"
  ),
  showlegend = TRUE
)
dashboard

8

0
50k
100k
20
40
60
80

Country: Afghanistan Life Expectancy: 43.828 Country: Albania Life Expectancy: 76.423
Country: Algeria
Life Expectancy: 72.301
Country: Angola Life Expectancy: 42.731 Country: Argentina Life Expectancy: 75.32
Country: Australia
Life Expectancy: 81.235
Country: Austria Life Expectancy: 79.829 Country: Bahrain Life Expectancy: 75.635
Country: Bangladesh
Life Expectancy: 64.062
Country: Belgium Life Expectancy: 79.441

Country: Benin
Life Expectancy: 56.728
Country: Bolivia Life Expectancy: 65.554 Country: Bosnia and Herzegovina Life Expectancy: 74.852
Country: Botswana
Life Expectancy: 50.728
Country: Brazil Life Expectancy: 72.39 Country: Bulgaria Life Expectancy: 73.005
Country: Burkina Faso
Life Expectancy: 52.295
Country: Burundi Life Expectancy: 49.58 Country: Cambodia Life Expectancy: 59.723
Country: Cameroon Life Expectancy: 50.43 Country: Canada Life Expectancy: 80.653
Country: Central African Republic
Life Expectancy: 44.741
Country: Chad Life Expectancy: 50.651 Country: Chile Life Expectancy: 78.553
Country: China
Life Expectancy: 72.961
Country: Colombia Life Expectancy: 72.889 Country: Comoros Life Expectancy: 65.152
Country: Congo, Dem. Rep.
Life Expectancy: 46.462
Country: Congo, Rep. Life Expectancy: 55.322
Country: Costa Rica
Life Expectancy: 78.782
Country: Cote d'Ivoire Life Expectancy: 48.328 Country: Croatia Life Expectancy: 75.748
Country: Cuba
Life Expectancy: 78.273
Country: Czech Republic Life Expectancy: 76.486 Country: Denmark Life Expectancy: 78.332

Country: Djibouti
Life Expectancy: 54.791
Country: Dominican Republic Life Expectancy: 72.235 Country: Ecuador Life Expectancy: 74.994
Country: Egypt Life Expectancy: 71.338 Country: El Salvador Life Expectancy: 71.878
Country: Equatorial Guinea
Life Expectancy: 51.579
Country: Eritrea Life Expectancy: 58.04 Country: Ethiopia Life Expectancy: 52.947
Country: Finland
Life Expectancy: 79.313
Country: France Life Expectancy: 80.657 Country: Gabon Life Expectancy: 56.735
Country: Gambia
Life Expectancy: 59.448
Country: Germany Life Expectancy: 79.406 Country: Ghana Life Expectancy: 60.022
Country: Greece Life Expectancy: 79.483 Country: Guatemala Life Expectancy: 70.259
Country: Guinea
Life Expectancy: 56.007
Country: Guinea-Bissau Life Expectancy: 46.388 Country: Haiti Life Expectancy: 60.916
Country: Honduras
Life Expectancy: 70.198
Country: Hong Kong, China Life Expectancy: 82.208 Country: Hungary Life Expectancy: 73.338
Country: Iceland Life Expectancy: 81.757 Country: India Life Expectancy: 64.698
Country: Indonesia
Life Expectancy: 70.65
Country: Iran Life Expectancy: 70.964 Country: Iraq Life Expectancy: 59.545
Country: Ireland
Life Expectancy: 78.885
Country: Israel Life Expectancy: 80.745 Country: Italy Life Expectancy: 80.546
Country: Jamaica
Life Expectancy: 72.567
Country: Japan Life Expectancy: 82.603 Country: Jordan Life Expectancy: 72.535
Country: Kenya Life Expectancy: 54.11 Country: Korea, Dem. Rep. Life Expectancy: 67.297
Country: Korea, Rep.
Life Expectancy: 78.623
Country: Kuwait Life Expectancy: 77.588 Country: Lebanon Life Expectancy: 71.993

Country: Lesotho
Life Expectancy: 42.592
Country: Liberia Life Expectancy: 45.678 Country: Libya Life Expectancy: 73.952
Country: Madagascar Life Expectancy: 59.443 Country: Malawi Life Expectancy: 48.303
Country: Malaysia
Life Expectancy: 74.241
Country: Mali Life Expectancy: 54.467 Country: Mauritania Life Expectancy: 64.164
Country: Mauritius
Life Expectancy: 72.801
Country: Mexico Life Expectancy: 76.195 Country: Mongolia Life Expectancy: 66.803
Country: Montenegro
Life Expectancy: 74.543
Country: Morocco Life Expectancy: 71.164 Country: Mozambique Life Expectancy: 42.082
Country: Myanmar Life Expectancy: 62.069 Country: Namibia Life Expectancy: 52.906
Country: Nepal
Life Expectancy: 63.785
Country: Netherlands Life Expectancy: 79.762 Country: New Zealand Life Expectancy: 80.204
Country: Nicaragua
Life Expectancy: 72.899
Country: Niger Life Expectancy: 56.867 Country: Nigeria Life Expectancy: 46.859
Country: Norway Life Expectancy: 80.196 Country: Oman Life Expectancy: 75.64
Country: Pakistan
Life Expectancy: 65.483
Country: Panama Life Expectancy: 75.537 Country: Paraguay Life Expectancy: 71.752
Country: Peru
Life Expectancy: 71.421
Country: Philippines Life Expectancy: 71.688 Country: Poland Life Expectancy: 75.563
Country: Portugal
Life Expectancy: 78.098
Country: Puerto Rico Life Expectancy: 78.746 Country: Reunion Life Expectancy: 76.442
Country: Romania Life Expectancy: 72.476 Country: Rwanda Life Expectancy: 46.242
Country: Sao Tome and Principe
Life Expectancy: 65.528
Country: Saudi Arabia Life Expectancy: 72.777 Country: Senegal Life Expectancy: 63.062
Country: Serbia
Life Expectancy: 74.002
Country: Sierra Leone Life Expectancy: 42.568 Country: Singapore Life Expectancy: 79.972
Country: Slovak Republic Life Expectancy: 74.663 Country: Slovenia Life Expectancy: 77.926

Country: Somalia
Life Expectancy: 48.159
Country: South Africa Life Expectancy: 49.339 Country: Spain Life Expectancy: 80.941
Country: Sri Lanka
Life Expectancy: 72.396
Country: Sudan Life Expectancy: 58.556 Country: Swaziland Life Expectancy: 39.613
Country: Sweden
Life Expectancy: 80.884
Country: Switzerland Life Expectancy: 81.701 Country: Syria Life Expectancy: 74.143
Country: Taiwan Life Expectancy: 78.4 Country: Tanzania Life Expectancy: 52.517
Country: Thailand
Life Expectancy: 70.616
Country: Togo Life Expectancy: 58.42 Country: Trinidad and Tobago Life Expectancy: 69.819
Country: Tunisia
Life Expectancy: 73.923
Country: Turkey Life Expectancy: 71.777 Country: Uganda Life Expectancy: 51.542
Country: United Kingdom
Life Expectancy: 79.425
Country: United States Life Expectancy: 78.242
Country: Uruguay
Life Expectancy: 76.384
Country: Venezuela Life Expectancy: 73.747 Country: Vietnam Life Expectancy: 74.249
Country: West Bank and Gaza
Life Expectancy: 73.422
Country: Yemen, Rep. Life Expectancy: 62.698 Country: Zambia Life Expectancy: 42.384
Country: Zimbabwe
Life Expectancy: 43.487

Afghanistan
El Salvador
Malaysia
South Africa
0
20
40
60
80

1960
1980
2000
30
40
50
60
70
80 Africa
Americas
Asia
Europe
Oceania
trace 5
Afghanistan
Bahrain
Bangladesh
Cambodia
China
Gapminder Data Visualization Dashboard

9

6. Program Completion

cat("Program 10 executed successfully!\n")
## Program 10 executed successfully!
cat("Scatter plot created successfully!\n")
## Scatter plot created successfully!
cat("Bar chart created successfully!\n")
## Bar chart created successfully!
cat("Line chart created successfully!\n")
## Line chart created successfully!
cat("Combined dashboard created successfully!\n")
## Combined dashboard created successfully!