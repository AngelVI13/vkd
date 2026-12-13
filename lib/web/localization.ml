open Core

type language = English | Lithuanian
[@@deriving show { with_path = false }, enumerate, eq]

let language_of_abbrev = function
  | "en" -> English
  | "lt" -> Lithuanian
  | s -> failwith (sprintf "unsupported language abbreviation: %s\n" s)

let language_to_abbrev = function English -> "en" | Lithuanian -> "lt"

let language_flag = function
  | English -> Static.Assets.Images.flag_gbr_svg
  | Lithuanian -> Static.Assets.Images.flag_ltu_svg

(* TODO: split this into its own folder (because these will grow like crazy)
   i18n -> translations.mli; english.ml; lithuanian.ml; language.ml *)

(* Define a module signature that each "implementor" must satisfy *)
type translations = {
  lang : string;
  ok : string;
  close : string;
  runner : string;
  events : string;
  leagues : string;
  runners : string;
  prev_event : string;
  next_event : string;
  rating_uncertainty : string;
  rating_description : string;
  rating_change_description : string;
  last_event_description : string;
  name : string;
  rating : string;
  change : string;
  last_event : string;
  course : string;
  group : string;
  all : string;
  men : string;
  women : string;
  type_to_search_runner : string;
  performance_ratings : string;
  powered_by : string;
  stats : string;
  position : string;
  overall_position : string;
  gender_position : string;
  group_position : string;
  first_event : string;
  splits_stats : string;
  best_splits : string;
  top_5_splits : string;
  top_10_splits : string;
  control_points : string;
  stats_analysis : string;
  stat_performance_vs_superman : string;
  stat_mistake_time : string;
  stat_mistake_num : string;
  stat_tilt_rate : string;
  stat_performance_vs_superman_description : string;
  stat_mistake_time_description : string;
  stat_mistake_num_description : string;
  stat_tilt_rate_description : string;
  about_stats : string;
  about_graphs : string;
  stats_subtitle_prefix : string;
  mistakes_impact : string;
  mistakes_impact_desc : string;
  mistake_cluster : string;
  mistake_cluster_desc : string;
  race_execution : string;
  race_execution_desc : string;
  (* race execution strategies *)
  positive_split : string;
  positive_split_desc : string;
  fade_and_kick : string;
  fade_and_kick_desc : string;
  fade_and_hold : string;
  fade_and_hold_desc : string;
  negative_split : string;
  negative_split_desc : string;
  kick_and_fade : string;
  kick_and_fade_desc : string;
  kick_and_hold : string;
  kick_and_hold_desc : string;
  late_fade : string;
  late_fade_desc : string;
  late_kick : string;
  late_kick_desc : string;
  even_split : string;
  even_split_desc : string;
  (* mistakes impact *)
  no_impact : string;
  no_impact_desc : string;
  minor_impact : string;
  minor_impact_desc : string;
  significant_impact : string;
  significant_impact_desc : string;
  huge_impact : string;
  huge_impact_desc : string;
  (* mistake cluster *)
  scattered_cluster : string;
  scattered_cluster_desc : string;
  beginning_cluster : string;
  beginning_cluster_desc : string;
  middle_cluster : string;
  middle_cluster_desc : string;
  end_cluster : string;
  end_cluster_desc : string;
  all_leagues : string;
  (* ---- *)
  all_time_stats_tab : string;
  per_year_stats_tab : string;
}
[@@deriving show { with_path = false }]

let english =
  {
    lang = language_to_abbrev English;
    ok = "Ok";
    close = "Close";
    runner = "Runner";
    events = "Events";
    leagues = "Leagues";
    runners = "Runners";
    prev_event = "Past Event";
    next_event = "Next Event";
    rating_uncertainty =
      "Runner has not participated in enough „Vilniaus Ketvirtadieniai“ events \
       to establish a reliable rating or has missed too many events so his/her \
       rating is considered unreliable.";
    rating_description =
      "Performance rating is calculated based on a runner's position with \
       respect to other participants for each event using a multi-player \
       version of the Glicko2 algorithm. Each runner has a separate rating \
       value for each course (1, 2, 3 or D). The rating is calculated only for \
       events from „Vilniaus Ketvirtadieniai“ league. The Glicko rating \
       systems are used in chess, table tennis, online gaming and others to \
       determine the 'skill of a player.";
    rating_change_description =
      "This is the change of a runner's rating based on his performance in the \
       last event he/she participated.";
    last_event_description =
      "The date of the last event the runner participated in.";
    name = "Name";
    rating = "Rating";
    change = "Change";
    last_event = "Last Event";
    course = "Course";
    group = "Group";
    all = "All";
    men = "Men";
    women = "Women";
    type_to_search_runner = "Type to search for a runner";
    performance_ratings = "Performance Ratings";
    powered_by = "Powered by";
    stats = "Stats";
    position = "Position";
    overall_position = "Position overall";
    gender_position = "Position by gender";
    group_position = "Position by group (V-21, M-45, etc)";
    first_event = "First event";
    splits_stats = "Splits";
    best_splits = "Best splits";
    top_5_splits = "Top 5 splits";
    top_10_splits = "Top 10 splits";
    control_points = "Control points";
    stats_analysis = "Stats Analysis";
    stat_performance_vs_superman = "Performance vs Superman (%)";
    stat_mistake_time = "Total mistake time (minutes)";
    stat_mistake_num = "Number of mistakes";
    stat_tilt_rate = "Error-Caused Instability (%)";
    stat_performance_vs_superman_description =
      "Your performance compared to the best split times for each control \
       excluding any significant mistakes. For example, if your \"Performance \
       vs Superman\" is 50% this means that if the best split for a control is \
       1:00 then you ran that split for ~1:30";
    stat_mistake_time_description =
      "The sum of all your mistakes throughout the course. The mistake time \
       for each control is calculated based on your \"Performance vs \
       Superman\" percentage. First we determine what your control split time \
       should be by taking the best time for that split and normalizing it by \
       your performance percentage. The mistake time is the difference between \
       that estimated time and your actual split time. For example, if your \
       split time to control 1 is 0:57 and the best split is 0:30. If your \
       performance percentage is 50% then your estimated split time for that \
       control is 0:45 and mistake time will be 0:12 (0:57-0:45). Differences \
       of less than 10 seconds are not counted as mistakes";
    stat_mistake_num_description =
      "The total number of mistakes for the whole course. Any mistake of 10 \
       seconds or more is counted.";
    stat_tilt_rate_description =
      "The tendency to make a mistake right after making a mistake. For \
       example, if you make a mistake at control 3 and then also make a \
       mistake at control 4, but managed to find control 5 without mistakes - \
       your \"Error-Caused Instability\" would be 50%. In other words, this \
       stat tells you that one mistake makes you 50% more likely to make \
       another mistake straight after. If, however, after making a mistake at \
       control 3 then you recover and find control 4 without making a mistake \
       then your \"Error-Caused Instability\" would be 0%. Another example is \
       if you make 3 mistakes in a row and find the rest of the controls \
       without a mistake, then your \"Error-Caused Instability\" will be 75%.";
    about_stats = "About these statistics";
    about_graphs = "About these graphs";
    stats_subtitle_prefix = "Top";
    mistakes_impact = "Mistakes Impact";
    mistakes_impact_desc =
      "Shows what impact your mistakes had on your final position. To \
       calculate the impact we find your ideal finish time by removing all of \
       your mistake times from your final result. We then determine your \
       potential position in the results if you didn't make any mistakes. The \
       difference between this potential position and your actual position is \
       what this statistic measures.";
    mistake_cluster = "Mistake Cluster";
    mistake_cluster_desc =
      "Shows which part of the course you made the majority of your mistakes. \
       To calculate this we first split the course in 3 parts based on the \
       number of controls. The mistake cluster is then determined by checking \
       if any of these parts contains more than 50% of you overall number of \
       mistakes. If that is not the case, the mistake cluster is deemed as \
       \"Scattered\"";
    race_execution = "Race Execution";
    race_execution_desc =
      "Shows how you executed your race. To calculate this we first split the \
       course in 3 parts based on the number of controls. Then we determine \
       the trend in your overall position between the course beginning and the \
       course middle, as well as your trend between the course middle and the \
       finish. These 2 trends are what makes up your race execution. Each \
       trend can be going up, going down or holding steady. Position changes \
       of +/- 1 position are considered as holding steady. Here is an example \
       of how this is calculate in practice - for a course with 18 controls, \
       we look at your position trends between controls 6 - 12 and 12 - \
       Finish. If at control 6 you were 3rd and at control 12th you were 10th \
       and then you finished 11th, your trends are \"Fade\" (dropped down \
       positions) and \"Hold\" (kept steady the last part of the course).";
    (* race execution strategies *)
    positive_split = "Positive Split";
    positive_split_desc =
      "You started strong and then continued to slow down throughout the rest \
       of the course.";
    fade_and_kick = "Fade and Surge";
    fade_and_kick_desc =
      "You started strong, slowed down in the middle and then picked up the \
       pace in the last part of the course.";
    fade_and_hold = "Fade and Hold";
    fade_and_hold_desc =
      "You started strong, slowed down in the middle but managed to hold the \
       pace steady in the last part of the course.";
    negative_split = "Negative Split";
    negative_split_desc =
      "You started conservatively and then continued to increase the pace \
       throughout the rest of the course.";
    kick_and_fade = "Surge and Fade";
    kick_and_fade_desc =
      "You started conservatively, then increased the pace in the middle but \
       ultimately slowed down in the end.";
    kick_and_hold = "Surge and Hold";
    kick_and_hold_desc =
      "You started conservatively, then increased the pace in the middle and \
       managed to hold it till the end.";
    late_fade = "Late Fade";
    late_fade_desc =
      "You started strong, held the pace steady throughout the middle but \
       slowed down in the end.";
    late_kick = "Late Surge";
    late_kick_desc =
      "You started conservatively, held the pace steady throughout the middle \
       and increased the pace in the end.";
    even_split = "Even Split";
    even_split_desc = "You held an even pace throughout the whole course.";
    (* mistakes impact *)
    no_impact = "No Impact";
    no_impact_desc = "Your mistakes did not impact your final position.";
    minor_impact = "Minor Impact";
    minor_impact_desc = "Your mistakes cost you 1-2 positions.";
    significant_impact = "Significant Impact";
    significant_impact_desc = "Your mistakes cost you 3-4 positions.";
    huge_impact = "Huge Impact";
    huge_impact_desc = "Your mistakes cost you more than 4 positions.";
    (* mistake cluster *)
    scattered_cluster = "Scattered";
    scattered_cluster_desc =
      "Your mistakes were evenly distributed during the course.";
    beginning_cluster = "Beginning";
    beginning_cluster_desc =
      "Majority (>50%) of your mistakes were in the beginning of the course.";
    middle_cluster = "Middle";
    middle_cluster_desc =
      "Majority (>50%) of your mistakes were in the middle of the course.";
    end_cluster = "End";
    end_cluster_desc =
      "Majority (>50%) of your mistakes were in the end of the course.";
    all_leagues = "All Leagues";
    (* ---- *)
    all_time_stats_tab = "All Time";
    per_year_stats_tab = "Per Year";
  }

let lithuanian =
  {
    lang = language_to_abbrev Lithuanian;
    ok = "Ok";
    close = "Uždaryti";
    (* TODO: how to handle different genders ??? *)
    runner = "Bėgikas";
    events = "Etapai";
    leagues = "Lygos";
    runners = "Bėgikai";
    prev_event = "Praėjęs Etapas";
    next_event = "Sekantis Etapas";
    rating_uncertainty =
      "Bėgikas/ė nedalyvavo pakankamai „Vilniaus ketvirtadienio“ renginiuose, \
       kad būtų galima nustatyti patikimą įvertinimą, arba praleido per daug \
       renginių, todėl jo/jos įvertinimas laikomas nepatikimu.";
    rating_description =
      "Našumo reitingas apskaičiuojamas pagal bėgiko poziciją kitų dalyvių \
       atžvilgiu kiekvienoje rungtyje, naudojant daugelio žaidėjų „Glicko2“ \
       algoritmo versiją. Kiekvienas bėgikas kiekvienoje trasoje turi atskirą \
       įvertinimo vertę (1, 2, 3 arba D). Reitingas skaičiuojamas tik \
       „Vilniaus ketvirtadienių“ lygos renginiams. „Glicko“ įvertinimo \
       sistemos naudojamos šachmatuose, stalo tenise, internetiniuose \
       žaidimuose ir kituose žaidimuose, siekiant nustatyti žaidėjo įgūdžius.";
    rating_change_description =
      "Tai bėgiko reitingo pokytis, pagrįstas jo pasirodymu paskutinėje \
       rungtyje, kurioje jis/ji dalyvavo.";
    last_event_description = "Paskutinio bėgiko dalyvavimo renginyje data.";
    name = "Vardas";
    rating = "Reitingas";
    change = "Pokytis";
    last_event = "Paskutinis Ivykis";
    course = "Trasa";
    group = "Grupė";
    all = "Visi";
    men = "Vyrai";
    women = "Moterys";
    type_to_search_runner = "Įveskite tekstą, jei norite ieškoti bėgiko";
    performance_ratings = "Našumo reitingai";
    powered_by = "Sukurta naudojant";
    stats = "Statistika";
    position = "Pozicija";
    overall_position = "Bendroji pozicija";
    gender_position = "Pozicija pagal lytį";
    group_position = "Pozicija pagal grupę (V-21, M-45, etc)";
    first_event = "Pirmasis etapas";
    splits_stats = "Tarpiniai laikai";
    best_splits = "greičiausi tarpiniai laikai";
    top_5_splits = "Top 5 tarpiniai laikai";
    top_10_splits = "Top 10 tarpiniai laikai";
    control_points = "kontrolės punktai";
    stats_analysis = "statistinė analizė";
    stat_performance_vs_superman = "Rezultatas prieš Antžmogis (%)";
    stat_mistake_time = "Visiško klydimo metas (minutės)";
    stat_mistake_num = "Klaidų skaičius";
    stat_tilt_rate = "Klaidų sukeltas nestabilumas (%)";
    stat_performance_vs_superman_description =
      "Jūsų pasirodymas, palygintas su geriausiais tarpiniais laikais \
       kiekviename kontroliniame punkte (neskaičiuojant didelių klaidų). \
       Pavyzdžiui, jei jūsų rodiklis \"Rezultatas prieš Antžmogis\" yra 50%, \
       tai reiškia, kad jei geriausias laikas pasiekti 7-ąjį kontrolinį punktą \
       buvo 1:00, jūs šią atkarpą įveikėte per ~1:30.";
    stat_mistake_time_description =
      "Visų jūsų per trasoje padarytų klaidų suma. Klaidoms sugaištas laikas \
       kiekviename kontroliniame punkte apskaičiuojamas remiantis jūsų \
       \"Rezultatas prieš Antžmogis\" rodikliu. Pirmiausia nustatome, koks \
       turėtų būti jūsų laikas iki konkretaus kontrolinio punkto: paimame \
       geriausią laiką tame etape ir pakoreguojame jį pagal jūsų rezultatyvumo \
       procentą. Klaidoms sugaištas laikas – tai skirtumas tarp šio \
       apskaičiuoto laiko ir jūsų realiai užtrukto laiko. Pavyzdžiui, jei jūsų \
       laikas iki 1-ojo kontrolinio punkto yra 0:57, o geriausias laikas tame \
       etape – 0:30, o jūsų rezultatyvumo rodiklis yra 50 %, tai apskaičiuotas \
       laikas iki šio punkto būtų 0:45, o klaidoms sugaištas laikas – 0:12 \
       (0:57 – 0:45). Mažesni nei 10 sekundžių skirtumai klaidomis nelaikomi. ";
    stat_mistake_num_description =
      "Bendras klaidų skaičius visoje trasoje. Įskaitoma bet kuri klaida, \
       trunkanti 10 sekundžių ar ilgiau.";
    stat_tilt_rate_description =
      "Tai polinkis padaryti klaidą iškart po to, kai jau buvo padaryta \
       klaida. Pavyzdžiui, jei padarote klaidą prie 3-iojo kontrolinio punkto, \
       o paskui – ir prie 4-ojo, tačiau 5-ąjį punktą randate be klaidų, jūsų \
       \"Klaidų sukeltas nestabilumas\" sieks 50%. Kitaip tariant, šis \
       rodiklis rodo, kad padarius vieną klaidą, tikimybė iškart po jos \
       padaryti dar vieną klaidą padidėja 50%. Tačiau jei, padarę klaidą prie \
       3-iojo punkto, susikaupiate ir 4-ąjį punktą randate be klaidų, jūsų \
       \"Klaidų sukeltas nestabilumas\" bus 0%. Kitas pavyzdys: jei padarote 3 \
       klaidas iš eilės, o likusius punktus randate be klaidų, jūsų \"Klaidų \
       sukeltas nestabilumas\" bus 75%.";
    about_stats = "Apie šią statistiką";
    about_graphs = "Apie šiuos grafikus";
    stats_subtitle_prefix = "Dažniausiai";
    mistakes_impact = "Klaidų Poveikis";
    mistakes_impact_desc =
      "Parodo, kokią įtaką jūsų klaidos turėjo galutinei užimtai vietai. \
       Norint apskaičiuoti šią įtaką, nustatomas idealus finišo laikas – iš \
       galutinio rezultato atimamas laikas, prarastas dėl visų padarytų \
       klaidų. Tuomet nustatoma, kokią vietą būtumėte užėmę, jei nebūtumėte \
       padarę jokių klaidų. Ši statistika atspindi skirtumą tarp šios \
       potencialios vietos ir jūsų faktiškai užimtos vietos.";
    mistake_cluster = "Klaidų Sankaupa";
    mistake_cluster_desc =
      "Parodo, kurioje trasos dalyje padarėte daugumą klaidų. Norint tai \
       nustatyti, trasa pirmiausia padalijama į 3 dalis, atsižvelgiant į \
       kontrolinių punktų skaičių. Tuomet nustatoma klaidų sankaupa: \
       tikrinama, ar kurioje nors iš šių dalių yra daugiau nei 50% visų jūsų \
       padarytų klaidų. Jei taip nėra, klaidų pasiskirstymas laikomas \
       \"išsibarsčiusiu\".";
    race_execution = "Lenktynių Vykdymas";
    race_execution_desc =
      "Tai parodo, kaip įveikėte distanciją. Norint tai apskaičiuoti, trasa \
       pirmiausia padalijama į 3 dalis, atsižvelgiant į kontrolinių punktų \
       skaičių. Tuomet nustatoma jūsų užimamos vietos kitimo tendencija nuo \
       trasos pradžios iki vidurio bei nuo vidurio iki finišo. Šios dvi \
       tendencijos ir apibūdina jūsų pasirodymą distancijoje. Tendencija gali \
       būti kylanti, krentanti arba stabili. Vietos pokytis per +/- 1 poziciją \
       laikomas stabilumu. Štai pavyzdys, kaip tai skaičiuojama praktiškai: \
       jei trasoje yra 18 kontrolinių punktų, nagrinėjame jūsų vietos pokyčius \
       tarp 6–12 punktų bei nuo 12-ojo punkto iki finišo. Jei ties 6-uoju \
       punktu buvote 3-ias, ties 12-uoju – 10-as, o finišavote 11-as, jūsų \
       tendencijos bus \"Fade\" (pozicijos praradimas) ir \"Hold\" (pozicijos \
       išlaikymas paskutinėje trasos dalyje).";
    (* race execution strategies *)
    positive_split = "Teigiamas Splitas";
    positive_split_desc =
      "Pradėjote stipriai, o vėliau, likusioje trasos dalyje, ėmėte lėtėti.";
    fade_and_kick = "Fade and Surge";
    fade_and_kick_desc =
      "Pradėjote stipriai, viduryje sulėtėjote, o paskutinėje trasos dalyje \
       vėl padidinote tempą.";
    fade_and_hold = "Fade and Hold";
    fade_and_hold_desc =
      "Pradėjote stipriai, viduryje sulėtėjote, tačiau paskutinėje trasos \
       dalyje pavyko išlaikyti stabilų tempą.";
    negative_split = "Neigiamas splitas";
    negative_split_desc =
      "Pradėjote atsargiai, o vėliau, likusioje trasos dalyje, vis didinote \
       tempą.";
    kick_and_fade = "Surge and Fade";
    kick_and_fade_desc =
      "Pradėjote atsargiai, viduryje padidinote tempą, tačiau pabaigoje \
       galiausiai sulėtėjote.";
    kick_and_hold = "Surge and Hold";
    kick_and_hold_desc =
      "Pradėjote atsargiai, vėliau, viduryje, padidinote tempą ir sugebėjote \
       jį išlaikyti iki pat pabaigos.";
    late_fade = "Late Fade";
    late_fade_desc =
      "Pradėjote stipriai, visą vidurinę dalį išlaikėte stabilų tempą, tačiau \
       pabaigoje sulėtėjote.";
    late_kick = "Late Surge";
    late_kick_desc =
      "Pradėjote atsargiai, visą vidurinę dalį išlaikėte stabilų tempą, o \
       pabaigoje jį padidinote.";
    even_split = "Even Split";
    even_split_desc = "Visoje trasoje išlaikei tolygų tempą.";
    (* mistakes impact *)
    no_impact = "Jokio poveikio";
    no_impact_desc = "Jūsų klaidos neturėjo įtakos jūsų galutinei pozicijai.";
    minor_impact = "Nedidelis poveikis";
    minor_impact_desc = "Jūsų klaidos kainavo jums 1–2 pozicijas.";
    significant_impact = "Reikšmingas poveikis";
    significant_impact_desc = "Jūsų klaidos kainavo jums 3–4 pozicijas.";
    huge_impact = "Didžiulis poveikis";
    huge_impact_desc = "Jūsų klaidos jums kainavo daugiau nei 4 pozicijas.";
    (* mistake cluster *)
    scattered_cluster = "Išsklaidytas";
    scattered_cluster_desc = "Jūsų klaidos kurso metu pasiskirstė tolygiai.";
    beginning_cluster = "Pradžia";
    beginning_cluster_desc =
      "Didžioji dalis (>50 %) jūsų klaidų buvo kurso pradžioje.";
    middle_cluster = "Vidurys";
    middle_cluster_desc =
      "Didžioji dalis (>50 %) jūsų klaidų buvo kurso viduryje.";
    end_cluster = "Pabaiga";
    end_cluster_desc =
      "Didžioji dalis (>50 %) jūsų klaidų buvo kurso pabaigoje.";
    all_leagues = "Visos Lygos";
    (* ---- *)
    all_time_stats_tab = "Bendroji";
    per_year_stats_tab = "Metinė";
  }

let translation_of_language (lang : language) : translations =
  match lang with English -> english | Lithuanian -> lithuanian
