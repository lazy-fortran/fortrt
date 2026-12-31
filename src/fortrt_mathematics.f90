!> The intrinsic functions beyond exp, log, sin and cos for reals. They work with pairs of reals, which have about 32 digits, so
!> the result is the number next to the exact value but for one call in many thousands. The Bessel functions have an error of
!> about one unit in the last place for large arguments. For real32 the compiler calls the same functions.
module fortrt_mathematics
  use, intrinsic :: iso_fortran_env, only: int64, real64
  use fortrt_pairs, only: pair, operator(+), operator(-), operator(*), operator(/), exact_sum, exact_product, root, exp_pair, &
                          log_pair, sin_pair, cos_pair, atan_pair, value, times_power, ln2, pi_half
  use fortrt_elementary, only: sin_r8, cos_r8, exp_r8, log_r8
  implicit none
  private
  public :: tan_r8, asin_r8, acos_r8, atan_r8, atan2_r8, sinh_r8, cosh_r8, tanh_r8, asinh_r8, acosh_r8, atanh_r8
  public :: sind_r8, cosd_r8, tand_r8, asind_r8, acosd_r8, atand_r8, atan2d_r8
  public :: sinpi_r8, cospi_r8, tanpi_r8, asinpi_r8, acospi_r8, atanpi_r8, atan2pi_r8
  public :: log10_r8, hypot_r8, gamma_r8, log_gamma_r8, erf_r8, erfc_r8, erfc_scaled_r8
  public :: bessel_j0_r8, bessel_j1_r8, bessel_y0_r8, bessel_y1_r8, bessel_jn_i8, bessel_yn_i8

  type(pair), parameter :: one = pair(1.0_real64, 0.0_real64)
  type(pair), parameter :: zero = pair(0.0_real64, 0.0_real64)
  type(pair), parameter :: degree = pair(0.017453292519943295_real64, 2.9486522708701687e-19_real64)       ! pi/180
  type(pair), parameter :: per_degree = pair(57.29577951308232_real64, -1.9878495670576283e-15_real64)
  type(pair), parameter :: per_pi = pair(0.3183098861837907_real64, -1.9678676675182486e-17_real64)
  type(pair), parameter :: pi = pair(3.141592653589793_real64, 1.2246467991473532e-16_real64)
  type(pair), parameter :: per_log_10 = pair(0.4342944819032518_real64, 1.098319650216765e-17_real64)
  type(pair), parameter :: half_log_2_pi = pair(0.9189385332046728_real64, -3.8782941580672414e-17_real64)
  type(pair), parameter :: two_by_root_pi = pair(1.1283791670955126_real64, 1.533545961316588e-17_real64)
  type(pair), parameter :: euler = pair(0.5772156649015329_real64, -4.942915152430645e-18_real64)
  real(real64), parameter :: tiny_argument = 1.0e-9_real64       ! below, one term more than x is enough
  real(real64), parameter :: near_limit = 25.0_real64            ! of the series of the Bessel functions

  ! exp(x**2) erfc(x) in two parts and its derivative at x = (k - 1/2)/16, from numbers with 113 bits
  real(real64), parameter :: scaled_high(160) = [ &
    9.6569222461770288E-01_real64, 9.0242023101248703E-01_real64, 8.4550744430228186E-01_real64, 7.9415495947639925E-01_real64, &
    7.4768028827769328E-01_real64, 7.0549841990627360E-01_real64, 6.6710624319053202E-01_real64, 6.3206968924955609E-01_real64, &
    6.0001308355452565E-01_real64, 5.7061029843935251E-01_real64, 5.4357737771838166E-01_real64, 5.1866636890042050E-01_real64, &
    4.9566014920602530E-01_real64, 4.7436807202690928E-01_real64, 4.5462229280381861E-01_real64, 4.3627465924578968E-01_real64, &
    4.1919407169808148E-01_real64, 4.0326423632801306E-01_real64, 3.8838174745363180E-01_real64, 3.7445444643233144E-01_real64, &
    3.6140001356293461E-01_real64, 3.4914475683760793E-01_real64, 3.3762256742895974E-01_real64, 3.2677401676755813E-01_real64, &
    3.1654557415956119E-01_real64, 3.0688892727641626E-01_real64, 2.9776039064989968E-01_real64, 2.8912038963190817E-01_real64, &
    2.8093300921488107E-01_real64, 2.7316559872481522E-01_real64, 2.6578842475083692E-01_real64, 2.5877436580907515E-01_real64, &
    2.5209864319160397E-01_real64, 2.4573858325414730E-01_real64, 2.3967340707424623E-01_real64, 2.3388404398537602E-01_real64, &
    2.2835296597915436E-01_real64, 2.2306404038141023E-01_real64, 2.1800239856018649E-01_real64, 2.1315431872443397E-01_real64, &
    2.0850712112930544E-01_real64, 2.0404907422431040E-01_real64, 1.9976931046978044E-01_real64, 1.9565775070983790E-01_real64, &
    1.9170503613031434E-01_real64, 1.8790246695116136E-01_real64, 1.8424194710763961E-01_real64, 1.8071593426533003E-01_real64, &
    1.7731739459278900E-01_real64, 1.7403976178416289E-01_real64, 1.7087689988373170E-01_real64, 1.6782306951638862E-01_real64, &
    1.6487289717353204E-01_real64, 1.6202134724363634E-01_real64, 1.5926369651164476E-01_real64, 1.5659551088194226E-01_real64, &
    1.5401262410658073E-01_real64, 1.5151111832412559E-01_real64, 1.4908730623538416E-01_real64, 1.4673771476072409E-01_real64, &
    1.4445907003999825E-01_real64, 1.4224828365053391E-01_real64, 1.4010243993144383E-01_real64, 1.3801878431388243E-01_real64, &
    1.3599471256696971E-01_real64, 1.3402776087809579E-01_real64, 1.3211559669432923E-01_real64, 1.3025601025879849E-01_real64, &
    1.2844690678229961E-01_real64, 1.2668629919609259E-01_real64, 1.2497230143695891E-01_real64, 1.2330312222017541E-01_real64, &
    1.2167705926016988E-01_real64, 1.2009249390231745E-01_real64, 1.1854788613265800E-01_real64, 1.1704176993530459E-01_real64, &
    1.1557274897000766E-01_real64, 1.1413949254477089E-01_real64, 1.1274073186060887E-01_real64, 1.1137525650752199E-01_real64, &
    1.1004191119255828E-01_real64, 1.0873959268245878E-01_real64, 1.0746724694485622E-01_real64, 1.0622386647333475E-01_real64, &
    1.0500848778287297E-01_real64, 1.0382018906329642E-01_real64, 1.0265808797937048E-01_real64, 1.0152133960707924E-01_real64, &
    1.0040913449646938E-01_real64, 9.9320696852199020E-02_real64, 9.8255282823624890E-02_real64, 9.7212178896895998E-02_real64, &
    9.6190700382101674E-02_real64, 9.5190189989052473E-02_real64, 9.4210016485758385E-02_real64, 9.3249573434114205E-02_real64, &
    9.2308277997710575E-02_real64, 9.1385569817063819E-02_real64, 9.0480909947902394E-02_real64, 8.9593779858464215E-02_real64, &
    8.8723680482050343E-02_real64, 8.7870131321348424E-02_real64, 8.7032669601286361E-02_real64, 8.6210849467404135E-02_real64, &
    8.5404241226941624E-02_real64, 8.4612430630033902E-02_real64, 8.3835018188584506E-02_real64, 8.3071618530552546E-02_real64, &
    8.2321859787542195E-02_real64, 8.1585383013724713E-02_real64, 8.0861841634254264E-02_real64, 8.0150900921459725E-02_real64, &
    7.9452237497207617E-02_real64, 7.8765538859935147E-02_real64, 7.8090502934949679E-02_real64, 7.7426837646680194E-02_real64, &
    7.6774260511650469E-02_real64, 7.6132498251020878E-02_real64, 7.5501286421618116E-02_real64, 7.4880369064439234E-02_real64, &
    7.4269498369679054E-02_real64, 7.3668434357388415E-02_real64, 7.3076944572924435E-02_real64, 7.2494803796405535E-02_real64, &
    7.1921793765430481E-02_real64, 7.1357702910365070E-02_real64, 7.0802326101541496E-02_real64, 7.0255464407753473E-02_real64, &
    6.9716924865466615E-02_real64, 6.9186520258197007E-02_real64, 6.8664068905542344E-02_real64, 6.8149394461379659E-02_real64, &
    6.7642325720771085E-02_real64, 6.7142696435145158E-02_real64, 6.6650345135345235E-02_real64, 6.6165114962159363E-02_real64, &
    6.5686853503967454E-02_real64, 6.5215412641161277E-02_real64, 6.4750648397011987E-02_real64, 6.4292420794677216E-02_real64, &
    6.3840593720056585E-02_real64, 6.3395034790219934E-02_real64, 6.2955615227147321E-02_real64, 6.2522209736533635E-02_real64, &
    6.2094696391423648E-02_real64, 6.1672956520455458E-02_real64, 6.1256874600502068E-02_real64, 6.0846338153511356E-02_real64, &
    6.0441237647355164E-02_real64, 6.0041466400507844E-02_real64, 5.9646920490383594E-02_real64, 5.9257498665170626E-02_real64, &
    5.8873102259008249E-02_real64, 5.8493635110360633E-02_real64, 5.8119003483448242E-02_real64, 5.7749115992604759E-02_real64, &
    5.7383883529433792E-02_real64, 5.7023219192645733E-02_real64, 5.6667038220460979E-02_real64, 5.6315257925471124E-02_real64]
  real(real64), parameter :: scaled_low(160) = [ &
    1.0253045396574566E-17_real64, -4.6016605249683784E-17_real64, 2.8061500612718127E-17_real64, -4.4662876742596873E-18_real64, &
    8.3588590274298610E-18_real64, -1.0902178690760455E-17_real64, -4.9923878791003360E-17_real64, -9.9721940168367044E-18_real64, &
    -4.4828083545912969E-17_real64, -2.2394202361767747E-17_real64, 2.6471012095392993E-17_real64, 3.6174767641300891E-17_real64, &
    1.3940754422730748E-17_real64, -1.4138529183307121E-17_real64, -1.0524540675125584E-17_real64, -2.0268827041358723E-18_real64, &
    -8.5034214947877434E-18_real64, 1.0090450509062715E-17_real64, 1.5640373630453563E-18_real64, -5.0381273677112377E-18_real64, &
    -1.1758029759177350E-17_real64, 9.8639967672863126E-18_real64, -2.3120411392104316E-17_real64, -8.7133481523280957E-18_real64, &
    3.9745434390105614E-18_real64, 2.4059367485854765E-17_real64, 8.4833669626852181E-18_real64, 1.3066344962672667E-17_real64, &
    -1.2823215691332933E-17_real64, 2.3401206069976971E-17_real64, 2.1772950783579043E-17_real64, 2.7192772494523266E-17_real64, &
    -1.5465111692750618E-17_real64, 7.0072375585206634E-18_real64, 4.4476356126822488E-18_real64, 4.0267496691731663E-18_real64, &
    -1.2426093496190498E-17_real64, -2.1235576863136835E-18_real64, -1.2957456881768316E-17_real64, &
    -5.3169331487212593E-18_real64, 1.3492966074458903E-17_real64, 1.1647908834597757E-17_real64, &
    -1.1872434689525363E-17_real64, -7.4351568494249881E-18_real64, 8.8795343667669449E-18_real64, &
    4.1048168688345713E-18_real64, -9.1689912405991441E-18_real64, 4.0461231529965484E-19_real64, &
    -2.4391865279294745E-18_real64, 1.3313051439038957E-17_real64, -2.3233405046029395E-18_real64, &
    -6.5838351130064765E-18_real64, -1.2006634731109237E-17_real64, -1.0221927937739509E-17_real64, &
    2.8810845055766556E-18_real64, -8.1696224809748958E-18_real64, 1.8022636366177193E-18_real64, &
    -4.1609717286093825E-18_real64, 1.2289758315440995E-17_real64, 2.0265815145951072E-18_real64, &
    7.7250834521621668E-18_real64, -7.4267087733441220E-18_real64, -1.1804053151274905E-17_real64, &
    6.0824532923380861E-18_real64, -3.9832786495397480E-18_real64, 8.6483689199700541E-18_real64, &
    1.3641265777338743E-17_real64, -6.3828226995363858E-18_real64, -9.9468335104344357E-18_real64, &
    -7.7794339847520806E-18_real64, 3.7618656430807551E-18_real64, 5.6077640254380804E-18_real64, &
    -5.3287478160022472E-18_real64, -6.5885136678059328E-18_real64, 6.7645063246805676E-18_real64, &
    2.7289439991477372E-19_real64, 6.3367313827988941E-18_real64, -3.0170203854355729E-19_real64, &
    1.1731301495015258E-18_real64, -4.8419518633204077E-18_real64, -2.1349250179631800E-18_real64, &
    3.4215054510947749E-18_real64, -6.5661314121422862E-18_real64, 8.0943600394901656E-19_real64, &
    -3.0896520928681579E-18_real64, 4.6702235651424619E-18_real64, 4.3964839651392295E-18_real64, &
    -6.8541688532663124E-18_real64, -3.5807916552445341E-18_real64, 4.0269926959641892E-18_real64, &
    3.0941341580389408E-18_real64, -4.5308305254248594E-18_real64, -4.1092864883367792E-18_real64, &
    9.7081222503079037E-19_real64, -2.2345983096905518E-18_real64, 3.1249894864232058E-18_real64, &
    6.3644341094457140E-18_real64, 1.3644992931414562E-18_real64, -5.3822814629604013E-18_real64, &
    -5.3179744107834330E-19_real64, 3.2828916116232087E-18_real64, 1.3506947400331790E-18_real64, &
    -2.9659791299371478E-18_real64, 4.0106911160100713E-19_real64, 4.3379848191669656E-18_real64, &
    -2.4001229894960620E-18_real64, -1.4372612606419694E-18_real64, 2.7890501851895431E-18_real64, &
    -5.7342582552131291E-18_real64, -5.2259100442279641E-18_real64, -6.3972068254543518E-18_real64, &
    5.9027269975599435E-19_real64, -3.5572010302013943E-18_real64, 6.1967820424576244E-18_real64, &
    1.9236313940632384E-18_real64, -5.0100082090754668E-18_real64, -5.8431605947697231E-18_real64, &
    4.7243694688653313E-18_real64, 6.0764173343960166E-18_real64, -6.4075691428988868E-18_real64, &
    4.4978602216069650E-18_real64, -1.3381048478481635E-18_real64, -5.6402398920882809E-18_real64, &
    -1.6280453770116332E-18_real64, -3.2971362315595890E-18_real64, 4.8905167871568595E-18_real64, &
    5.1958914387921003E-18_real64, -3.1562596123604759E-18_real64, -4.7281710570462933E-18_real64, &
    -3.9177039706095009E-18_real64, 1.9205806391674616E-18_real64, 1.6356886708167225E-18_real64, &
    8.3263463479683580E-19_real64, 4.0516461502737985E-18_real64, 1.2596556639420897E-19_real64, &
    4.5533729748373309E-18_real64, 2.5076316009053378E-18_real64, 2.7292353026442988E-18_real64, &
    1.0668684931976003E-18_real64, 1.9676372550829638E-18_real64, 3.2646285744684347E-18_real64, &
    5.6204538323836753E-19_real64, -2.2660135937459105E-18_real64, 2.2765620777980818E-18_real64, &
    -2.2758248878443390E-18_real64, 2.1525316698828093E-19_real64, 2.3010963065466370E-18_real64, &
    -1.8581227602769107E-18_real64, -3.0349771413189339E-18_real64, -2.4015002413934429E-18_real64, &
    -1.2782813298409653E-18_real64, -1.5702587411372252E-19_real64, -4.9651365978703038E-19_real64, &
    -3.5065804424049398E-19_real64, -7.9500251288425595E-19_real64, 8.1268336184672773E-19_real64, &
    -7.9010631944064711E-19_real64, -1.5289703157488365E-18_real64, -6.3863674647995308E-19_real64, &
    1.7002672305989984E-18_real64]
  real(real64), parameter :: scaled_slope(160) = [ &
    -1.0680234030569062E+00_real64, -9.5917537378067130E-01_real64, -8.6415809075104943E-01_real64, &
    -7.8093637232458790E-01_real64, -7.0780900493931009E-01_real64, -6.4334900340994949E-01_real64, &
    -5.8635534450320537E-01_real64, -5.3581383342405375E-01_real64, -4.9086526581882911E-01_real64, &
    -4.5077943769878148E-01_real64, -4.1493385884013662E-01_real64, -3.8279626180115806E-01_real64, &
    -3.5391018396109802E-01_real64, -3.2788304555010317E-01_real64, -3.0437626138859136E-01_real64, &
    -2.8309701480679506E-01_real64, -2.6379139421821951E-01_real64, -2.4623865012798399E-01_real64, &
    -2.3024637610898904E-01_real64, -2.1564645391670470E-01_real64, -2.0229163234049266E-01_real64, &
    -1.9005263309444123E-01_real64, -1.7881569620156337E-01_real64, -1.6848049284081060E-01_real64, &
    -1.5895834623185640E-01_real64, -1.5017071140193569E-01_real64, -1.4204787306771988E-01_real64, &
    -1.3452782773582819E-01_real64, -1.2755532176749881E-01_real64, -1.2108102179775637E-01_real64, &
    -1.1506079773294675E-01_real64, -1.0945510172227908E-01_real64, -1.0422842912962152E-01_real64, &
    -9.9348849718770740E-02_real64, -9.4787599087825705E-02_real64, -9.0518721910406483E-02_real64, &
    -8.6518759815620863E-02_real64, -8.2766477807652145E-02_real64, -7.9242624024615127E-02_real64, &
    -7.5929718393619894E-02_real64, -7.2811866378403686E-02_real64, -6.9874594556902314E-02_real64, &
    -6.7104705224804037E-02_real64, -6.4490147610769016E-02_real64, -6.2019903620639021E-02_real64, &
    -5.9683886310782301E-02_real64, -5.7472849532357401E-02_real64, -5.5378307395115518E-02_real64, &
    -5.3392462376729267E-02_real64, -5.1508141056004618E-02_real64, -4.9718736579456246E-02_real64, &
    -4.8018157083760893E-02_real64, -4.6400779394208641E-02_real64, -4.4861407403694598E-02_real64, &
    -4.3395234609932595E-02_real64, -4.1997810352038187E-02_real64, -4.0665009342786149E-02_real64, &
    -3.9393004140859944E-02_real64, -3.8178240249265818E-02_real64, -3.7017413562627166E-02_real64, &
    -3.5907449918025754E-02_real64, -3.4845486532033218E-02_real64, -3.3828855131107713E-02_real64, &
    -3.2855066604070775E-02_real64, -3.1921797024319312E-02_real64, -3.1026874906103254E-02_real64, &
    -3.0168269573900695E-02_real64, -2.9344080536900383E-02_real64, -2.8552527772072216E-02_real64, &
    -2.7791942829458276E-02_real64, -2.7060760682312168E-02_real64, -2.6357512252694826E-02_real64, &
    -2.5680817550223122E-02_real64, -2.5029379367971050E-02_real64, -2.4401977485134878E-02_real64, &
    -2.3797463331075526E-02_real64, -2.3214755069814259E-02_real64, -2.2652833068044578E-02_real64, &
    -2.2110735713288001E-02_real64, -2.1587555552012860E-02_real64, -2.1082435720394893E-02_real64, &
    -2.0594566642963719E-02_real64, -2.0123182976682839E-02_real64, -1.9667560780081150E-02_real64, &
    -1.9227014888916837E-02_real64, -1.8800896481532069E-02_real64, -1.8388590818569184E-02_real64, &
    -1.7989515143083504E-02_real64, -1.7603116728320135E-02_real64, -1.7228871061535995E-02_real64, &
    -1.6866280153255971E-02_real64, -1.6514870962264647E-02_real64, -1.6174193927462020E-02_real64, &
    -1.5843821598461781E-02_real64, -1.5523347357491672E-02_real64, -1.5212384225774212E-02_real64, &
    -1.4910563748128687E-02_real64, -1.4617534950047261E-02_real64, -1.4332963361964417E-02_real64, &
    -1.4056530105863909E-02_real64, -1.3787931039755095E-02_real64, -1.3526875955904424E-02_real64, &
    -1.3273087829031112E-02_real64, -1.3026302110971567E-02_real64, -1.2786266068587553E-02_real64, &
    -1.2552738161940517E-02_real64, -1.2325487459981351E-02_real64, -1.2104293091212697E-02_real64, &
    -1.1888943726971628E-02_real64, -1.1679237095155634E-02_real64, -1.1474979522375641E-02_real64, &
    -1.1275985502667648E-02_real64, -1.1082077291030506E-02_real64, -1.0893084520182589E-02_real64, &
    -1.0708843839045261E-02_real64, -1.0529198571567347E-02_real64, -1.0353998394602704E-02_real64, &
    -1.0183099033643365E-02_real64, -1.0016361975294137E-02_real64, -9.8536541954516131E-03_real64, &
    -9.6948479022217482E-03_real64, -9.5398202926760354E-03_real64, -9.3884533226072514E-03_real64, &
    -9.2406334885021483E-03_real64, -9.0962516210007695E-03_real64, -8.9552026891604602E-03_real64, &
    -8.8173856148875823E-03_real64, -8.6827030969416404E-03_real64, -8.5510614439551526E-03_real64, &
    -8.4223704159485900E-03_real64, -8.2965430738530521E-03_real64, -8.1734956365844061E-03_real64, &
    -8.0531473452414674E-03_real64, -7.9354203340276860E-03_real64, -7.8202395075208132E-03_real64, &
    -7.7075324239382834E-03_real64, -7.5972291840678387E-03_real64, -7.4892623255530750E-03_real64, &
    -7.3835667222425351E-03_real64, -7.2800794883285886E-03_real64, -7.1787398870187457E-03_real64, &
    -7.0794892434974804E-03_real64, -6.9822708619509538E-03_real64, -6.8870299464404575E-03_real64, &
    -6.7937135254229680E-03_real64, -6.7022703797289364E-03_real64, -6.6126509738184194E-03_real64, &
    -6.5248073901469777E-03_real64, -6.4386932664823922E-03_real64, -6.3542637360222871E-03_real64, &
    -6.2714753701712369E-03_real64, -6.1902861238438541E-03_real64, -6.1106552831678377E-03_real64, &
    -6.0325434154679444E-03_real64, -5.9559123214184117E-03_real64, -5.8807249892575556E-03_real64, &
    -5.8069455509640322E-03_real64, -5.7345392402997413E-03_real64, -5.6634723526294449E-03_real64, &
    -5.5937122064320085E-03_real64]

contains

  pure elemental function not_a_number(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = (x - x)/(x - x)
  end function not_a_number

  pure elemental function is_finite(x) result(answer)
    real(real64), intent(in) :: x
    logical :: answer
    answer = abs(x) <= huge(x)
  end function is_finite

  ! ------ Angles

  !> x = k pi/2 + r with abs(r) <= pi/4, for abs(x) < 10**6
  pure subroutine reduce(x, k, r)
    real(real64), intent(in) :: x
    integer, intent(out) :: k
    type(pair), intent(out) :: r
    k = nint(x/pi_half%high)
    r = exact_product(-real(k, real64), pi_half%high)
    r = (r + x) - exact_product(real(k, real64), pi_half%low)
    r = r - real(k, real64)*(-1.4973849048591698e-33_real64)     ! the third part of pi/2
  end subroutine reduce

  pure subroutine turned(k, r, s, c)                 ! sine and cosine of k pi/2 + r
    integer, intent(in) :: k
    type(pair), intent(in) :: r
    type(pair), intent(out) :: s, c
    select case (iand(k, 3))
    case (0)
      s = sin_pair(r)
      c = cos_pair(r)
    case (1)
      s = cos_pair(r)
      c = -sin_pair(r)
    case (2)
      s = -sin_pair(r)
      c = -cos_pair(r)
    case default
      s = -cos_pair(r)
      c = sin_pair(r)
    end select
  end subroutine turned

  pure elemental function tan_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: r, s, c
    integer :: k
    if (.not. is_finite(x)) then
      y = not_a_number(x)
    else if (abs(x) < tiny_argument) then
      y = x + x**3/3
    else if (abs(x) < 1.0e6_real64) then
      call reduce(x, k, r)
      call turned(k, r, s, c)
      y = value(s/c)
    else
      y = sin_r8(x)/cos_r8(x)
    end if
  end function tan_r8

  pure subroutine turn_degrees(x, s, c)              ! nothing is rounded before the product with pi/180
    real(real64), intent(in) :: x
    type(pair), intent(out) :: s, c
    real(real64) :: rest
    integer :: k
    rest = mod(x, 360.0_real64)
    k = nint(rest/90)
    call turned(k, degree*(rest - 90*k), s, c)
  end subroutine turn_degrees

  pure subroutine turn_halves(x, s, c)
    real(real64), intent(in) :: x
    type(pair), intent(out) :: s, c
    real(real64) :: rest
    integer :: k
    rest = mod(x, 2.0_real64)
    k = nint(2*rest)
    call turned(k, pi*(rest - 0.5_real64*k), s, c)
  end subroutine turn_halves

  pure elemental function sind_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_degrees(x, s, c)
    y = value(s)
    if (y == 0) y = sign(y, x)*value(c)              ! gfortran's sign: sind(180.) is -0
  end function sind_r8

  pure elemental function cosd_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_degrees(x, s, c)
    y = value(c)
    if (y == 0) y = 0                                ! without a sign
  end function cosd_r8

  pure elemental function tand_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_degrees(x, s, c)
    if (value(s) == 0 .or. value(c) == 0) then       ! the sign of 0 and of the infinite value
      y = sind_r8(x)/cosd_r8(x)
    else
      y = quotient(s, c)
    end if
  end function tand_r8

  pure elemental function sinpi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_halves(x, s, c)
    y = value(s)
    if (y == 0) y = sign(y, x)
  end function sinpi_r8

  pure elemental function cospi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_halves(x, s, c)
    y = value(c)
    if (y == 0) y = 0                                ! without a sign
  end function cospi_r8

  pure elemental function tanpi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    y = not_a_number(x)
    if (.not. is_finite(x)) return
    call turn_halves(x, s, c)
    if (value(s) == 0 .or. value(c) == 0) then
      y = sinpi_r8(x)/cospi_r8(x)
    else
      y = quotient(s, c)
    end if
  end function tanpi_r8

  pure elemental function quotient(s, c) result(y)   ! c can be 0
    type(pair), intent(in) :: s, c
    real(real64) :: y
    y = s%high/c%high
    if (is_finite(y)) y = value(s/c)
  end function quotient

  !> The angle of the point (x, y), both finite and not both 0
  pure elemental function angle(y, x) result(a)
    real(real64), intent(in) :: y, x
    type(pair) :: a
    real(real64) :: u, v, larger, smaller
    u = abs(x)
    v = abs(y)
    if (max(u, v) > 2.0_real64**900) then            ! products inside the division stay finite
      u = u*2.0_real64**(-200)
      v = v*2.0_real64**(-200)
    else if (max(u, v) < 2.0_real64**(-700)) then
      u = u*2.0_real64**300
      v = v*2.0_real64**300
    end if
    larger = max(u, v)
    smaller = min(u, v)
    if (smaller <= larger*2.0_real64**(-200)) then
      a = pair(smaller/larger, 0.0_real64)
    else
      a = atan_pair(pair(smaller, 0.0_real64)/larger)
    end if
    if (v > u) a = pi_half - a
    if (sign(1.0_real64, x) < 0) a = pi - a
    if (sign(1.0_real64, y) < 0) a = -a
  end function angle

  pure elemental function atan2_pair(y, x) result(a)
    real(real64), intent(in) :: y, x
    type(pair) :: a
    real(real64) :: u, v
    u = x
    v = y
    if (.not. (x == x .and. y == y)) then
      a = pair(x + y, 0.0_real64)
      return
    end if
    if (.not. (is_finite(x) .and. is_finite(y))) then            ! the direction of the infinite ones
      u = sign(merge(0.0_real64, 1.0_real64, is_finite(x)), x)
      v = sign(merge(0.0_real64, 1.0_real64, is_finite(y)), y)
    else if (abs(x) <= 0 .and. abs(y) <= 0) then
      u = sign(1.0_real64, x)
    end if
    a = angle(v, u)
  end function atan2_pair

  pure elemental function atan2_r8(y, x) result(z)
    real(real64), intent(in) :: y, x
    real(real64) :: z
    z = value(atan2_pair(y, x))
    if (abs(z) <= 0) z = sign(z, y)
  end function atan2_r8

  pure elemental function atan2d_r8(y, x) result(z)
    real(real64), intent(in) :: y, x
    real(real64) :: z
    z = value(atan2_pair(y, x)*per_degree)
    if (abs(z) <= 0) z = sign(z, y)
  end function atan2d_r8

  pure elemental function atan2pi_r8(y, x) result(z)
    real(real64), intent(in) :: y, x
    real(real64) :: z
    z = value(atan2_pair(y, x)*per_pi)
    if (abs(z) <= 0) z = sign(z, y)
  end function atan2pi_r8

  pure elemental function atan_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = atan2_r8(x, 1.0_real64)
  end function atan_r8

  pure elemental function atand_r8(y, x) result(z)
    real(real64), intent(in) :: y
    real(real64), intent(in), optional :: x
    real(real64) :: z
    if (present(x)) then
      z = atan2d_r8(y, x)
    else
      z = atan2d_r8(y, 1.0_real64)
    end if
  end function atand_r8

  pure elemental function atanpi_r8(y, x) result(z)
    real(real64), intent(in) :: y
    real(real64), intent(in), optional :: x
    real(real64) :: z
    if (present(x)) then
      z = atan2pi_r8(y, x)
    else
      z = atan2pi_r8(y, 1.0_real64)
    end if
  end function atanpi_r8

  pure elemental function other_side(x) result(c)    ! sqrt(1 - x**2)
    real(real64), intent(in) :: x
    type(pair) :: c
    c = root(exact_sum(1.0_real64, -x)*exact_sum(1.0_real64, x))
  end function other_side

  pure elemental function asin_pair(x) result(a)
    real(real64), intent(in) :: x
    type(pair) :: a
    if (.not. abs(x) <= 1) then
      a = pair(not_a_number(x), 0.0_real64)
    else if (abs(x) < tiny_argument) then
      a = exact_sum(x, x**3/6)
    else if (abs(x) < 0.7_real64) then
      a = atan_pair(pair(x, 0.0_real64)/other_side(x))
    else
      a = pi_half - atan_pair(other_side(x)/abs(x))
      if (x < 0) a = -a
    end if
  end function asin_pair

  pure elemental function acos_pair(x) result(a)
    real(real64), intent(in) :: x
    type(pair) :: a
    if (.not. abs(x) <= 1) then
      a = pair(not_a_number(x), 0.0_real64)
    else if (abs(x) < 0.7_real64) then
      a = pi_half - asin_pair(x)
    else
      a = atan_pair(other_side(x)/abs(x))
      if (x < 0) a = pi - a
    end if
  end function acos_pair

  pure elemental function asin_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(asin_pair(x))
    if (abs(x) <= 0) y = x
  end function asin_r8

  pure elemental function acos_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(acos_pair(x))
  end function acos_r8

  pure elemental function asind_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(asin_pair(x)*per_degree)
  end function asind_r8

  pure elemental function acosd_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(acos_pair(x)*per_degree)
  end function acosd_r8

  pure elemental function asinpi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(asin_pair(x)*per_pi)
  end function asinpi_r8

  pure elemental function acospi_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = value(acos_pair(x)*per_pi)
  end function acospi_r8

  ! ------ Hyperbolic functions

  pure elemental function sinh_pair(x) result(s)     ! abs(x) < 700
    real(real64), intent(in) :: x
    type(pair) :: s, term, square
    integer :: i
    if (abs(x) > 0.3_real64) then
      s = exp_pair(pair(x, 0.0_real64))
      s = times_power(s - one/s, -1)
      return
    end if
    square = exact_product(x, x)
    s = pair(x, 0.0_real64)
    term = s
    do i = 2, 30, 2
      term = (term*square)/real(i*(i + 1), real64)
      s = s + term
      if (abs(term%high) <= abs(s%high)*1.0e-34_real64) exit
    end do
  end function sinh_pair

  pure elemental function cosh_pair(x) result(c)
    real(real64), intent(in) :: x
    type(pair) :: c
    c = exp_pair(pair(abs(x), 0.0_real64))
    c = times_power(c + one/c, -1)
  end function cosh_pair

  pure elemental function sinh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (.not. is_finite(x) .or. abs(x) <= 0) then
      y = x
    else if (abs(x) < 1.0e-150_real64) then
      y = x
    else if (abs(x) < 700) then
      y = value(sinh_pair(x))
    else
      y = sign(large_cosh(abs(x)), x)
    end if
  end function sinh_r8

  pure elemental function cosh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (.not. is_finite(x)) then
      y = x*x
    else if (abs(x) < 700) then
      y = value(cosh_pair(x))
    else
      y = large_cosh(abs(x))
    end if
  end function cosh_r8

  pure elemental function large_cosh(x) result(y)    ! exp(x)/2
    real(real64), intent(in) :: x
    real(real64) :: y
    if (x > 711) then
      y = x*huge(x)
    else
      y = value(exp_pair(exact_sum(x, -100.0_real64)))
      y = value((exp_pair(exact_sum(x, -100.0_real64))*exp_pair(pair(50.0_real64, 0.0_real64)))*2.0_real64**(-10))
      y = y*(exp_r8(50.0_real64)*2.0_real64**9)
    end if
  end function large_cosh

  pure elemental function tanh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (abs(x) > 22) then
      y = sign(1.0_real64, x)
    else if (abs(x) < 1.0e-150_real64) then
      y = x
    else if (x == x) then
      y = value(sinh_pair(x)/cosh_pair(x))
    else
      y = x + x
    end if
  end function tanh_r8

  pure elemental function asinh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: a
    a = abs(x)
    if (.not. is_finite(x) .or. a < 1.0e-150_real64) then
      y = x
    else if (a < tiny_argument) then
      y = x - x**3/6
    else if (a < 1.0e100_real64) then
      y = sign(value(log_pair(root(exact_product(a, a) + 1.0_real64) + a)), x)
    else
      y = sign(value(log_pair(pair(a, 0.0_real64)) + ln2), x)
    end if
  end function asinh_r8

  pure elemental function acosh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (.not. x >= 1) then
      y = not_a_number(x)
    else if (.not. is_finite(x)) then
      y = x
    else if (x < 1.0e100_real64) then
      y = value(log_pair(root(exact_sum(x, -1.0_real64)*exact_sum(x, 1.0_real64)) + x))
    else
      y = value(log_pair(pair(x, 0.0_real64)) + ln2)
    end if
  end function acosh_r8

  pure elemental function atanh_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (abs(x) < tiny_argument) then
      y = x + x**3/3
    else if (abs(x) < 1) then
      y = value(times_power(log_pair(exact_sum(1.0_real64, x)/exact_sum(1.0_real64, -x)), -1))
    else if (abs(x) <= 1) then
      y = x*huge(x)*2
    else
      y = not_a_number(x)
    end if
  end function atanh_r8

  ! ------ Logarithm to the base 10, distance

  pure elemental function log10_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (x > 0 .and. is_finite(x)) then
      y = value(log_pair(pair(x, 0.0_real64))*per_log_10)
    else
      y = log_r8(x)
    end if
  end function log10_r8

  pure elemental function hypot_r8(x, y) result(z)
    real(real64), intent(in) :: x, y
    real(real64) :: z
    real(real64) :: a, b, factor
    a = max(abs(x), abs(y))
    b = min(abs(x), abs(y))
    if (.not. (is_finite(x) .and. is_finite(y))) then
      z = abs(x) + abs(y)
      if (abs(x) > huge(x) .or. abs(y) > huge(y)) z = abs(merge(x, y, abs(x) > huge(x)))
      return
    end if
    z = a
    if (b <= a*2.0_real64**(-60)) return
    factor = 1
    if (a > 2.0_real64**500) factor = 2.0_real64**(-600)
    if (b < 2.0_real64**(-450)) factor = 2.0_real64**600
    if (a > 2.0_real64**500) factor = 2.0_real64**(-600)
    a = a*factor
    b = b*factor
    z = value(root(exact_product(a, a) + exact_product(b, b)))/factor
  end function hypot_r8

  ! ------ Gamma function

  !> log(gamma(z)) by Stirling's series, z >= 30
  pure elemental function stirling(z) result(s)
    type(pair), intent(in) :: z
    type(pair) :: s, square, w
    real(real64), parameter :: up(13) = [1.0_real64, -1.0_real64, 1.0_real64, -1.0_real64, 1.0_real64, -691.0_real64, 1.0_real64, &
      -3617.0_real64, 43867.0_real64, -174611.0_real64, 77683.0_real64, -236364091.0_real64, 657931.0_real64]
    real(real64), parameter :: down(13) = [12.0_real64, 360.0_real64, 1260.0_real64, 1680.0_real64, 1188.0_real64, &
        360360.0_real64, &
      156.0_real64, 122400.0_real64, 244188.0_real64, 125400.0_real64, 5796.0_real64, 1506960.0_real64, 300.0_real64]
    integer :: i
    w = one/z
    square = w*w
    s = pair(up(13), 0.0_real64)/down(13)
    do i = 12, 1, -1
      s = s*square + pair(up(i), 0.0_real64)/down(i)
    end do
    s = s*w + half_log_2_pi - z + (z - 0.5_real64)*log_pair(z)
  end function stirling

  !> gamma(x) = gamma(z)/below with z >= 30, x > 0
  pure subroutine move_up(x, z, below)
    real(real64), intent(in) :: x
    type(pair), intent(out) :: z, below
    z = pair(x, 0.0_real64)
    below = one
    do while (z%high < 30)
      below = below*z
      z = z + 1.0_real64
    end do
  end subroutine move_up

  pure elemental function gamma_pair(x) result(g)    ! 0 < x < 171.7
    real(real64), intent(in) :: x
    type(pair) :: g, z, below
    integer :: i
    if (abs(x - anint(x)) <= 0) then
      g = one
      do i = 2, nint(x) - 1
        g = g*real(i, real64)
      end do
    else
      call move_up(x, z, below)
      g = exp_pair(stirling(z) - 10.0_real64)/below*exp_pair(pair(10.0_real64, 0.0_real64))
    end if
  end function gamma_pair

  pure elemental function gamma_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c
    if (.not. is_finite(x)) then
      y = x
      if (x < 0) y = not_a_number(x)
    else if (abs(x) < 1.0e-17_real64) then
      y = 1/x
    else if (x > 171.7_real64) then
      y = x*huge(x)
    else if (x > 0) then
      y = value(gamma_pair(x))
    else if (abs(x - aint(x)) <= 0) then
      y = not_a_number(x)
    else if (x < -184) then
      y = sign(0.0_real64, sinpi_r8(x))
    else                                             ! gamma(x) gamma(1 - x) = pi/sin(pi x)
      call turn_halves(x, s, c)
      if (1 - x < 171) then
        y = value(pi/(s*(gamma_pair(-x)*(-x))))
      else
        y = value((pi/s)*exp_pair(-stirling(exact_sum(1.0_real64, -x))))
      end if
    end if
  end function gamma_r8

  pure elemental function log_gamma_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: s, c, z, below
    if (.not. is_finite(x)) then
      y = abs(x)
    else if (abs(x) < 1.0e-17_real64) then
      y = -log_r8(abs(x))
    else if (x > 1.0e30_real64) then
      y = x*(log_r8(x) - 1)
    else if (x > 0) then
      call move_up(x, z, below)
      y = value(stirling(z) - log_pair(below))
    else if (abs(x - aint(x)) <= 0) then
      y = -x*huge(x)*2
    else
      call turn_halves(x, s, c)
      if (s%high < 0) s = -s
      call move_up(1 - x, z, below)
      y = value(log_pair(pi/s) - (stirling(z) - log_pair(below)))
    end if
  end function log_gamma_r8

  ! ------ Error function

  !> erf(x) = 2/sqrt(pi) exp(-x**2) (x + 2 x**3/3 + 4 x**5/15 + ...). All terms have the same sign
  pure elemental function erf_pair(x) result(s)      ! 0 <= x < 6
    real(real64), intent(in) :: x
    type(pair) :: s, term, square
    integer :: i
    square = exact_product(x, x)
    term = pair(x, 0.0_real64)
    s = term
    do i = 1, 200
      term = (term*times_power(square, 1))/real(2*i + 1, real64)
      s = s + term
      if (term%high <= s%high*1.0e-34_real64) exit
    end do
    s = s*exp_pair(-square)*two_by_root_pi
  end function erf_pair

  !> exp(x**2) erfc(x) as a continued fraction, x >= 5
  pure elemental function scaled_pair(x) result(s)
    real(real64), intent(in) :: x
    type(pair) :: s
    integer :: i
    s = pair(x, 0.0_real64)
    do i = 70, 1, -1
      s = pair(0.5_real64*i, 0.0_real64)/s + x
    end do
    s = times_power(two_by_root_pi, -1)/s
  end function scaled_pair

  pure elemental function erf_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (abs(x) < 1.0e-150_real64) then
      y = x*two_by_root_pi%high
    else if (abs(x) < 6) then
      y = sign(value(erf_pair(abs(x))), x)
    else if (x == x) then
      y = sign(1.0_real64, x)
    else
      y = x + x
    end if
  end function erf_r8

  pure elemental function erfc_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    if (x < -6) then
      y = 2
    else if (x < 0) then
      y = value(erf_pair(-x) + 1.0_real64)
    else if (x < 5) then
      y = value(one - erf_pair(x))
    else if (x < 27.3_real64) then
      y = value(scaled_pair(x)*exp_pair(-exact_product(x, x)))
    else if (x == x) then
      y = 0
    else
      y = x + x
    end if
  end function erfc_r8

  !> exp(x**2) erfc(x). Its Taylor series around the middle c of the sixteenth of x follows from f' = 2 x f - 2/sqrt(pi)
  pure elemental function erfc_scaled_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: c, d, part, sum, term, before, next
    type(pair) :: product
    integer :: i, k
    if (x < -26.7_real64) then
      y = huge(x)*abs(x)
    else if (x < -6) then
      y = value(times_power(exp_pair(exact_product(x, x)), 1))
    else if (x < 0) then
      y = value((erf_pair(-x) + 1.0_real64)*exp_pair(exact_product(x, x)))
    else if (x < 10) then
      k = int(16*x) + 1
      c = (k - 0.5_real64)/16
      d = x - c
      before = scaled_high(k)
      term = scaled_slope(k)*d
      sum = scaled_low(k)
      part = term
      do i = 2, 9
        next = 2*d*(c*term + d*before)/i
        before = term
        term = next
        sum = sum + term
      end do
      y = scaled_high(k) + part
      y = y + (((scaled_high(k) - y) + part) + sum)
    else if (x < 1.0e8_real64) then                  ! 1 - 1/(2 x**2) + 3/(2 x**2)**2 - 15/(2 x**2)**3 + ...
      part = 0.5_real64/(x*x)
      sum = 1
      do i = 14, 2, -1
        sum = 1 - (2*i - 1)*part*sum
      end do
      c = 0.5_real64*two_by_root_pi%high
      y = c/x
      product = exact_product(y, x)
      y = y + (((c - product%high) - product%low + 0.5_real64*two_by_root_pi%low)/x - y*part*sum)
    else if (x == x) then
      y = 0.5_real64*two_by_root_pi%high/x
    else
      y = x + x
    end if
  end function erfc_scaled_r8

  ! ------ Bessel functions (NIST Handbook of Mathematical Functions, chapter 10)

  !> The power series of J_n (10.2.2) for 0 <= x <= near_limit
  pure elemental function near_j(n, x) result(s)
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    type(pair) :: s, term, square
    integer :: k
    term = one
    do k = 1, n
      term = (term*(0.5_real64*x))/real(k, real64)
    end do
    square = -times_power(exact_product(x, x), -2)
    s = term
    do k = 1, 200
      term = (term*square)/(real(k, real64)*real(n + k, real64))
      s = s + term
      if (abs(term%high) <= abs(s%high)*1.0e-34_real64 .and. k > x) exit
    end do
  end function near_j

  !> The series of Y_0 and Y_1 (10.8.1) for 0 < x <= near_limit
  pure elemental function near_y(n, x) result(s)
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    type(pair) :: s, term, square, harmonic
    integer :: k
    square = -times_power(exact_product(x, x), -2)
    term = one
    if (n == 1) term = pair(0.5_real64*x, 0.0_real64)
    harmonic = zero                                  ! 1 + 1/2 + ... + 1/k, for n = 1 both sums
    if (n == 1) harmonic = one
    s = term*harmonic
    do k = 1, 200
      term = (term*square)/(real(k, real64)*real(n + k, real64))
      harmonic = harmonic + one/real(k, real64)
      if (n == 1) harmonic = harmonic + one/real(k + 1, real64)
      s = s + term*harmonic
      if (abs(term%high)*harmonic%high <= abs(s%high)*1.0e-34_real64 .and. k > x) exit
    end do
    if (n == 1) s = times_power(s, -1)
    s = (log_pair(pair(0.5_real64*x, 0.0_real64)) + euler)*near_j(n, x) - s
    if (n == 1) s = s - one/x
    s = times_power(s, 1)*per_pi
  end function near_y

  !> J_n and Y_n for n = 0, 1 and large x (10.17.3, 10.17.4)
  pure subroutine far_values(n, x, j, y)
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    type(pair), intent(out) :: j, y
    type(pair) :: p, q, term, s, c, r, u, v
    integer :: k, quarter
    p = one
    q = zero
    term = one
    do k = 1, merge(60, 0, x < 1.0e40_real64)
      s = (term*real(4*n*n - (2*k - 1)**2, real64))/(8*k*x)
      if (abs(s%high) > abs(term%high)) exit
      term = s
      select case (iand(k, 3))
      case (0)
        p = p + term
      case (1)
        q = q + term
      case (2)
        p = p - term
      case default
        q = q - term
      end select
      if (abs(term%high) < 1.0e-33_real64) exit
    end do
    if (x < 1.0e6_real64) then
      call reduce(x, quarter, r)
      call turned(quarter, r, s, c)
    else
      s = pair(sin_r8(x), 0.0_real64)
      c = pair(cos_r8(x), 0.0_real64)
    end if
    u = c + s                                        ! sqrt(2) times cosine and sine of x - pi/4
    v = s - c
    if (n == 1) then
      r = u
      u = v
      v = -r
    end if
    if (x < 1.0e200_real64) then
      r = root(per_pi/x)
    else                                             ! the division would overflow
      r = times_power(root(per_pi/(x*2.0_real64**(-300))), -150)
    end if
    j = r*(p*u - q*v)
    y = r*(p*v + q*u)
  end subroutine far_values

  pure subroutine both_values(n, x, j, y)            ! n = 0, 1 and x > 0
    integer, intent(in) :: n
    real(real64), intent(in) :: x
    type(pair), intent(out) :: j, y
    if (x > near_limit) then
      call far_values(n, x, j, y)
    else
      j = near_j(n, x)
      y = near_y(n, x)
    end if
  end subroutine both_values

  pure elemental function bessel_j0_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = bessel_jn_i8(0_int64, x)
  end function bessel_j0_r8

  pure elemental function bessel_j1_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = bessel_jn_i8(1_int64, x)
  end function bessel_j1_r8

  pure elemental function bessel_y0_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = bessel_yn_i8(0_int64, x)
  end function bessel_y0_r8

  pure elemental function bessel_y1_r8(x) result(y)
    real(real64), intent(in) :: x
    real(real64) :: y
    y = bessel_yn_i8(1_int64, x)
  end function bessel_y1_r8

  pure elemental function bessel_jn_i8(n, x) result(y)
    integer(int64), intent(in) :: n
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: before, now, after, ignored
    real(real64) :: a
    integer :: order, k
    a = abs(x)
    order = int(abs(n))
    y = 0
    if (.not. x == x) y = x + x
    if (.not. is_finite(x)) return
    if (a <= near_limit) then
      if (order < 400) y = value(near_j(order, a))
    else if (order <= a) then                        ! upwards from J_0 and J_1
      call far_values(0, a, before, ignored)
      call far_values(1, a, now, ignored)
      if (order == 0) now = before
      do k = 1, order - 1
        after = now*(2.0_real64*k)/a - before
        before = now
        now = after
      end do
      y = value(now)
    else
      y = below_j(order, a)
    end if
    if (btest(order, 0) .and. (x < 0 .neqv. n < 0)) y = -y
  end function bessel_jn_i8

  !> Downwards from an order where J is nearly 0, scaled by J_0 + 2 J_2 + 2 J_4 + ... = 1
  pure elemental function below_j(order, x) result(y)
    integer, intent(in) :: order
    real(real64), intent(in) :: x
    real(real64) :: y
    real(real64) :: before, now, after, total
    integer :: k
    before = 0
    now = 1.0e-290_real64
    total = 0
    y = 0
    do k = 2*(order + int(sqrt(100.0_real64*order))/2 + 10), 1, -1
      after = 2*k*now/x - before
      before = now
      now = after
      if (k - 1 == order) y = now
      if (btest(k, 0) .and. k > 1) total = total + 2*now
      if (abs(now) > 1.0e200_real64) then
        now = now*1.0e-200_real64
        before = before*1.0e-200_real64
        total = total*1.0e-200_real64
        y = y*1.0e-200_real64
      end if
    end do
    y = y/(total + now)
  end function below_j

  pure elemental function bessel_yn_i8(n, x) result(y)
    integer(int64), intent(in) :: n
    real(real64), intent(in) :: x
    real(real64) :: y
    type(pair) :: before, now, after, ignored
    integer :: order, k
    if (x <= 0) then
      y = -1/abs(x)
      if (x < 0) y = not_a_number(x)
      return
    end if
    y = 0
    if (.not. x == x) y = x + x
    if (.not. is_finite(x)) return
    order = int(abs(n))
    call both_values(0, x, ignored, before)
    now = before
    if (order > 0) call both_values(1, x, ignored, now)
    do k = 1, order - 1
      after = now*(2.0_real64*k)/x - before
      before = now
      now = after
      if (.not. is_finite(now%high)) exit
    end do
    y = now%high
    if (is_finite(y)) y = value(now)
    if (n < 0 .and. btest(order, 0)) y = -y
  end function bessel_yn_i8

end module fortrt_mathematics
