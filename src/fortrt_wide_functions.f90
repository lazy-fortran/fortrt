!> Intrinsic functions for real numbers of kind 16, which serve kind 10 too. The results are right up to the last digits of
!> kind 16.
module fortrt_wide_functions
  use, intrinsic :: iso_fortran_env, only: int32, int64, real64
  use fortrt_mathematics, only: atan_r8
  implicit none
  private
  integer, parameter :: r16 = 16, r10 = selected_real_kind(18)         ! 10, or 16 where gfortran has no kind 10, as on ARM
  public :: exp_r16, log_r16, log10_r16, sin_r16, cos_r16, tan_r16, cotan_r16, asin_r16, acos_r16, atan_r16, atan2_r16, &
            sinh_r16, cosh_r16, tanh_r16, asinh_r16, acosh_r16, atanh_r16, hypot_r16, power_r16_i8, power_r16_r16, &
            gamma_r16, log_gamma_r16, erf_r16, erfc_r16, power_i16_i8, power_u16_u16, power_u8_u16, &
            mod_r16, modulo_r16, modulo_i16, dim_r16, dim_i16, aint_r16, anint_r16, nint_r16, floor_r16, ceiling_r16, &
            nint_long, floor_long, ceiling_long, &
            exponent_r16, fraction_r16, scale_r16, set_exponent_r16, spacing_r16, spacing_r10, rrspacing_r16, rrspacing_r10, &
            nearest_r16, nearest_r10, isnan_r16
  public :: sind_r16, cosd_r16, tand_r16, cotand_r16, sinpi_r16, cospi_r16, tanpi_r16, asind_r16, acosd_r16, atand_r16, &
            atan2d_r16, asinpi_r16, acospi_r16, atanpi_r16, atan2pi_r16, erfc_scaled_r16, bessel_j0_r16, bessel_j1_r16, &
            bessel_y0_r16, bessel_y1_r16, bessel_jn_r16, bessel_yn_r16
  public :: log_plus_1

  real(r16), parameter :: ln2 = 0.6931471805599453094172321214581765680755_r16, &
                          ln2_first = 0.693147180559945309417232121457981863566262059365096458163347_r16, &
                          ln2_rest = 1.947045092380749951587959573333273802785e-31_r16, &
                          ln10 = 2.302585092994045684017991454684364207601_r16
  real(r16), parameter :: pi = 3.141592653589793238462643383279502884197_r16, &
                          half_pi = 1.570796326794896619231321691639751442099_r16
  real(r16), parameter :: &                          ! products with integers are exact
                          half_pi_1 = 1.57079632679489661923131774608558487889287125227610886213370_r16, &
                          half_pi_2 = 3.94555416656320571344739975655362441121713439307782603692169e-24_r16, &
                          half_pi_3 = 1.168749472936440371891698078581757709185e-47_r16
  real(r16), parameter :: per_degree = 57.29577951308232087679815481410517033241_r16, &
                          degree = 0.01745329251994329576923690768488612713443_r16, &
                          euler_gamma = 0.5772156649015328606065120900824024310422_r16, &
                          half_log_2pi = 0.9189385332046727417803297364056176398614_r16, &
                          two_by_root_pi = 1.128379167095512573896158903121545171688_r16
  real(r16), parameter :: log_of_five_quarters = 0.223143551314209755766295090309834503374601086_r16, &
                          log_of_25_parts_of_32 = -0.246860077931525797884641940838507561326297963_r16
  real(r16), parameter :: inverse(40) = [ &
    1.000000000000000000000000000000000000000_r16, 0.5000000000000000000000000000000000000000_r16, &
    0.3333333333333333333333333333333333333333_r16, 0.2500000000000000000000000000000000000000_r16, &
    0.2000000000000000000000000000000000000000_r16, 0.1666666666666666666666666666666666666667_r16, &
    0.1428571428571428571428571428571428571429_r16, 0.1250000000000000000000000000000000000000_r16, &
    0.1111111111111111111111111111111111111111_r16, 0.1000000000000000000000000000000000000000_r16, &
    0.09090909090909090909090909090909090909091_r16, 0.08333333333333333333333333333333333333333_r16, &
    0.07692307692307692307692307692307692307692_r16, 0.07142857142857142857142857142857142857143_r16, &
    0.06666666666666666666666666666666666666667_r16, 0.06250000000000000000000000000000000000000_r16, &
    0.05882352941176470588235294117647058823529_r16, 0.05555555555555555555555555555555555555556_r16, &
    0.05263157894736842105263157894736842105263_r16, 0.05000000000000000000000000000000000000000_r16, &
    0.04761904761904761904761904761904761904762_r16, 0.04545454545454545454545454545454545454545_r16, &
    0.04347826086956521739130434782608695652174_r16, 0.04166666666666666666666666666666666666667_r16, &
    0.04000000000000000000000000000000000000000_r16, 0.03846153846153846153846153846153846153846_r16, &
    0.03703703703703703703703703703703703703704_r16, 0.03571428571428571428571428571428571428571_r16, &
    0.03448275862068965517241379310344827586207_r16, 0.03333333333333333333333333333333333333333_r16, &
    0.03225806451612903225806451612903225806452_r16, 0.03125000000000000000000000000000000000000_r16, &
    0.03030303030303030303030303030303030303030_r16, 0.02941176470588235294117647058823529411765_r16, &
    0.02857142857142857142857142857142857142857_r16, 0.02777777777777777777777777777777777777778_r16, &
    0.02702702702702702702702702702702702702703_r16, 0.02631578947368421052631578947368421052632_r16, &
    0.02564102564102564102564102564102564102564_r16, 0.02500000000000000000000000000000000000000_r16]
  real(r16), parameter :: stirling(20) = [ &
    0.08333333333333333333333333333333333333333_r16, -0.002777777777777777777777777777777777777778_r16, &
    0.0007936507936507936507936507936507936507937_r16, -0.0005952380952380952380952380952380952380952_r16, &
    0.0008417508417508417508417508417508417508418_r16, -0.001917526917526917526917526917526917526918_r16, &
    0.006410256410256410256410256410256410256410_r16, -0.02955065359477124183006535947712418300654_r16, &
    0.1796443723688305731649384900158893966944_r16, -1.392432216905901116427432216905901116427_r16, &
    13.40286404416839199447895100069013112491_r16, -156.8482846260020173063651324520889738281_r16, &
    2193.103333333333333333333333333333333333_r16, -36108.77125372498935717326521924223073648_r16, &
    691472.2688513130671083952507756734675533_r16, -15238221.53940741619228336495888678051866_r16, &
    382900751.3914141414141414141414141414141_r16, -10882266035.78439108901514916552510537473_r16, &
    347320283765.0022522522522522522522522523_r16, -12369602142269.27445425171034927132488108_r16]
  real(r16), parameter :: by_gamma(36) = [ &         ! 1/gamma(1 + x) = 1 + x (by_gamma(1) + x (by_gamma(2) + ...
    0.5772156649015328606065120900824024310422_r16, -0.6558780715202538810770195151453904812798_r16, &
    -0.04200263503409523552900393487542981871139_r16, 0.1665386113822914895017007951021052357178_r16, &
    -0.04219773455554433674820830128918739130165_r16, -0.009621971527876973562114921672348198975363_r16, &
    0.007218943246663099542395010340446572709905_r16, -0.001165167591859065112113971084018388666809_r16, &
    -0.0002152416741149509728157299630536478064782_r16, 0.0001280502823881161861531986263281643233949_r16, &
    -0.00002013485478078823865568939142102181838229_r16, -0.000001250493482142670657345359473833092242323_r16, &
    0.000001133027231981695882374129620330744943324_r16, -0.0000002056338416977607103450154130020572836513_r16, &
    0.000000006116095104481415817862498682855342867276_r16, 0.000000005002007644469222930055665048059991303045_r16, &
    -0.000000001181274570487020144588126565436505577739_r16, 0.0000000001043426711691100510491540332312250191401_r16, &
    0.000000000007782263439905071254049937311360777226068_r16, -0.000000000003696805618642205708187815878085766236571_r16, &
    5.100370287454475979015481322863231802727e-13_r16, -2.058326053566506783222429544855237419746e-14_r16, &
    -5.34812253942301798237001731872793994899e-15_r16, 1.226778628238260790158893846622422428165e-15_r16, &
    -1.181259301697458769513764586842297831212e-16_r16, 1.186692254751600332579777242928674071088e-18_r16, &
    1.412380655318031781555803947566709037086e-18_r16, -2.298745684435370206592478580633699260285e-19_r16, &
    1.714406321927337433383963370267257066813e-20_r16, 1.337351730493693114864781395122268022875e-22_r16, &
    -2.054233551766672789325025351355733796682e-22_r16, 2.736030048607999844831509904330982014865e-23_r16, &
    -1.73235644591051663905742845156477979907e-24_r16, -2.360619024499287287343450735427531007926e-26_r16, &
    1.864982941717294430718413161878666898946e-26_r16, -2.218095624207197204399716913626860379732e-27_r16]

  integer(int32), parameter :: two_by_pi(600) = [ &         ! its bits, 28 in each number
    170891318, 240010261, 44024437, 131200308, 232525238, 43358524, 70845471, 240214955, 233552982, 28779630, &
    61088989, 48236105, 49193117, 26352894, 31371723, 19507006, 243802975, 86948676, 139368903, 2536543, &
    132387737, 30816643, 87269193, 210001803, 199201411, 186644631, 268296281, 135261999, 18396576, 174923629, &
    57142514, 130746807, 83125238, 111042538, 47665787, 180874213, 253211600, 121239434, 86584998, 201023409, &
    33084880, 139854640, 74434486, 195817679, 197265839, 70655401, 238622229, 249961224, 106534997, 253010024, &
    67690493, 142626163, 41095264, 102061770, 121277590, 14842816, 147240060, 68797287, 215862912, 153781081, &
    206006457, 102541021, 183782677, 119080254, 174059632, 88047155, 243477549, 240097330, 131841075, 220655467, &
    31846281, 255467317, 212805617, 227012897, 151504834, 74119790, 223834835, 4406037, 207702873, 219792322, &
    206230548, 221011200, 12871640, 103641571, 162294192, 6435708, 220940666, 129291605, 58680301, 119017635, &
    264725714, 178087083, 225906567, 207837104, 128872785, 123095488, 228418483, 142911435, 36849528, 181805908, &
    95130096, 1772273, 234676639, 254910314, 31876629, 127485947, 181241847, 246900002, 144605990, 12576461, &
    206499987, 107795519, 98401761, 115227480, 153730530, 136499944, 140674261, 149041866, 207711792, 147553760, &
    84672890, 119403355, 234980161, 53371410, 137368712, 56332021, 133892831, 48832067, 77892918, 118544605, &
    178529786, 248406378, 172130475, 77190130, 174090231, 123503554, 171475910, 24671114, 94948091, 232222563, &
    174251195, 267710337, 148274194, 105237077, 57515181, 44574861, 102508412, 152179750, 4830305, 46422468, &
    72113289, 28462579, 24120020, 64283977, 43060575, 234667520, 214516206, 248410357, 65091599, 32293863, &
    187862924, 127141267, 65477659, 50933491, 72399297, 42498848, 179960658, 247632455, 49489846, 223677584, &
    175579646, 124491467, 51683687, 165837121, 144572233, 127199364, 242100595, 26831853, 142829045, 252640699, &
    189375622, 212100930, 120001317, 227391509, 166764123, 203764109, 60247921, 201666561, 12637824, 139155694, &
    46729892, 117630836, 38628314, 108918642, 75951857, 111126164, 149907739, 72438737, 253799667, 60301438, &
    79648390, 62021438, 231749076, 8358277, 43328860, 6567696, 226939684, 137524556, 96290580, 242111557, &
    202412214, 167062229, 107039184, 120016900, 98415547, 80049898, 25139319, 225135034, 41013910, 160869580, &
    207962442, 225108624, 144545925, 7482558, 171985216, 125268016, 254967744, 11039210, 77342307, 232809603, &
    232356211, 262405524, 70830176, 232669489, 164862248, 208723431, 191984573, 252193591, 22677509, 210993242, &
    153161997, 149426095, 134661311, 266014608, 59203973, 152413538, 196916763, 160024509, 67174479, 47327093, &
    77556590, 196813531, 178340002, 254183798, 137773875, 185146004, 15377317, 29532957, 183425777, 36068429, &
    203872711, 170760022, 201864176, 66514953, 147063481, 154234119, 188977490, 809923, 227297583, 88845766, &
    173843692, 221751094, 178153801, 44787778, 232646193, 166694006, 86554243, 131857579, 169534225, 98541998, &
    896944, 208031076, 191913683, 6629823, 90534831, 256358905, 112147431, 98538280, 50858687, 109864469, &
    212877410, 49946084, 228215603, 227482455, 10277742, 155340452, 199310162, 53680810, 252347988, 262521298, &
    15986876, 225991542, 261238856, 192639511, 143997548, 115502703, 966389, 139107255, 229395366, 111857615, &
    123850797, 19788209, 203004103, 128828378, 76048901, 234353792, 207814410, 211479773, 197510134, 232706079, &
    209259373, 187316773, 171551472, 9655213, 4553579, 70068606, 134527600, 131731114, 124392855, 187306518, &
    47939023, 233175806, 230203355, 243887222, 240110224, 108036158, 22472799, 260570375, 65176374, 123831832, &
    45001684, 229631923, 115792115, 157783387, 200479885, 126097119, 50606812, 120938789, 216468635, 147534077, &
    114031136, 10806380, 5901781, 172453665, 220276264, 73185609, 102174213, 107675986, 160658773, 12047646, &
    206508853, 258872292, 50715282, 243647410, 30630698, 27571976, 223026850, 32970468, 110688127, 254246915, &
    12768264, 228642127, 161108493, 60994314, 97711151, 162843610, 18680807, 230808475, 198277816, 27445852, &
    111182197, 86922496, 41877831, 260442081, 104902984, 222402270, 199783087, 232437285, 112412823, 201257733, &
    166460308, 258631848, 44344748, 72334584, 47809965, 127256564, 148164826, 104472671, 91900691, 253007160, &
    134222348, 210165105, 191753375, 90226449, 106223280, 117550256, 147655691, 38294865, 15708652, 57840955, &
    6959956, 12614620, 7128158, 16394574, 210546020, 32762078, 105368966, 77279678, 228342138, 81025143, &
    207500945, 64679996, 61580385, 138829685, 90135517, 46568046, 97708750, 222563906, 65128572, 73525757, &
    43990382, 130710562, 56170236, 98568333, 226491942, 175032061, 185340041, 57957756, 187356857, 225365371, &
    119793313, 29796815, 259913522, 163236277, 84937584, 229827108, 195511815, 233147096, 121815376, 218896513, &
    155609057, 103350646, 128580591, 234745669, 90400749, 152295916, 194750655, 211272743, 176364598, 250689221, &
    155544205, 146122932, 15518962, 227086900, 91682965, 103605198, 161190413, 111828587, 163750892, 207556938, &
    12574655, 81882427, 149080174, 42259689, 177950669, 32436169, 55764499, 154092577, 59542929, 185269377, &
    111456189, 136064900, 189085897, 156159010, 88982866, 181847744, 157388987, 141564516, 156669445, 170323538, &
    66122007, 252818932, 257736642, 230438126, 197348549, 233332830, 232372454, 133116818, 193035417, 190341564, &
    92150888, 55644222, 226789149, 232594477, 168921844, 103555543, 255170951, 182042708, 166701156, 268174934, &
    182951507, 102926626, 181636553, 57125608, 89358952, 43771850, 172021019, 20158734, 226137216, 90828978, &
    106592391, 261573768, 57483163, 59908426, 136819228, 261676191, 67458173, 205157601, 70170237, 262012511, &
    222685766, 125532844, 195702629, 86214699, 89891856, 141449606, 44177460, 121235171, 144525806, 88144713, &
    244674556, 168762506, 94130879, 177522113, 222100560, 263084763, 141317238, 37979451, 140646727, 153913185, &
    17282242, 169487488, 19657785, 2525321, 63409740, 78150619, 240919468, 82506790, 145129339, 261229867, &
    171334425, 54332284, 199083290, 73653543, 232658577, 160733845, 43680396, 241743085, 9570804, 80386126, &
    104343298, 58490418, 194050287, 94889814, 21008146, 19570101, 81258229, 18458027, 261840237, 260202973, &
    157295457, 111098564, 169486390, 233665146, 148085403, 142761010, 112570996, 116208640, 124783909, 99941453, &
    93329415, 31514943, 144386399, 56928497, 183137459, 150752490, 187413618, 118205379, 175328166, 5430580]

contains

  ! ------ Parts of a number

  pure function second_word(x) result(bits)          ! sign, exponent and the first 48 bits
    real(r16), intent(in) :: x
    integer(int64) :: bits, both(2)
    both = transfer(x, both)
    bits = both(2)
  end function second_word

  pure elemental function isnan_r16(x) result(answer)
    real(r16), intent(in) :: x
    logical :: answer
    answer = x /= x
  end function isnan_r16

  pure elemental function exponent_r16(x) result(e)  ! x = fraction 2**e with 1/2 <= abs(fraction) < 1
    real(r16), intent(in) :: x
    integer :: e
    e = int(iand(shiftr(second_word(x), 48), 32767_int64)) - 16382
    if (e == 16385) e = huge(e)
    if (e > -16382) return
    e = 0
    if (abs(x) > 0) e = int(iand(shiftr(second_word(x*2.0_r16**120), 48), 32767_int64)) - 16502
  end function exponent_r16

  pure function power_of_two(n) result(p)            ! for normal results
    integer(int64), intent(in) :: n
    real(r16) :: p
    p = transfer([0_int64, shiftl(n + 16383, 48)], p)
  end function power_of_two

  pure elemental function scale_r16(x, i) result(y)
    real(r16), intent(in) :: x
    integer(int64), intent(in) :: i
    real(r16) :: y
    integer(int64) :: n, step
    y = x
    n = max(-33000_int64, min(i, 33000_int64))
    do while (n < -16000 .and. exponent_r16(y) + n < -16200 .and. exponent_r16(y) > -16000)       ! only the last step may round
      step = max(n, -16000_int64 - exponent_r16(y))
      if (step == 0) exit
      y = y*power_of_two(max(step, -16000_int64))
      n = n - max(step, -16000_int64)
    end do
    do while (n /= 0)
      step = max(-16382_int64, min(n, 16383_int64))
      y = y*power_of_two(step)
      n = n - step
    end do
  end function scale_r16

  pure elemental function fraction_r16(x) result(f)
    real(r16), intent(in) :: x
    real(r16) :: f
    f = x
    if (.not. abs(x) <= huge(x)) f = (x - x)/(x - x)
    if (abs(x) <= huge(x) .and. abs(x) > 0) f = scale_r16(x, -int(exponent_r16(x), int64))
  end function fraction_r16

  pure elemental function set_exponent_r16(x, i) result(y)
    real(r16), intent(in) :: x
    integer(int64), intent(in) :: i
    real(r16) :: y
    y = scale_r16(fraction_r16(x), i)
  end function set_exponent_r16

  pure function distance(x, digits, least) result(y) ! to the next number of a kind with so many bits
    real(r16), intent(in) :: x
    integer, intent(in) :: digits, least             ! least: exponent of the smallest one
    real(r16) :: y
    y = 0
    if (abs(x) > 0) y = scale_r16(1.0_r16, int(max(exponent_r16(x) - digits, least), int64))
    if (.not. abs(x) > 0) y = scale_r16(1.0_r16, int(least, int64))
  end function distance

  pure elemental function spacing_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = x - x
    if (.not. abs(x) <= huge(x)) return
    y = max(distance(x, 113, -16494), tiny(x))
  end function spacing_r16

  pure elemental function spacing_r10(x) result(y)
    real(r10), intent(in) :: x
    real(r10) :: y
    y = x - x
    if (.not. abs(x) <= huge(x)) return
    y = max(real(distance(real(x, r16), 64, -16445), r10), tiny(x))
  end function spacing_r10

  pure elemental function rrspacing_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = abs(fraction_r16(x))*2.0_r16**113
  end function rrspacing_r16

  pure elemental function rrspacing_r10(x) result(y)
    real(r10), intent(in) :: x
    real(r10) :: y
    y = real(abs(fraction_r16(real(x, r16)))*2.0_r16**64, r10)
  end function rrspacing_r10

  pure elemental function nearest_r16(x, s) result(y)
    real(r16), intent(in) :: x, s
    real(r16) :: y
    y = x + sign(distance(x, 113, -16494), s)
    if (abs(fraction_r16(x)) <= 0.5_r16 .and. (x > 0 .neqv. s > 0)) y = x + sign(distance(x, 114, -16494), s)
    if (abs(x) <= huge(x)) return
    y = x
    if (abs(x) > huge(x) .and. (x > 0 .neqv. s > 0)) y = sign(huge(x), x)
  end function nearest_r16

  pure elemental function nearest_r10(x, s) result(y)
    real(r10), intent(in) :: x
    real(r16), intent(in) :: s                       ! of any kind
    real(r10) :: y
    real(r16) :: z
    z = x
    if (abs(x) <= huge(x)) then
      y = real(z + sign(distance(z, 64, -16445), s), r10)
      if (abs(fraction_r16(z)) <= 0.5_r16 .and. (x > 0 .neqv. s > 0)) y = real(z + sign(distance(z, 65, -16445), s), r10)
      return
    end if
    y = x
    if (abs(x) > huge(x) .and. (x > 0 .neqv. s > 0)) y = sign(huge(x), x)
  end function nearest_r10

  ! ------ Whole numbers

  pure elemental function aint_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    integer(int64) :: bits(2)
    integer :: places                                ! bits behind the point
    y = x
    places = 113 - exponent_r16(x)
    if (places <= 0 .or. .not. abs(x) <= huge(x)) return
    bits = transfer(x, bits)
    if (places >= 113) then
      bits(1) = 0
      bits(2) = iand(bits(2), shiftl(1_int64, 63))
    else if (places >= 64) then
      bits(1) = 0
      bits(2) = shiftl(shiftr(bits(2), places - 64), places - 64)
    else
      bits(1) = shiftl(shiftr(bits(1), places), places)
    end if
    y = transfer(bits, y)
  end function aint_r16

  pure elemental function anint_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = aint_r16(x)
    if (abs(x - y) >= 0.5_r16) y = y + sign(1.0_r16, x)
    y = sign(y, x)
  end function anint_r16

  pure elemental function nint_r16(x) result(i)
    real(r16), intent(in) :: x
    integer(int64) :: i
    i = int(anint_r16(x), int64)
  end function nint_r16

  pure elemental function nint_long(x) result(i)     ! nint(x, 16)
    real(r16), intent(in) :: x
    integer(16) :: i
    i = int(anint_r16(x), 16)
  end function nint_long

  pure elemental function floor_long(x) result(i)
    real(r16), intent(in) :: x
    integer(16) :: i
    i = int(x, 16)
    if (real(i, r16) > x) i = i - 1
  end function floor_long

  pure elemental function ceiling_long(x) result(i)
    real(r16), intent(in) :: x
    integer(16) :: i
    i = int(x, 16)
    if (real(i, r16) < x) i = i + 1
  end function ceiling_long

  pure elemental function floor_r16(x) result(i)
    real(r16), intent(in) :: x
    integer(int64) :: i
    i = int(x, int64)
    if (real(i, r16) > x) i = i - 1
  end function floor_r16

  pure elemental function ceiling_r16(x) result(i)
    real(r16), intent(in) :: x
    integer(int64) :: i
    i = int(x, int64)
    if (real(i, r16) < x) i = i + 1
  end function ceiling_r16

  pure elemental function mod_r16(a, b) result(r)    ! exact
    real(r16), intent(in) :: a, b
    real(r16) :: r, t, y
    y = abs(b)
    r = abs(a)
    if (.not. r <= huge(r) .or. .not. y > 0) then
      r = (a - a)/(a - a)
      return
    end if
    do while (r >= y)
      t = scale_r16(y, int(exponent_r16(r) - exponent_r16(y), int64))
      if (t > r) t = 0.5_r16*t
      r = r - t
    end do
    r = sign(r, a)
  end function mod_r16

  pure elemental function modulo_r16(a, b) result(r)
    real(r16), intent(in) :: a, b
    real(r16) :: r
    r = mod_r16(a, b)
    if (abs(r) > 0 .and. (r < 0 .neqv. b < 0)) r = r + b
    if (abs(r) <= 0) r = sign(r, b)
  end function modulo_r16

  pure elemental function modulo_i16(a, b) result(r)
    integer(16), intent(in) :: a, b
    integer(16) :: r
    r = mod(a, b)
    if (r /= 0 .and. (r < 0 .neqv. b < 0)) r = r + b
  end function modulo_i16

  pure elemental function dim_r16(a, b) result(r)
    real(r16), intent(in) :: a, b
    real(r16) :: r
    r = 0
    if (.not. a <= b) r = a - b
  end function dim_r16

  pure elemental function dim_i16(a, b) result(r)
    integer(16), intent(in) :: a, b
    integer(16) :: r
    r = 0
    if (a > b) r = a - b
  end function dim_i16

  ! ------ Powers, exp and log

  pure elemental function power_r16_i8(x, n) result(y)
    real(r16), intent(in) :: x
    integer(int64), intent(in) :: n
    real(r16) :: y, square
    integer(int64) :: rest
    y = 1
    square = x
    rest = n
    do while (rest /= 0)
      if (mod(rest, 2_int64) /= 0) y = y*square
      rest = rest/2
      if (rest /= 0) square = square*square
    end do
    if (n < 0) y = 1/y
  end function power_r16_i8

  pure elemental function power_i16_i8(x, n) result(y)
    integer(16), intent(in) :: x
    integer(int64), intent(in) :: n
    integer(16) :: y, square
    integer(int64) :: rest
    y = 1
    if (n < 0) then
      if (x /= 1) y = 0
      if (x == -1) y = 1 - 2*mod(-n, 2_int64)
      return
    end if
    square = x
    rest = n
    do while (rest /= 0)
      if (mod(rest, 2_int64) /= 0) y = y*square
      rest = rest/2
      if (rest /= 0) square = square*square
    end do
  end function power_i16_i8

  !> Integers without sign as the same bits
  pure elemental function power_u16_u16(x, n) result(y)
    integer(16), intent(in) :: x, n
    integer(16) :: y, square, rest
    y = 1
    square = x
    rest = n
    do while (rest /= 0)
      if (iand(rest, 1_16) == 1) y = y*square
      rest = shiftr(rest, 1)
      if (rest /= 0) square = square*square
    end do
  end function power_u16_u16

  pure elemental function power_u8_u16(x, n) result(y)
    integer(int64), intent(in) :: x
    integer(16), intent(in) :: n
    integer(int64) :: y
    integer(16) :: wide
    wide = power_u16_u16(int(x, 16), n)
    y = transfer(wide, y)                            ! the first bytes are the last bits
  end function power_u8_u16

  pure elemental function power_r16_r16(x, y) result(z)
    real(r16), intent(in) :: x, y
    real(r16) :: z
    if (abs(y) <= 64) then                           ! many products lose more digits than exp and log
      if (abs(y - int(y, int64)) <= 0) then
        z = power_r16_i8(x, int(y, int64))
        return
      end if
      if (x > 0) then                                ! exp loses digits with the size of its argument
        z = power_r16_i8(x, int(y, int64))
        if (z >= tiny(z) .and. z <= huge(z)) then
          z = z*exp_r16((y - int(y, int64))*log_r16(x))
          return
        end if
      end if
    end if
    if (.not. abs(x) > 0 .and. y > 0) then
      z = 0
    else if (x < 0 .and. abs(y) <= huge(y) .and. abs(y - aint_r16(y)) <= 0) then
      z = exp_r16(y*log_r16(-x))
      if (abs(mod_r16(y, 2.0_r16)) > 0) z = -z
    else
      z = exp_r16(y*log_r16(x))
    end if
  end function power_r16_r16

  pure elemental function exp_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, low
    y = x
    if (x /= x) return
    y = huge(x)
    if (x > 11357) y = y*y
    if (x < -11434) y = 0
    if (x > 11357 .or. x < -11434) return
    call find_exp(x, y, low)
  end function exp_r16

  pure subroutine find_exp(x, y, low)                ! y + low is closer than y
    real(r16), intent(in) :: x
    real(r16), intent(out) :: y, low
    real(r16) :: r, r_low, first, rest
    integer(int64) :: k
    integer :: n
    k = nint(real(x, real64)*1.4426950408889634_real64, int64)
    first = x - k*ln2_first
    r = first - k*ln2_rest
    r_low = (first - r) - k*ln2_rest
    rest = 1
    do n = 27, 2, -1
      rest = 1 + r*inverse(n)*rest
    end do
    rest = r*rest + r_low
    y = 1 + rest
    low = (1 - y) + rest + r_low*rest
    y = scale_r16(y, k)
    low = scale_r16(low, k)
  end subroutine find_exp

  pure elemental function log_plus_1(x) result(y)              ! log(1 + x) without a loss of digits
    real(r16), intent(in) :: x
    real(r16) :: y, one_more
    if (abs(x) < 0.1_r16) then
      y = log_near_1(x)
      return
    end if
    one_more = 1 + x
    y = log_r16(one_more)
    if (abs(x) < 1) y = y + (x - (one_more - 1))/one_more      ! what the sum has lost
  end function log_plus_1

  pure elemental function log_near_1(x) result(y)              ! log(1 + x), abs(x) < 0.16
    real(r16), intent(in) :: x
    real(r16) :: y, s, square
    integer :: n
    s = x/(2 + x)
    square = s*s
    y = 0
    do n = 29, 1, -2
      y = inverse(n) + square*y
    end do
    y = 2*s*y
  end function log_near_1

  pure elemental function log_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, m
    integer :: k
    if (.not. x > 0 .or. .not. x <= huge(x)) then
      y = x
      if (x < 0) y = (x - x)/(x - x)
      if (.not. abs(x) > 0) y = -1/abs(x)
      return
    end if
    k = exponent_r16(x)
    m = fraction_r16(x)
    if (m < 0.7_r16) then
      m = 2*m
      k = k - 1
    end if
    if (m > 1.1_r16) then
      y = log_of_five_quarters + log_near_1((m - 1.25_r16)/1.25_r16)
    else if (m < 0.9_r16) then
      y = log_of_25_parts_of_32 + log_near_1((m - 0.78125_r16)/0.78125_r16)
    else
      y = log_near_1(m - 1)
    end if
    y = k*ln2_first + (y + k*ln2_rest)
  end function log_r16

  pure elemental function log10_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    integer(int64) :: n
    y = log_r16(x)/ln10
    if (.not. abs(y) < 5000) return
    n = nint(y, int64)
    if (n > 0 .and. n <= 48) then                    ! exact powers of ten
      if (abs(x - power_r16_i8(10.0_r16, n)) <= 0) y = n
    end if
  end function log10_r16

  ! ------ Angles

  pure subroutine reduce(x, r, quadrant)
    real(r16), intent(in) :: x
    real(r16), intent(out) :: r
    integer, intent(out) :: quadrant
    real(r16) :: k
    if (abs(x) > 2.0_r16**33 .and. abs(x) <= huge(x)) then
      call reduce_large(x, r, quadrant)
      return
    end if
    k = anint_r16(x/half_pi)
    if (.not. abs(x) <= huge(x)) k = 0
    r = ((x - k*half_pi_1) - k*half_pi_2) - k*half_pi_3
    if (abs(k) <= 0) r = x                           ! -0 keeps its sign
    if (.not. abs(x) <= huge(x)) r = x - x
    quadrant = int(modulo_r16(k, 4.0_r16))
  end subroutine reduce

  !> The product with the bits of 2/pi that matter (M. Payne, R. Hanek, 1983)
  pure subroutine reduce_large(x, r, quadrant)
    real(r16), intent(in) :: x
    real(r16), intent(out) :: r
    integer, intent(out) :: quadrant
    integer(int64) :: part(0:5), limb(-12:1)
    real(r16) :: m
    integer :: e, i, j, q
    e = exponent_r16(x) - 113                        ! abs(x) = m 2**e with an integer m, or m 2**(28 q) with a shifted one
    q = e/28
    if (e < 0 .and. 28*q /= e) q = q - 1
    m = scale_r16(abs(fraction_r16(x)), int(113 + e - 28*q, int64))
    do j = 0, 5
      part(j) = int(mod_r16(m, 268435456.0_r16), int64)
      m = aint_r16(m/268435456)
    end do
    limb = 0                                         ! limb(i) counts 2**(28 i)
    do i = -12, 0
      do j = 0, 5
        if (j + q - i >= 1) limb(i) = limb(i) + part(j)*two_by_pi(j + q - i)
      end do
    end do
    do i = -12, 0
      limb(i + 1) = limb(i + 1) + shiftr(limb(i), 28)
      limb(i) = iand(limb(i), 268435455_int64)
    end do
    if (limb(-1) >= 134217728) then
      limb(0) = limb(0) + 1
      limb(-1) = limb(-1) - 268435456
    end if
    r = 0
    do i = -1, -12, -1
      r = r + scale_r16(real(limb(i), r16), 28_int64*i)
    end do
    r = r*half_pi
    quadrant = int(iand(limb(0), 3_int64))
    if (x > 0) return
    r = -r
    quadrant = modulo(-quadrant, 4)
  end subroutine reduce_large

  pure function sin_series(r) result(y)
    real(r16), intent(in) :: r
    real(r16) :: y
    y = r + sin_rest(r)
  end function sin_series

  pure function sin_rest(r) result(y)                ! sin(r) - r
    real(r16), intent(in) :: r
    real(r16) :: y, square
    integer :: n
    square = r*r
    y = 1
    do n = 28, 4, -2
      y = 1 - square*inverse(n)*inverse(n + 1)*y
    end do
    y = -r*square*inverse(6)*y
  end function sin_rest

  pure function cos_series(r) result(y)
    real(r16), intent(in) :: r
    real(r16) :: y
    y = 1 + cos_rest(r)
  end function cos_series

  pure function cos_rest(r) result(y)                ! cos(r) - 1
    real(r16), intent(in) :: r
    real(r16) :: y, square
    integer :: n
    square = r*r
    y = 1
    do n = 29, 3, -2
      y = 1 - square*inverse(n)*inverse(n + 1)*y
    end do
    y = -0.5_r16*square*y
  end function cos_rest

  pure subroutine multiply(a, b, high, low)          ! a*b = high + low (T. J. Dekker, 1971)
    real(r16), intent(in) :: a, b
    real(r16), intent(out) :: high, low
    real(r16), parameter :: splitter = 144115188075855873.0_r16      ! 2**57 + 1
    real(r16) :: a1, a2, b1, b2
    a1 = splitter*a
    a1 = a1 - (a1 - a)
    a2 = a - a1
    b1 = splitter*b
    b1 = b1 - (b1 - b)
    b2 = b - b1
    high = a*b
    low = ((a1*b1 - high) + a1*b2 + a2*b1) + a2*b2
  end subroutine multiply

  pure function quotient(a, a_low, b, b_low) result(q)         ! (a + a_low)/(b + b_low)
    real(r16), intent(in) :: a, a_low, b, b_low
    real(r16) :: q, high, low
    q = a/b
    call multiply(q, b, high, low)
    q = q + (((a - high) - low) + a_low - q*b_low)/b
  end function quotient

  pure elemental function sin_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, r
    integer :: quadrant
    call reduce(x, r, quadrant)
    if (mod(quadrant, 2) == 0) then
      y = sin_series(r)
    else
      y = cos_series(r)
    end if
    if (quadrant >= 2) y = -y
    if (.not. abs(x) > 0 .and. x >= 0) y = x         ! keeps the sign of zero
  end function sin_r16

  pure elemental function cos_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, r
    integer :: quadrant
    call reduce(x, r, quadrant)
    if (mod(quadrant, 2) == 0) then
      y = cos_series(r)
    else
      y = sin_series(r)
    end if
    if (quadrant == 1 .or. quadrant == 2) y = -y
  end function cos_r16

  pure elemental function tan_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, r, s, s_low, c, c_low
    integer :: quadrant
    call reduce(x, r, quadrant)
    y = r
    if (.not. abs(r) > 0) return
    s = sin_series(r)
    s_low = (r - s) + sin_rest(r)
    c = cos_series(r)
    c_low = (1 - c) + cos_rest(r)
    if (mod(quadrant, 2) == 0) y = quotient(s, s_low, c, c_low)
    if (mod(quadrant, 2) /= 0) y = -quotient(c, c_low, s, s_low)
  end function tan_r16

  pure elemental function cotan_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = 1/tan_r16(x)
  end function cotan_r16

  pure elemental function atan_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, inverse_of_x, low
    y = x
    if (.not. abs(x) > 1.0e-20_r16) return
    if (abs(x) <= 1) then
      call find_atan(x, 0.0_r16, y, low)
      y = y + low
    else
      y = sign(half_pi, x)
      if (abs(x) > huge(x)) return
      inverse_of_x = 1/x
      call multiply(inverse_of_x, x, y, low)
      call find_atan(inverse_of_x, ((1 - y) - low)*inverse_of_x, y, low)
      y = sign(half_pi_1, x) - y + (sign(half_pi_2, x) - low)
    end if
  end function atan_r16

  pure subroutine find_atan(x, x_low, y, y_low)      ! the result for kind 8 and a small correction
    real(r16), intent(in) :: x, x_low
    real(r16), intent(out) :: y, y_low
    real(r16) :: s, s_low, c, c_low, high, low, d
    y = atan_r8(real(x, real64))
    s = sin_series(y)
    s_low = (y - s) + sin_rest(y)
    c = cos_series(y)
    c_low = (1 - c) + cos_rest(y)
    call multiply(x, c, high, low)
    d = (((high - s) + low) + (x*c_low + x_low*c - s_low))/(c + x*s)
    y_low = d*(1 - d*d*inverse(3))
  end subroutine find_atan

  pure elemental function atan2_r16(y, x) result(a)
    real(r16), intent(in) :: y, x
    real(r16) :: a
    if (y /= y .or. x /= x) then
      a = x + y
    else if (.not. abs(y) > 0) then
      a = sign(0.0_r16, y)
      if (sign(1.0_r16, x) < 0) a = sign(pi, y)
    else if (abs(y) > huge(y) .and. abs(x) > huge(x)) then
      a = sign(half_pi/2, y)
      if (x < 0) a = sign(half_pi*1.5_r16, y)
    else if (abs(y) > abs(x)) then
      a = sign(half_pi, y) - atan_r16(x/y)
    else
      a = atan_r16(y/x)
      if (x < 0) a = a + sign(pi, y)
    end if
  end function atan2_r16

  pure elemental function asin_r16(x) result(y)      ! by the tangent, x/root(1 - x*x), or its inverse
    real(r16), intent(in) :: x
    real(r16) :: y, a, square, rest, low, root, root_low, high, t, t_low
    a = abs(x)
    y = x
    if (.not. a > 1.0e-20_r16) return
    y = atan2_r16(x, sqrt((1 - x)*(1 + x)))
    if (.not. a < 1) return
    call multiply(a, a, square, low)
    rest = 1 - square
    low = ((1 - rest) - square) - low
    root = sqrt(rest)
    call multiply(root, root, high, root_low)
    root_low = (((rest - high) - root_low) + low)/(2*root)
    if (a < 0.7_r16) then
      t = a/root
      call multiply(t, root, high, low)
      t_low = (((a - high) - low) - t*root_low)/root
      call find_atan(t, t_low, y, low)
      y = sign(y + low, x)
    else
      t = root/a
      call multiply(t, a, high, low)
      t_low = (((root - high) - low) + root_low)/a
      call find_atan(t, t_low, y, low)
      y = sign(half_pi_1 - y + (half_pi_2 - low), x)
    end if
  end function asin_r16

  pure elemental function acos_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = 2*atan2_r16(sqrt(1 - x), sqrt(1 + x))
  end function acos_r16

  ! ------ Hyperbolic functions

  pure elemental function sinh_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, square, low, other
    integer :: n
    if (abs(x) < 0.5_r16) then
      square = x*x
      y = 1
      do n = 24, 2, -2
        y = 1 + square*inverse(n)*inverse(n + 1)*y
      end do
      y = x*y
    else if (abs(x) < 11000) then
      call find_exp(abs(x), y, low)
      other = quotient(1.0_r16, 0.0_r16, y, low)
      square = y - other
      y = sign(0.5_r16*(square + (((y - square) - other) + low)), x)
    else
      y = exp_r16(0.5_r16*abs(x))                    ! in two steps, because exp(x) can be too large
      y = sign(0.5_r16*y*y - 0.5_r16/y/y, x)
    end if
  end function sinh_r16

  pure elemental function cosh_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, low, other, sum
    if (abs(x) < 11000) then
      call find_exp(abs(x), y, low)
      other = 1/y
      sum = y + other
      y = 0.5_r16*(sum + (((y - sum) + other) + low))
    else
      y = exp_r16(0.5_r16*abs(x))
      y = 0.5_r16*y*y + 0.5_r16/y/y
    end if
  end function cosh_r16

  pure elemental function tanh_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, low, other, above, below
    y = sign(1.0_r16, x)
    if (abs(x) >= 50) return
    if (.not. abs(x) >= 0.5_r16) then
      y = sinh_r16(x)/cosh_r16(x)
      return
    end if
    call find_exp(abs(x), y, low)
    other = quotient(1.0_r16, 0.0_r16, y, low)
    above = y - other
    below = y + other
    y = sign(quotient(above, ((y - above) - other) + low, below, ((y - below) + other) + low), x)
  end function tanh_r16

  pure elemental function asinh_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, a, square, low, one_more, root, sum
    a = abs(x)
    if (a > 1.0e30_r16) then
      y = log_r16(a) + ln2
    else if (a > 0.5_r16) then                       ! log(a + root), with what the root and the sum lose
      call multiply(a, a, square, low)
      one_more = 1 + square
      if (square > 1) low = low + ((square - one_more) + 1)
      if (.not. square > 1) low = low + ((1 - one_more) + square)
      root = sqrt(one_more)
      call multiply(root, root, square, sum)
      low = (((one_more - square) - sum) + low)/(2*root)
      sum = root + a
      low = low + ((root - sum) + a)
      y = log_r16(sum)
      call find_exp(y, one_more, root)
      y = y + (((sum - one_more) - root) + low)/sum
    else
      y = log_plus_1(a + a*a/(1 + sqrt(1 + a*a)))
    end if
    y = sign(y, x)
  end function asinh_r16

  pure elemental function acosh_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, t
    t = x - 1
    if (x > 1.0e30_r16) y = log_r16(x) + ln2
    if (.not. x > 1.0e30_r16) y = log_plus_1(t + sqrt(t*(2 + t)))
  end function acosh_r16

  pure elemental function atanh_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = sign(0.5_r16*log_plus_1(2*abs(x)/(1 - abs(x))), x)
  end function atanh_r16

  pure elemental function hypot_r16(x, y) result(r)
    real(r16), intent(in) :: x, y
    real(r16) :: r, a, b
    a = max(abs(x), abs(y))
    b = min(abs(x), abs(y))
    r = a
    if (a > huge(a) .or. .not. b > 0) then
      if (x /= x .and. .not. abs(y) > huge(y) .or. y /= y .and. .not. abs(x) > huge(x)) r = x + y
      return
    end if
    r = a*sqrt(1 + (b/a)**2)
    if (a > 1.0e-2000_r16 .and. a < 1.0e2000_r16) r = sqrt(a*a + b*b)
  end function hypot_r16

  ! ------ gamma and erf

  pure function log_gamma_positive(x) result(y)      ! Stirling's series behind some steps of gamma(x + 1) = x gamma(x)
    real(r16), intent(in) :: x
    real(r16) :: y, z, product, square, sum
    integer :: n
    product = 1
    z = x
    do while (z < 36)
      product = product*z
      z = z + 1
    end do
    square = 1/(z*z)
    sum = 0
    do n = 20, 1, -1
      sum = stirling(n) + square*sum
    end do
    y = (z - 0.5_r16)*log_r16(z) - z + half_log_2pi + sum/z
    if (x < 36) y = y - log_r16(product)
  end function log_gamma_positive

  pure function series_by_gamma(x) result(y)         ! (1/gamma(1 + x) - 1)/x for abs(x) <= 1/2
    real(r16), intent(in) :: x
    real(r16) :: y
    integer :: n
    y = 0
    do n = 36, 1, -1
      y = by_gamma(n) + x*y
    end do
  end function series_by_gamma

  pure function sin_of_pi(x) result(y)               ! sin(pi x)
    real(r16), intent(in) :: x
    real(r16) :: y, whole
    whole = anint_r16(x)
    y = sin_r16(pi*(x - whole))
    if (abs(mod_r16(whole, 2.0_r16)) > 0) y = -y
  end function sin_of_pi

  pure elemental recursive function gamma_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, z
    if (x > 1756) then
      y = huge(x)
      y = y*y
    else if (x >= 0.5_r16) then
      y = 1
      z = x
      do while (z > 1.5_r16)
        z = z - 1
        y = y*z
      end do
      z = z - 1
      y = y/(1 + z*series_by_gamma(z))
    else if (abs(x - aint_r16(x)) <= 0) then
      y = 1/x
      if (abs(x) > 0) y = (x - x)/(x - x)
    else
      y = pi/(sin_of_pi(x)*gamma_r16(1 - x))
    end if
  end function gamma_r16

  pure elemental recursive function log_gamma_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, z
    if (x > huge(x)) then
      y = x
    else if (x > 40) then
      y = log_gamma_positive(x)
    else if (x > 2.5_r16) then
      y = log_r16(gamma_r16(x))
    else if (x >= 0.5_r16) then
      z = x - 1
      y = 0
      if (x > 1.5_r16) then
        z = x - 2
        y = log_plus_1(z)
      end if
      y = y - log_plus_1(z*series_by_gamma(z))
    else if (abs(x - aint_r16(x)) <= 0 .or. abs(x) > huge(x)) then
      y = huge(x)
      y = y*y
    else
      y = log_r16(pi/abs(sin_of_pi(x))) - log_gamma_r16(1 - x)
    end if
  end function log_gamma_r16

  pure elemental recursive function erf_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, term, square
    integer :: n
    if (abs(x) > 2) then
      y = sign(1 - erfc_r16(abs(x)), x)
      return
    end if
    square = 2*x*x                                   ! exp(-x*x) times a series of positive terms
    term = x
    y = x
    n = 1
    do while (abs(term) > 1.0e-36_r16*abs(y))
      n = n + 2
      term = term*square/n
      y = y + term
    end do
    y = two_by_root_pi*exp_r16(-x*x)*y
  end function erf_r16

  pure elemental recursive function erfc_r16(x) result(y)      ! a continued fraction
    real(r16), intent(in) :: x
    real(r16) :: y, high
    integer :: n
    if (x <= 1) then
      y = 1 - erf_r16(x)
      return
    end if
    y = x
    do n = int(1600/(x*x)) + 20, 1, -1
      y = x + 0.5_r16*n/y
    end do
    high = aint_r16(x*2.0_r16**50)*2.0_r16**(-50)    ! its square is exact
    y = 0.5_r16*two_by_root_pi*exp_r16(-high*high)*exp_r16(-(x - high)*(x + high))/y
  end function erfc_r16

  pure elemental function erfc_scaled_r16(x) result(y)   ! exp(x*x) erfc(x)
    real(r16), intent(in) :: x
    real(r16) :: y
    integer :: n
    if (x <= 1) then
      y = exp_r16(x*x)*erfc_r16(x)
      return
    end if
    y = x
    if (x < 1.0e2000_r16) then
      do n = int(1600/(x*x)) + 20, 1, -1
        y = x + 0.5_r16*n/y
      end do
    end if
    y = 0.5_r16*two_by_root_pi/y
  end function erfc_scaled_r16

  ! ------ Angles in degrees and half turns

  pure subroutine turn(x, circle, per_unit, s, c)    ! sine and cosine, exact for quarters and at 1/12 and its multiples
    real(r16), intent(in) :: x, circle, per_unit
    real(r16), intent(out) :: s, c
    real(r16) :: r, k
    r = mod_r16(x, circle)
    k = anint_r16(4*r/circle)
    r = r - 0.25_r16*k*circle
    s = sin_series(r*per_unit)
    c = cos_series(r*per_unit)
    if (abs(12*r - circle) <= 0 .or. abs(12*r + circle) <= 0) s = sign(0.5_r16, r)
    if (abs(8*r - circle) <= 0 .or. abs(8*r + circle) <= 0) s = sign(c, r)
    r = s
    select case (modulo(int(k), 4))
    case (1)
      s = c
      c = -r
    case (2)
      s = -s
      c = -c
    case (3)
      s = -c
      c = r
    end select
    if (abs(s) <= 0) s = sign(0.0_r16, x)
    if (abs(s) <= 0 .and. circle > 2) s = s*c        ! gfortran's sign: sind(180.) is -0, but sinpi(1.) is 0
    if (abs(c) <= 0) c = 0
  end subroutine turn

  pure elemental function sind_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, c
    y = x - x
    if (abs(x) <= huge(x)) call turn(x, 360.0_r16, degree, y, c)
  end function sind_r16

  pure elemental function cosd_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, s
    y = x - x
    if (abs(x) <= huge(x)) call turn(x, 360.0_r16, degree, s, y)
  end function cosd_r16

  pure elemental function tand_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, s, c
    y = x - x
    if (.not. abs(x) <= huge(x)) return
    call turn(x, 360.0_r16, degree, s, c)
    y = s/c
  end function tand_r16

  pure elemental function cotand_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, s, c
    y = x - x
    if (.not. abs(x) <= huge(x)) return
    call turn(x, 360.0_r16, degree, s, c)
    y = c/s
  end function cotand_r16

  pure elemental function sinpi_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, c
    y = x - x
    if (abs(x) <= huge(x)) call turn(x, 2.0_r16, pi, y, c)
  end function sinpi_r16

  pure elemental function cospi_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, s
    y = x - x
    if (abs(x) <= huge(x)) call turn(x, 2.0_r16, pi, s, y)
  end function cospi_r16

  pure elemental function tanpi_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y, s, c
    y = x - x
    if (.not. abs(x) <= huge(x)) return
    call turn(x, 2.0_r16, pi, s, c)
    y = s/c
  end function tanpi_r16

  pure elemental function asind_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = asin_r16(x)*per_degree
  end function asind_r16

  pure elemental function acosd_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = acos_r16(x)*per_degree
  end function acosd_r16

  pure elemental function atand_r16(y, x) result(z)
    real(r16), intent(in) :: y
    real(r16), intent(in), optional :: x
    real(r16) :: z
    if (present(x)) then
      z = atan2_r16(y, x)*per_degree
    else
      z = atan_r16(y)*per_degree
    end if
  end function atand_r16

  pure elemental function atan2d_r16(y, x) result(z)
    real(r16), intent(in) :: y, x
    real(r16) :: z
    z = atan2_r16(y, x)*per_degree
  end function atan2d_r16

  pure elemental function asinpi_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = asin_r16(x)/pi
  end function asinpi_r16

  pure elemental function acospi_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = acos_r16(x)/pi
  end function acospi_r16

  pure elemental function atanpi_r16(y, x) result(z)
    real(r16), intent(in) :: y
    real(r16), intent(in), optional :: x
    real(r16) :: z
    if (present(x)) then
      z = atan2_r16(y, x)/pi
    else
      z = atan_r16(y)/pi
    end if
  end function atanpi_r16

  pure elemental function atan2pi_r16(y, x) result(z)
    real(r16), intent(in) :: y, x
    real(r16) :: z
    z = atan2_r16(y, x)/pi
  end function atan2pi_r16

  ! ------ Bessel functions (M. Abramowitz, I. Stegun, 9.1.27, 9.1.88, 9.2.5)

  !> J(order, x) and Y(order, x) of orders 0 and 1 for x > 100 (Hankel's expansion)
  pure subroutine expand_bessel(order, x, j, y)
    integer, intent(in) :: order
    real(r16), intent(in) :: x
    real(r16), intent(out) :: j, y
    real(r16) :: term, p, q, s, c, sine, cosine
    integer :: k
    p = 0
    q = 0
    term = 1
    do k = 0, 100
      if (mod(k, 4) == 0) p = p + term
      if (mod(k, 4) == 1) q = q + term
      if (mod(k, 4) == 2) p = p - term
      if (mod(k, 4) == 3) q = q - term
      if (abs(term) < 1.0e-37_r16) exit
      term = term*(4*order*order - (2*k + 1)**2)/((k + 1)*8*x)
    end do
    sine = sin_r16(x)
    cosine = cos_r16(x)
    if (order == 0) then                             ! of x - pi/4 and x - 3 pi/4 times the square root of 2
      c = cosine + sine
      s = sine - cosine
    else
      c = sine - cosine
      s = -sine - cosine
    end if
    j = (p*c - q*s)/sqrt(pi*x)
    y = (p*s + q*c)/sqrt(pi*x)
  end subroutine expand_bessel

  !> Backwards from an order where J is nearly 0 (J. Miller). x > 0
  pure subroutine descend(order, x, j, y0, y1)
    integer, intent(in) :: order
    real(r16), intent(in) :: x
    real(r16), intent(out) :: j, y0, y1
    real(r16) :: above, here, below, total, even, odd, first, sign_of
    integer :: k, start
    start = 2*((max(order, int(x)) + 60 + int(12*max(real(order), real(x))**0.4))/2)
    above = 0
    here = 1.0e-4000_r16
    total = 0
    even = 0
    odd = 0
    j = 0
    first = 0
    do k = start, 1, -1                              ! here: J(k)
      if (k == order) j = here
      if (k == 1) first = here
      sign_of = 1
      if (mod(k/2, 2) == 1) sign_of = -1
      if (mod(k, 2) == 0) then
        total = total + 2*here
        even = even + sign_of*here/(k/2)
      else if (k > 1) then
        odd = odd + sign_of*here*k/(real(k/2, r16)*(k/2 + 1))
      end if
      below = 2*k/x*here - above
      above = here
      here = below
      if (abs(here) > 1.0e4000_r16) then
        here = here*1.0e-4000_r16
        above = above*1.0e-4000_r16
        total = total*1.0e-4000_r16
        even = even*1.0e-4000_r16
        odd = odd*1.0e-4000_r16
        j = j*1.0e-4000_r16
        first = first*1.0e-4000_r16
      end if
    end do
    if (order == 0) j = here
    total = total + here
    j = j/total
    y0 = 2/pi*((log_r16(0.5_r16*x) + euler_gamma)*(here/total) - 2*(even/total))
    y1 = 2/pi*((log_r16(0.5_r16*x) + euler_gamma - 1)*(first/total) - (here/total)/x - odd/total)
  end subroutine descend

  pure elemental function bessel_jn_r16(n, x) result(y)
    integer(int64), intent(in) :: n
    real(r16), intent(in) :: x
    real(r16) :: y, a, other, before, next
    integer :: order, k
    order = int(abs(n))
    a = abs(x)
    if (.not. a <= huge(a)) then
      y = 0
      if (x /= x) y = x
    else if (.not. a > 0) then
      y = 0
      if (order == 0) y = 1
    else if (a > 100 .and. order < a) then
      call expand_bessel(0, a, before, other)
      y = before
      if (order > 0) call expand_bessel(1, a, y, other)
      do k = 1, order - 1
        next = 2*k/a*y - before
        before = y
        y = next
      end do
    else
      call descend(order, a, y, before, other)
    end if
    if (mod(order, 2) == 1 .and. (x < 0 .neqv. n < 0)) y = -y
  end function bessel_jn_r16

  pure elemental function bessel_yn_r16(n, x) result(y)
    integer(int64), intent(in) :: n
    real(r16), intent(in) :: x
    real(r16) :: y, other, before, next
    integer :: order, k
    order = int(abs(n))
    if (.not. x > 0 .or. .not. x <= huge(x)) then
      y = 0
      if (x /= x) y = x
      if (x < 0) y = (x - x)/(x - x)
      if (.not. abs(x) > 0) y = -1/abs(x)
      return
    end if
    if (x > 100) then
      call expand_bessel(0, x, other, before)
      call expand_bessel(1, x, other, y)
    else
      call descend(0, x, other, before, y)
    end if
    if (order == 0) y = before
    do k = 1, order - 1
      next = 2*k/x*y - before
      before = y
      y = next
      if (.not. abs(y) <= huge(y)) exit
    end do
    if (mod(order, 2) == 1 .and. n < 0) y = -y
  end function bessel_yn_r16

  pure elemental function bessel_j0_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = bessel_jn_r16(0_int64, x)
  end function bessel_j0_r16

  pure elemental function bessel_j1_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = bessel_jn_r16(1_int64, x)
  end function bessel_j1_r16

  pure elemental function bessel_y0_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = bessel_yn_r16(0_int64, x)
  end function bessel_y0_r16

  pure elemental function bessel_y1_r16(x) result(y)
    real(r16), intent(in) :: x
    real(r16) :: y
    y = bessel_yn_r16(1_int64, x)
  end function bessel_y1_r16
end module fortrt_wide_functions
