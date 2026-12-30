-- | ClickHouse 26.8 LTS builtin catalog.
module Occam.Parser.Builtins.ClickHouse (clickhouseBuiltins) where

import Data.Set qualified as Set
import Occam.Parser.Builtins.Core (BuiltinCatalog (..), wordsSet)
import Occam.Parser.Builtins.Shared (sharedAnsiAggFuncs, sharedAnsiWindowFuncs)

-- ---------------------------------------------------------------------------
-- ClickHouse 26.8 LTS Built-ins (system.functions & system.aggregate_function_combinators)
-- ---------------------------------------------------------------------------

clickhouseBuiltins :: BuiltinCatalog
clickhouseBuiltins =
    BuiltinCatalog
        { catPureDeterministic =
            wordsSet
                "and coalesce equals greater if in less multiif not notequals nullif or transform \
                \abs accuratecast accuratecastordefault accuratecastornull acos acosh adddate \
                \adddays addhours addinterval addmicroseconds addmilliseconds addminutes \
                \addmonths addnanoseconds addquarters addresstoline addresstolinewithinlines \
                \addresstosymbol addseconds addtupleofintervals addweeks addyears \
                \aes_decrypt_mysql aes_encrypt_mysql age alphatokens \
                \appendtrailingcharifabsent areacartesian areaspherical array array_remove \
                \array_to_string arrayall arrayauc arrayaucpr arrayautocorrelation arrayavg \
                \arraybottomk arraycompact arrayconcat arraycount arraycumsum \
                \arraycumsumnonnegative arraydifference arraydistinct arraydotproduct \
                \arrayelement arrayelementornull arrayenumerate arrayenumeratedense \
                \arrayenumeratedenseranked arrayenumerateuniq arrayenumerateuniqranked \
                \arrayexcept arrayexists arrayfill arrayfilter arrayfirst arrayfirstindex \
                \arrayfirstornull arrayflatten arrayfold arrayintersect arrayjaccardindex \
                \arraylast arraylastindex arraylastornull arraylevenshteindistance \
                \arraylevenshteindistanceweighted arraymap arraymax arraymin \
                \arraynormalizedgini arraypopback arraypopfront arrayprauc arrayproduct \
                \arraypushback arraypushfront arrayreduce arrayreduceinranges arrayremove \
                \arrayresize arrayreverse arrayreversefill arrayreversesort arrayreversesplit \
                \arrayrocauc arrayrotateleft arrayrotateright arrayshiftleft arrayshiftright \
                \arrayshingles arraysimilarity arrayslice arraysort arraysplit \
                \arraystringconcat arraysum arraysymmetricdifference arraytopk arraytranspose \
                \arrayunion arrayuniq arraywithconstant arrayzip arrayzipunaligned ascii asin \
                \asinh assumenotnull atan atan2 atanh avg2 bar base32decode base32encode \
                \base58decode base58encode base64decode base64encode base64urldecode \
                \base64urlencode basename bech32decode bech32encode bin bitand bitcount \
                \bithammingdistance bitmapand bitmapandcardinality bitmapandnot \
                \bitmapandnotcardinality bitmapbuild bitmapcardinality bitmapcontains \
                \bitmaphasall bitmaphasany bitmapmax bitmapmin bitmapor bitmaporcardinality \
                \bitmapsubsetinrange bitmapsubsetlimit bitmaptoarray bitmaptransform bitmapxor \
                \bitmapxorcardinality bitmasktoarray bitmasktolist bitnot bitor \
                \bitpositionstoarray bitrotateleft bitrotateright bitshiftleft bitshiftright \
                \bitslice bittest bittestall bittestany bitxor blake3 bytehammingdistance \
                \bytesize byteslice byteswap cardinality casefoldutf8 casewithexpr \
                \casewithoutexpr casewithoutexpression cast cbrt ceil ceiling changeday \
                \changehour changeminute changemonth changesecond changeyear char char_length \
                \character_length cityhash64 clamp coalesce coloroklabtosrgb coloroklchtosrgb \
                \colorsrgbtooklab colorsrgbtooklch comparesubstrings concat concat_ws \
                \concatassumeinjective concatwithseparator concatwithseparatorassumeinjective \
                \conv convertcharset cos cosh cosinedistance cosinedistancetransposed \
                \cosinedistancetransposedquantized countdigits countequal countmatches \
                \countmatchescaseinsensitive countsubstrings countsubstringscaseinsensitive \
                \countsubstringscaseinsensitiveutf8 crc32 crc32ieee crc64 cutfragment cutipv6 \
                \cutquerystring cutquerystringandfragment cuttofirstsignificantsubdomain \
                \cuttofirstsignificantsubdomaincustom cuttofirstsignificantsubdomaincustomrfc \
                \cuttofirstsignificantsubdomaincustomwithwww \
                \cuttofirstsignificantsubdomaincustomwithwwwrfc cuttofirstsignificantsubdomainrfc \
                \cuttofirstsignificantsubdomainwithwww \
                \cuttofirstsignificantsubdomainwithwwwrfc cuturlparameter cutwww \
                \dameraulevenshteindistance date date_bin date_diff date_format date_trunc \
                \datediff datename datetime64tosnowflakeid datetimetosnowflakeid datetrunc day \
                \dayofmonth dayofweek dayofyear decodehtmlcomponent decodeurlcomponent \
                \decodeurlformcomponent decodexmlcomponent decrypt defaultvalueofargumenttype \
                \defaultvalueoftypename degrees demangle dequantizeint8tobfloat16 digits \
                \distancecosine distancecosinetransposed distancel1 distancel2 distancel2squared \
                \distancel2transposed distancelinf distancelp divide dividedecimal divideornull \
                \domain domainrfc domainwithoutwww domainwithoutwwwrfc dotproduct \
                \dotproducttransposed dotproducttransposedquantized dynamicelement dynamictype \
                \e editdistance editdistanceutf8 empty emptyarraydate emptyarraydatetime \
                \emptyarrayfloat32 emptyarrayfloat64 emptyarrayint16 emptyarrayint32 \
                \emptyarrayint64 emptyarrayint8 emptyarraystring emptyarraytosingle \
                \emptyarrayuint16 emptyarrayuint32 emptyarrayuint64 emptyarrayuint8 \
                \encodeurlcomponent encodeurlformcomponent encodexmlcomponent encrypt endswith \
                \endswithcaseinsensitive endswithcaseinsensitiveutf8 endswithutf8 equals erf erfc \
                \errorcodetoname evalmlmethod exp exp10 exp2 extract extractall \
                \extractallgroups extractallgroupshorizontal extractallgroupsvertical \
                \extractgroups extractkeyvaluepairs extractkeyvaluepairswithescaping \
                \extracttextfromhtml extracturlparameter extracturlparameternames \
                \extracturlparameters factorial farmfingerprint64 farmhash64 \
                \finalizeaggregation financialinternalrateofreturn \
                \financialinternalrateofreturnextended financialnetpresentvalue firstline \
                \firstnondefault firstsignificantsubdomain firstsignificantsubdomaincustom \
                \firstsignificantsubdomaincustomrfc firstsignificantsubdomainrfc flatten \
                \flattentuple flipcoordinates floor format format_bytes formatdatetime \
                \formatdatetimeinjodasyntax formatquery formatqueryfromjson formatqueryornull \
                \formatquerysingleline formatquerysinglelineornull formatreadabledecimalsize \
                \formatreadablequantity formatreadablesize formatreadabletimedelta formatrow \
                \formatrownonewline fragment from_base64 from_days from_unixtime \
                \from_utc_timestamp fromdayssinceyearzero fromdayssinceyearzero32 \
                \frommodifiedjulianday frommodifiedjuliandayornull fromunixtimestamp \
                \fromunixtimestamp64micro fromunixtimestamp64milli fromunixtimestamp64nano \
                \fromunixtimestamp64second fromunixtimestampinjodasyntax fromutctimestamp \
                \gccmurmurhash gcd geodistance geohashdecode geohashencode geohashesinbox \
                \geometryintersectcartesian geometryintersectspherical geotoh3 geotomgrs geotos2 \
                \geotoutm getmaxtablenamelengthfordatabase getsizeofenumtype getsubcolumn \
                \gettypeserializationstreams greatcircleangle greatcircledistance greater \
                \greaterorequals greatest h3cellaream2 h3cellarearads2 h3distance h3edgeangle \
                \h3edgelengthkm h3edgelengthm h3exactedgelengthkm h3exactedgelengthm \
                \h3exactedgelengthrads h3getbasecell h3getdestinationindexfromunidirectionaledge \
                \h3getfaces h3getindexesfromunidirectionaledge \
                \h3getoriginindexfromunidirectionaledge h3getpentagonindexes h3getres0indexes \
                \h3getresolution h3getunidirectionaledge h3getunidirectionaledgeboundary \
                \h3getunidirectionaledgesfromhexagon h3hexareakm2 h3hexaream2 h3hexring \
                \h3indexesareneighbors h3ispentagon h3isresclassiii h3isvalid h3kring h3line \
                \h3numhexagons h3pointdistkm h3pointdistm h3pointdistrads h3polygontocells \
                \h3polygontocellswithcontainment h3tocenterchild h3tochildren h3togeo \
                \h3togeoboundary h3toparent h3tostring h3unidirectionaledgeisvalid halfmd5 has \
                \hasall hasalltoken hasalltokens hasany hasanytoken hasanytokens hasphrase \
                \hassubsequence hassubsequencecaseinsensitive hassubsequencecaseinsensitiveutf8 \
                \hassubsequenceutf8 hassubstr hasthreadfuzzer hastoken hastokencaseinsensitive \
                \hastokencaseinsensitiveornull hastokenornull hex highlight highlightquery \
                \hilbertdecode hilbertencode hivehash hmac hop hopend hopstart hour hypot \
                \icebergbucket iceberghash icebergtruncate identity idnadecode idnaencode if \
                \ifnotfinite ifnull ignore indexhint indexof indexofassumesorted inet6_aton \
                \inet6_ntoa inet_aton inet_ntoa initcap initcaputf8 initializeaggregation instr \
                \intdiv intdivornull intdivorzero intexp10 intexp2 inthash32 inthash64 \
                \ipv4cidrtorange ipv4numtostring ipv4numtostringclassc ipv4stringtonum \
                \ipv4stringtonumordefault ipv4stringtonumornull ipv4toipv6 ipv6cidrtorange \
                \ipv6numtostring ipv6stringtonum ipv6stringtonumordefault \
                \ipv6stringtonumornull isascii isdecimaloverflow isdistinctfrom \
                \isdynamicelementinshareddata isfinite isinfinite isipaddressinrange \
                \isipv4string isipv6string ismergetreepartcoveredby isnan isnotdistinctfrom \
                \isnotnull isnull isnullable isprime isprobableprime isvalidascii isvalidjson \
                \isvalidutf8 iszeroornull jarosimilarity jarowinklersimilarity javahash \
                \javahashutf16le json_array_length json_exists json_query json_value \
                \jsonallpaths jsonallpathswithtypes jsonallvalues jsonarraylength \
                \jsondynamicpaths jsondynamicpathswithtypes jsonextract jsonextractarrayraw \
                \jsonextractarrayrawcaseinsensitive jsonextractbool \
                \jsonextractboolcaseinsensitive jsonextractcaseinsensitive jsonextractfloat \
                \jsonextractfloatcaseinsensitive jsonextractint jsonextractintcaseinsensitive \
                \jsonextractkeys jsonextractkeysandvalues \
                \jsonextractkeysandvaluescaseinsensitive jsonextractkeysandvaluesraw \
                \jsonextractkeysandvaluesrawcaseinsensitive jsonextractkeyscaseinsensitive \
                \jsonextractraw jsonextractrawcaseinsensitive jsonextractstring \
                \jsonextractstringcaseinsensitive jsonextractuint \
                \jsonextractuintcaseinsensitive jsonhas jsonkey jsonlength jsonmergepatch \
                \jsonshareddatapaths jsonshareddatapathswithtypes jsontype jumpconsistenthash \
                \kafkamurmurhash keccak256 kostikconsistenthash l1distance l1norm l1normalize \
                \l2distance l2distancetransposed l2distancetransposedquantized l2norm \
                \l2normalize l2squareddistance l2squarednorm last_day lcase lcm least left \
                \leftpad leftpadutf8 leftutf8 length lengthutf8 less lessorequals \
                \levenshteindistance levenshteindistanceutf8 lgamma linfdistance linfnorm \
                \linfnormalize ln locate log log10 log1p log2 logtrace lower lowerutf8 lpad \
                \lpdistance lpnorm lpnormalize ltrim macnumtostring macstringtonum \
                \macstringtooui makedate makedate32 makedatetime makedatetime64 map \
                \map_from_arrays mapadd mapall mapapply mapconcat mapcontains mapcontainskey \
                \mapcontainskeylike mapcontainsvalue mapcontainsvaluelike mapexists \
                \mapextractkeylike mapextractvaluelike mapfilter mapfromarrays mapfromstring \
                \mapkeys mappartialreversesort mappartialsort mappopulateseries mapreversesort \
                \mapsort mapsubtract mapupdate mapvalues match matchcaseinsensitive matchphrase \
                \materialize max2 md4 md5 mergetreepartinfo metrohash64 mgrstogeo microsecond \
                \mid midpoint millisecond min2 minsamplesizecontinous minsamplesizecontinuous \
                \minsamplesizeconversion minus minute mismatches mod modornull modulo \
                \modulolegacy moduloornull moduloorzero month monthname mortondecode \
                \mortonencode multifuzzymatchallindices multifuzzymatchany \
                \multifuzzymatchanyindex multiif multimatchallindices multimatchany \
                \multimatchanyindex multiply multiplydecimal multisearchallpositions \
                \multisearchallpositionscaseinsensitive multisearchallpositionscaseinsensitiveutf8 \
                \multisearchallpositionsutf8 multisearchany multisearchanycaseinsensitive \
                \multisearchanycaseinsensitiveutf8 multisearchanyutf8 multisearchfirstindex \
                \multisearchfirstindexcaseinsensitive multisearchfirstindexcaseinsensitiveutf8 \
                \multisearchfirstindexutf8 multisearchfirstposition \
                \multisearchfirstpositioncaseinsensitive \
                \multisearchfirstpositioncaseinsensitiveutf8 multisearchfirstpositionutf8 \
                \murmurhash2_32 murmurhash2_64 murmurhash3_128 murmurhash3_32 murmurhash3_64 \
                \mvtboundingbox mvtboundingboxmercator mvtencodegeom naivebayesngrams \
                \nanosecond natural_sort_key naturalsortkey negate netloc ngramdistance \
                \ngramdistancecaseinsensitive ngramdistancecaseinsensitiveutf8 ngramdistanceutf8 \
                \ngramminhash ngramminhasharg ngramminhashargcaseinsensitive \
                \ngramminhashargcaseinsensitiveutf8 ngramminhashargutf8 \
                \ngramminhashcaseinsensitive ngramminhashcaseinsensitiveutf8 ngramminhashutf8 \
                \ngrams ngramsearch ngramsearchcaseinsensitive ngramsearchcaseinsensitiveutf8 \
                \ngramsearchutf8 ngramsimhash ngramsimhashcaseinsensitive \
                \ngramsimhashcaseinsensitiveutf8 ngramsimhashutf8 normalizedqueryhash \
                \normalizedqueryhashkeepnames normalizel1 normalizel2 normalizelinf \
                \normalizelp normalizequery normalizequerykeepnames normalizeutf8nfc \
                \normalizeutf8nfd normalizeutf8nfkc normalizeutf8nfkccasefold normalizeutf8nfkd \
                \norml1 norml2 norml2squared normlinf normlp notempty notequals nothas \
                \numericindexedvectorallvaluesum numericindexedvectorbuild \
                \numericindexedvectorcardinality numericindexedvectorgetvalue \
                \numericindexedvectorpointwiseadd numericindexedvectorpointwisedivide \
                \numericindexedvectorpointwiseequal numericindexedvectorpointwisegreater \
                \numericindexedvectorpointwisegreaterequal numericindexedvectorpointwiseless \
                \numericindexedvectorpointwiselessequal numericindexedvectorpointwisemultiply \
                \numericindexedvectorpointwisenotequal numericindexedvectorpointwisesubtract \
                \numericindexedvectorshortdebugstring numericindexedvectortomap \
                \obfuscatequerywithseed octet_length overlay overlayutf8 parsedatetime \
                \parsedatetime32besteffort parsedatetime32besteffortornull \
                \parsedatetime32besteffortorzero parsedatetime64 parsedatetime64besteffort \
                \parsedatetime64besteffortornull parsedatetime64besteffortorzero \
                \parsedatetime64besteffortus parsedatetime64besteffortusornull \
                \parsedatetime64besteffortusorzero parsedatetime64injodasyntax \
                \parsedatetime64injodasyntaxornull parsedatetime64injodasyntaxorzero \
                \parsedatetime64ornull parsedatetime64orzero parsedatetimebesteffort \
                \parsedatetimebesteffortornull parsedatetimebesteffortorzero \
                \parsedatetimebesteffortus parsedatetimebesteffortusornull \
                \parsedatetimebesteffortusorzero parsedatetimeinjodasyntax \
                \parsedatetimeinjodasyntaxornull parsedatetimeinjodasyntaxorzero \
                \parsedatetimeornull parsedatetimeorzero parsequerytojson parsereadablesize \
                \parsereadablesizeornull parsereadablesizeorzero parsetimedelta partitionid path \
                \pathfull perimetercartesian perimeterspherical pg_table_is_visible \
                \pgtableisvisible pi plus pmod pmodornull pointinellipses pointinpolygon \
                \polygonareacartesian polygonareaspherical polygonconvexhullcartesian \
                \polygonperimetercartesian polygonperimeterspherical polygonsdistancecartesian \
                \polygonsdistancespherical polygonsequalscartesian polygonsintersectcartesian \
                \polygonsintersectioncartesian polygonsintersectionspherical \
                \polygonsintersectspherical polygonssymdifferencecartesian \
                \polygonssymdifferencespherical polygonsunioncartesian polygonsunionspherical \
                \polygonswithincartesian polygonswithinspherical port portrfc position \
                \positioncaseinsensitive positioncaseinsensitiveutf8 positionutf8 \
                \positive_modulo positive_modulo_or_null positivemodulo positivemoduloornull \
                \pow power prettyprintjson printf proportionsztest protocol punycodedecode \
                \punycodeencode quantizebfloat16toint8 quarter querystring \
                \querystringandfragment radians randomhadamardtransform range readwkb \
                \readwkblinestring readwkbmultilinestring readwkbmultipoint readwkbmultipolygon \
                \readwkbpoint readwkbpolygon readwkt readwktlinestring readwktmultilinestring \
                \readwktmultipoint readwktmultipolygon readwktpoint readwktpolygon readwktring \
                \regexp_extract regexp_instr regexp_matches regexp_replace regexp_substr \
                \regexpextract regexpinstr regexpposition regexpquotemeta reinterpret \
                \reinterpretasdate reinterpretasdatetime reinterpretasfixedstring \
                \reinterpretasfloat32 reinterpretasfloat64 reinterpretasint128 \
                \reinterpretasint16 reinterpretasint256 reinterpretasint32 \
                \reinterpretasint64 reinterpretasint8 reinterpretasstring reinterpretasuint128 \
                \reinterpretasuint16 reinterpretasuint256 reinterpretasuint32 \
                \reinterpretasuint64 reinterpretasuint8 reinterpretasuuid removeaccentsutf8 \
                \removediacriticsutf8 repeat replace replaceall replaceone replaceregexpall \
                \replaceregexpone replicate reverse reversebyseparator reverseutf8 right \
                \rightpad rightpadutf8 rightutf8 ripemd160 round roundage roundbankers \
                \rounddown roundduration roundtoexp2 rpad rtrim runningconcurrency s2capcontains \
                \s2capunion s2cellsintersect s2getneighbors s2rectadd s2rectcontains \
                \s2rectintersection s2rectunion s2togeo scalarproduct scalarproducttransposed \
                \second seriesdecomposestl seriesoutliersdetecttukey seriesperioddetectfft sha1 \
                \sha224 sha256 sha384 sha512 sha512_256 sigmoid sign simplejsonextractbool \
                \simplejsonextractfloat simplejsonextractint simplejsonextractraw \
                \simplejsonextractstring simplejsonextractuint simplejsonhas sin sinh siphash128 \
                \siphash128keyed siphash128reference siphash128referencekeyed siphash64 \
                \siphash64keyed snowflakeidtodatetime snowflakeidtodatetime64 soundex space \
                \sparsegrams sparsegramshashes sparsegramshashesutf8 sparsegramsutf8 \
                \splitbyalpha splitbychar splitbynonalpha splitbyregexp splitbystring \
                \splitbywhitespace sqid sqiddecode sqidencode sqr sqrt st_asmvtgeom \
                \st_linefromwkb st_mlinefromwkb st_mpointfromwkb st_mpolyfromwkb st_pointfromwkb \
                \st_polyfromwkb startswith startswithcaseinsensitive \
                \startswithcaseinsensitiveutf8 startswithutf8 stem str_to_date str_to_map \
                \stringbytesentropy stringbytesuniq stringjaccardindex stringjaccardindexutf8 \
                \stringtoh3 structuretocapnprotoschema structuretoprotobufschema subbitmap \
                \subdate substr substring substring_index substringindex substringindexutf8 \
                \substringutf8 subtractdays subtracthours subtractinterval subtractmicroseconds \
                \subtractmilliseconds subtractminutes subtractmonths subtractnanoseconds \
                \subtractquarters subtractseconds subtracttupleofintervals subtractweeks \
                \subtractyears svg tan tanh tgamma tid time_bucket timediff timeseriesfromgrid \
                \timeseriesrange timeseriesstoretags timeslot timeslots timestamp timestamp_diff \
                \timestampdiff timezoneof timezoneoffset to_base64 to_days to_unixtime \
                \to_utc_timestamp tobfloat16 tobfloat16ornull tobfloat16orzero tobool todate \
                \todate32 todate32ordefault todate32ornull todate32orzero todateordefault \
                \todateornull todateorzero todatetime todatetime32 todatetime64 \
                \todatetime64ordefault todatetime64ornull todatetime64orzero todatetimeordefault \
                \todatetimeornull todatetimeorzero todayofmonth todayofweek todayofyear \
                \todaysinmonth todayssinceyearzero todecimal128 todecimal128ordefault \
                \todecimal128ornull todecimal128orzero todecimal256 todecimal256ordefault \
                \todecimal256ornull todecimal256orzero todecimal32 todecimal32ordefault \
                \todecimal32ornull todecimal32orzero todecimal64 todecimal64ordefault \
                \todecimal64ornull todecimal64orzero todecimalstring tofixedstring tofloat32 \
                \tofloat32ordefault tofloat32ornull tofloat32orzero tofloat64 tofloat64ordefault \
                \tofloat64ornull tofloat64orzero tohour toint128 toint128ordefault toint128ornull \
                \toint128orzero toint16 toint16ordefault toint16ornull toint16orzero toint256 \
                \toint256ordefault toint256ornull toint256orzero toint32 toint32ordefault \
                \toint32ornull toint32orzero toint64 toint64ordefault toint64ornull \
                \toint64orzero toint8 toint8ordefault toint8ornull toint8orzero tointerval \
                \tointervalday tointervalhour tointervalmicrosecond tointervalmillisecond \
                \tointervalminute tointervalmonth tointervalnanosecond tointervalquarter \
                \tointervalsecond tointervalweek tointervalyear toipv4 toipv4ordefault \
                \toipv4ornull toipv4orzero toipv6 toipv6ordefault toipv6ornull toipv6orzero \
                \toisoweek toisoyear tojsonstring tokenizequery tokens tokensforlikepattern \
                \tolastdayofmonth tolastdayofweek tolowcardinality tomicrosecond tomillisecond \
                \tominute tomodifiedjulianday tomodifiedjuliandayornull tomonday tomonth \
                \tomonthnumsinceepoch tonanosecond tonullable topleveldomain topleveldomainrfc \
                \toquarter torelativedaynum torelativehournum torelativeminutenum \
                \torelativemonthnum torelativequarternum torelativesecondnum torelativeweeknum \
                \torelativeyearnum tosecond tostartofday tostartoffifteenminutes \
                \tostartoffiveminute tostartoffiveminutes tostartofhour tostartofinterval \
                \tostartofisoyear tostartofmicrosecond tostartofmillisecond tostartofminute \
                \tostartofmonth tostartofnanosecond tostartofquarter tostartofsecond \
                \tostartoftenminutes tostartofweek tostartofyear tostring tostringcuttozero \
                \totime totime64 totime64ornull totime64orzero totimeornull totimeorzero \
                \totimewithfixeddate totimezone totypename touint128 touint128ordefault \
                \touint128ornull touint128orzero touint16 touint16ordefault touint16ornull \
                \touint16orzero touint256 touint256ordefault touint256ornull touint256orzero \
                \touint32 touint32ordefault touint32ornull touint32orzero touint64 \
                \touint64ordefault touint64ornull touint64orzero touint8 touint8ordefault \
                \touint8ornull touint8orzero tounixtimestamp tounixtimestamp64micro \
                \tounixtimestamp64milli tounixtimestamp64nano tounixtimestamp64second \
                \toutctimestamp touuid touuidordefault touuidornull touuidorzero tovalidutf8 \
                \toweek toyear toyearnumsinceepoch toyearweek toyyyymm toyyyymmdd \
                \toyyyymmddhhmmss transform translate translateutf8 trim trimboth trimleft \
                \trimright trunc truncate trybase32decode trybase58decode trybase64decode \
                \trybase64urldecode trydecrypt tryidnaencode trypunycodedecode tumble tumbleend \
                \tumblestart tuple tupleconcat tupledivide tupledividebynumber tupleelement \
                \tuplehammingdistance tupleintdiv tupleintdivbynumber tupleintdivorzero \
                \tupleintdivorzerobynumber tupleminus tuplemodulo tuplemodulobynumber \
                \tuplemultiply tuplemultiplybynumber tuplenames tuplenegate tupleplus \
                \tuplepositivemodulobynumber tupletonamevaluepairs ucase ulidstringtodatetime \
                \unbin unhex uniqthetaintersect uniqthetanot uniqthetaunion upper upperutf8 \
                \urlhash urlhierarchy urlpathhierarchy utmtogeo uuidnumtostring uuidstringtonum \
                \uuidtonum uuidv7todatetime variantelement varianttype vectordifference \
                \vectorsum visiblewidth visitparamextractbool visitparamextractfloat \
                \visitparamextractint visitparamextractraw visitparamextractstring \
                \visitparamextractuint visitparamhas week width_bucket widthbucket windowid wkb \
                \wkt wordshingleminhash wordshingleminhasharg \
                \wordshingleminhashargcaseinsensitive wordshingleminhashargcaseinsensitiveutf8 \
                \wordshingleminhashargutf8 wordshingleminhashcaseinsensitive \
                \wordshingleminhashcaseinsensitiveutf8 wordshingleminhashutf8 wordshinglesimhash \
                \wordshinglesimhashcaseinsensitive wordshinglesimhashcaseinsensitiveutf8 \
                \wordshinglesimhashutf8 wyhash64 xor xxh3 xxh3_128 xxhash32 xxhash64 \
                \xxhash64spark yandexconsistenthash year yearweek yyyymmddhhmmsstodatetime \
                \yyyymmddhhmmsstodatetime64 yyyymmddtodate yyyymmddtodate32"
        , catVolatileReadOnly =
            wordsSet
                "authenticateduser authuser blocknumber blockserializedsize blocksize buildid \
                \connection_id connectionid curdate current_database current_date \
                \current_query_id current_schemas current_timestamp current_user currentdatabase \
                \currenthandler currentprofiles currentqueryid currentrequesturl currentroles \
                \currentschemas currentuser database datetimetouuidv7 defaultprofiles \
                \defaultroles displayname dumpcolumnstructure enabledprofiles enabledroles \
                \filesystemavailable filesystemcapacity filesystemunreserved fqdn fullhostname \
                \fuzzbits generaterandomstructure generateserialid generatesnowflakeid \
                \generateulid generateuuidv4 generateuuidv7 getclienthttpheader getmacro \
                \getmergetreesetting getoskernelversion getserverport getserversetting \
                \getsetting getsettingordefault hostname initial_query_id \
                \initial_query_start_time initialqueryid initialquerystarttime isconstant \
                \localtime localtimestamp lowcardinalityindices lowcardinalitykeys now now64 \
                \nowinblock nowinblock64 obfuscatequery pg_get_userbyid pggetuserbyid query_id \
                \queryid rand rand32 rand64 randbernoulli randbinomial randcanonical \
                \randchisquared randconstant randexponential randfisherf randlognormal \
                \randnegativebinomial randnormal randpoisson randstudentt randuniform \
                \randomfixedstring randomprintableascii randomstring randomstringutf8 \
                \revision rownumberinallblocks rownumberinblock schema servertimezone serveruuid \
                \session_user shardcount shardnum showcertificate tcpport timezone \
                \tocolumntypename today transactionid uptime user utc_timestamp utctimestamp \
                \version yesterday zookeepersessionuptime"
        , catSequence = Set.empty
        , catSequenceRequiresSystemSchema = False
        , catTableGenerator =
            wordsSet
                "dictionary generaterandom generateseries generate_series input loop null \
                \numbers numbers_mt primes sqlstandardvalues unnest values view viewifpermitted \
                \zeros zeros_mt"
        , catExternalIO =
            wordsSet
                "arrowflight azureblobstorage azureblobstoragecluster bigquery \
                \catboostevaluate cluster clusterallreplicas cosn dicthas dictisin \
                \executable file filecluster filesystem format fuzzjson fuzzquery gcs \
                \hascolumnintable hdfs hdfscluster hive hudi hudicluster iceberg \
                \icebergazure icebergazurecluster icebergcluster iceberghdfs \
                \iceberghdfscluster iceberglocal iceberglocalcluster icebergs3 icebergs3cluster \
                \jdbc mongodb mysql odbc oss paimon paimonazure paimonazurecluster paimoncluster \
                \paimonhdfs paimonhdfscluster paimonlocal paimons3 paimons3cluster postgresql \
                \prometheusquery prometheusqueryrange redis remote remotesecure s3 s3cluster \
                \sqlite url urlcluster ytsaurus"
        , catExternalIOPrefixes = ["ai", "dictget", "joinget"]
        , catVolatileReadOnlyPrefixes = []
        , catSessionEffect = wordsSet "arrayjoin sleep sleepeachrow throwif aggthrow"
        , catAggregateFuncs = sharedAnsiAggFuncs <> wordsSet "group_concat median std"
        , catWindowFuncs = sharedAnsiWindowFuncs <> wordsSet "denserank laginframe leadinframe percentrank"
        , catAggregateCombinatorBases =
            wordsSet
                "analysisofvariance anova any any_respect_nulls any_value \
                \any_value_respect_nulls anyheavy anylast anylast_respect_nulls \
                \anylastrespectnulls anyrespectnulls anyvaluerespectnulls approx_top_count \
                \approx_top_k approx_top_sum argandmax argandmin argmax argmin array_agg \
                \array_concat_agg avg avgweighted bit_and bit_or bit_xor boundingratio \
                \categoricalinformationvalue contingency corr corrmatrix corrstable count \
                \covar_pop covar_samp covarpop covarpopmatrix covarpopstable covarsamp \
                \covarsampmatrix covarsampstable cramersv cramersvbiascorrected cume_dist \
                \deltasum deltasumtimestamp dense_rank denserank distinctdynamictypes \
                \distinctjsonpaths distinctjsonpathsandtypes entropy estimatecompressionratio \
                \exponentialmovingaverage exponentialtimedecayedavg exponentialtimedecayedcount \
                \exponentialtimedecayedmax exponentialtimedecayedsum first_value \
                \first_value_respect_nulls firstvaluerespectnulls flamegraph gini group_concat \
                \grouparray grouparrayinsertat grouparrayintersect grouparraylast \
                \grouparraymovingavg grouparraymovingsum grouparraysample grouparraysorted \
                \groupbitand groupbitmap groupbitmapand groupbitmapor groupbitmapxor \
                \groupbitor groupbitxor groupconcat groupformat groupnumericindexedvector \
                \groupuniqarray histogram intervallengthsum kolmogorovsmirnovtest kurtpop \
                \kurtsamp lag laginframe largesttrianglethreebuckets last_value \
                \last_value_respect_nulls lastvaluerespectnulls lead leadinframe lttb \
                \mannwhitneyutest max max_by maxintersections maxintersectionsposition \
                \maxmappedarrays meanztest median medianbfloat16 medianbfloat16weighted \
                \mediandd mediandeterministic medianexact medianexacthigh medianexactlow \
                \medianexactweighted medianexactweightedinterpolated mediangk \
                \medianinterpolatedweighted mediantdigest mediantdigestweighted mediantiming \
                \mediantimingweighted mergedjsonpatch min min_by minmappedarrays mvtencode \
                \nonnegativederivative nothing nothingnull nothinguint64 nth_value ntile \
                \percent_rank percentrank quantile quantilebfloat16 quantilebfloat16weighted \
                \quantiledd quantiledeterministic quantileexact quantileexactexclusive \
                \quantileexacthigh quantileexactinclusive quantileexactlow quantileexactweighted \
                \quantileexactweightedinterpolated quantilegk quantileinterpolatedweighted \
                \quantileprometheushistogram quantiles quantilesbfloat16 \
                \quantilesbfloat16weighted quantiletdigest quantiletdigestweighted \
                \quantiletiming quantiletimingweighted rank rankcorr retention row_number \
                \sequencecount sequencematch sequencematchevents sequencenextnode \
                \simplelinearregression singlevalueornull skewpop skewsamp sparkbar st_asmvt \
                \std stddev stddev_pop stddev_samp stddevpop stddevpopstable stddevsamp \
                \stddevsampstable stochasticlinearregression stochasticlogisticregression \
                \string_agg studentttest studentttestonesample sum sumcount sumkahan \
                \summapfiltered summapfilteredwithoverflow summappedarrays summapwithoverflow \
                \sumwithoverflow theilsu topk topkweighted uniq uniqcombined uniqcombined64 \
                \uniqexact uniqhll12 uniqtheta uniqupto var_pop var_samp varpop varpopstable \
                \varsamp varsampstable welchttest windowfunnel"
        , catSupportsAggregateCombinators = True
        , catCaseSensitiveQuotedBuiltin = False
        }
