;;;; zstd.lisp - lib's Zstandard decoder (src/lib/zstd.lisp) on frames of zstd 1.5.7 and frames written by hand.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluated (lib_zstd) and lowered to C (lower_lib_zstd); both print the same. Each frame is unpacked and its
;;;; size and SHA-256 held to its content's: zstd 1.5.7's -1 and -19 of inputs made for the test (text, runs, a
;;;; skewed alphabet, zeros), and two frames written by hand, each one zstd 1.5.7 unpacks, for what the CLI's frames
;;;; do not use (the last block's tables repeated, RLE literals, a Huffman tree given by its weights directly, a
;;;; block that takes the tree again). What each covers:
;;;;   0: a raw block, checksum (zstd -19), 16 bytes, 3 unpacked
;;;;   1: raw literals, predefined and RLE tables (zstd -1), 25 bytes, 3510 unpacked
;;;;   2: raw literals, predefined tables, checksum (zstd -19), 29 bytes, 3510 unpacked
;;;;   3: Huffman literals in 1 stream, FSE tables (zstd -19), 1004 bytes, 5373 unpacked
;;;;   4: Huffman literals in 4 streams, no sequence (zstd -19), 3271 bytes, 6000 unpacked
;;;;   5: 4 streams, predefined tables (zstd -19), 545 bytes, 4000 unpacked
;;;;   6: an RLE block between two (zstd -19), 43 bytes, 300003 unpacked
;;;;   7: raw literals, 182 sequences (zstd -1), 1056 bytes, 2824 unpacked
;;;;   8: by hand, RLE tables then the same tables repeated, 31 bytes, 14 unpacked
;;;;   9: by hand, RLE literals, a tree of direct weights, then the tree again, 93 bytes, 129 unpacked
;;;;   zbic1: ZBIC frame (Huffman FSE weights, FSE tables, checksum), 1007 bytes, 5373 unpacked
;;;;   zbic2: by hand ZBIC frame (all three FSE sequence tables with -1 counts), 32 bytes, 8 unpacked
;;;; Then XXH64 against xxh64sum's answers ([XXHASH]), a skippable frame, and the refusals: a frame whose checksum
;;;; is not its content's, one that names a dictionary, one cut short, and ZBIC/Zstd magic and header refusals. Each line: what, then ok or WRONG.
(in-package :lib)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun zv-hex (s)
    (loop for i from 0 below (length s) by 2 collect (parse-integer s :start i :end (+ i 2) :radix 16))))

(defmacro zv-bytes (&rest parts)
  (let ((hex (apply #'concatenate 'string parts)))
    `(make-array ,(floor (length hex) 2) :element-type '(unsigned-byte 8) :initial-contents ',(zv-hex hex))))

(declaim (type (simple-array (unsigned-byte 8) (16)) *zv0*))
(declaim (type (simple-array (unsigned-byte 8) (25)) *zv1*))
(declaim (type (simple-array (unsigned-byte 8) (29)) *zv2*))
(declaim (type (simple-array (unsigned-byte 8) (1004)) *zv3*))
(declaim (type (simple-array (unsigned-byte 8) (3271)) *zv4*))
(declaim (type (simple-array (unsigned-byte 8) (545)) *zv5*))
(declaim (type (simple-array (unsigned-byte 8) (43)) *zv6*))
(declaim (type (simple-array (unsigned-byte 8) (1056)) *zv7*))
(declaim (type (simple-array (unsigned-byte 8) (31)) *zv8*))
(declaim (type (simple-array (unsigned-byte 8) (93)) *zv9*))
(declaim (type (simple-array (unsigned-byte 8) (12)) *zv-skip*))
(declaim (type (simple-array (unsigned-byte 8) (16)) *zv-badcheck*))
(declaim (type (simple-array (unsigned-byte 8) (16)) *zv-dict*))
(declaim (type (simple-array (unsigned-byte 8) (500)) *zv-cut*))
(declaim (type (simple-array (unsigned-byte 8) (100)) *zv-x100*)
         (type (simple-array (unsigned-byte 8) (1007)) *zv-zbic1* *zv-zbic-badcheck*)
         (type (simple-array (unsigned-byte 8) (32)) *zv-zbic2* *zv-zbic-badhdr*))
(declaim (type u32 *zv-fails*))
(defparameter *zv-fails* 0)
(defparameter *zv-x100* (zv-bytes "6c696e6520303a207468652076616c7565206973203020616e6420746865206e65787420697320300a6c696e6520313a207468652076616c75652069732039313920616e6420746865206e657874206973203139300a6c696e6520323a20746865207661"))

(defparameter *zv0* (zv-bytes
     "28b52ffd2403190000616263990977ad"))
(defparameter *zv1* (zv-bytes
     "28b52ffd60b60c7d00002041414241031000f04ab43b3b1f0b"))
(defparameter *zv2* (zv-bytes
     "28b52ffd64b60c7d00001041420300f1c4830a8076b4f3011b08361592"))
(defparameter *zv3* (zv-bytes
     "28b52ffd64fd13f51e00b2851111b03db049a5840cad222d81671856321611fcc4c702aa1b16fe761c7dbcafb482f42c"
     "16c3c6cfe5ed3ffe6e7f243c859ddebba4bbb04818d8f61370fc4cda670a9e7d56c07581eda8a10749a530ec6f2108c2"
     "6018a5944a0f21084a20118211b1644a52902419d667235d99fdff4c3a490e658517e87e97935e1624d458cdf9c51c85"
     "3b45e5af74cce77c228bb272a2f10779a131c663843b52407c9e11288d82546ec1944bb6566851ef41a3f55c2af36645"
     "d7763e7f890ebec9b7b41c691dbb690207b5af09845d6f9c23e2b0e3a0e3c6f7c94364861984fd083ec9ab8808160f83"
     "8d8ca48f5a3132c5071944acc8e72aa20f15ca0de301fc422d0509f3de1ba5498560443f70ac7ac3a35f0a33fda28e3a"
     "46bbe5b0297827909ac7844ebb7059c1275b90e68b2fd92c3d1871b8c13f06c75a46dfc43e4ceac6e562b461f91f5f7e"
     "44183a49a50fd8632a97534a0a8d8d8eb944f7b3c20b4726c48e13d7e48b1c9dba15c12718ed894a6495d3c9346f74b9"
     "324d71e2445ad20d51e2ae31d5e08f96335290176a6aad536a22c6c07ac3592341c04e2ec4aac92497f3cabe197d8c83"
     "00721fdb9b29664d9bef08063ab061721ac6d300c58e1a2b1c0ba53c284cfa8586c72f0c37e2ec71bb95c9a4e3bf4b63"
     "54ec0975f16c38452e139037e566af11cdf116b049d167aeb4f69ec353294e97a46713bbd52404ae29a018d0231ae95c"
     "f05e3b882184a022bf9b515e434a636a4e8b6aa9682730fb1b58a551b354c2b7bb1a8e15230569c9338462fc0281a010"
     "32e6c9af9a923351db2601f6420531965f740b69d6492a9c8f360679fa6c75edc42e18c0fa16f2b22db68c49fa7e3137"
     "33ee3164ba8ca28edc5eb3e3d41527459e61ea4b01e8d28304d845d064a60c30f5702686618fa786baa3e73bb9ee5484"
     "92faa4fe1cee62b7b27c8e72f4edb01d09dfc966043fc737241e81b51878ac06b2259ba2994523082458a9408ec3f073"
     "87d7398343b00af3a740e0513d0458b48b990515173e688a15803925e43d87b265f8ee0e12970b1c40644bce4582d6e0"
     "9f7884eee9284a69bbd51756cef0f8f7c3a31539f7a4a88bc9740dd801e9da3402dbadff4253141a1d6e01a009b696c7"
     "161c5c3140a73375e9ca8d48c8eb5956430890b266b0550cc1ccd49f088254dcd71698ee827b2cb134bf2b2daa037eb8"
     "1074882f77580bcbab5da8e37c2ea711bda4769c1a637ca09a3c34e444afa1420fa11130540b80703a8cf65beb812230"
     "7b98f886094705f123bdcfa7c2ca24ea1c0bc24e86f8be398fe42330df122026fd701261bd90ea18a45b8e34507ac89a"
     "8b25f31b806fbd07843c36c61e221a72bc52b5ff8558da22861792fd22450bebe63ff3aad462a8027dc4a11f"))
(defparameter *zv4* (zv-bytes
     "28b52ffd647016cd65000a77d1321690551d24094972e84bb61669f6795bfeff3febee180228032403200376c3cd2721"
     "c7975c398ba16803fc00ee2fc84ed9c1119c4dd55d6eafc38a1b8775e53a62a34b1a894de3db5ee7252168957d2e0192"
     "d0e0d6fa3d8f2b8ea3e3efba39e40bfcc54acdf45c6d1abe2750b8739bb9718169215d39808d1f4400817928cc3429d3"
     "043688760166902f6e0ac0b115c16ed9a9d1c96842b626a0b8e8c979377dea02ff08059cb041e4dc4064041a03e86731"
     "f65e9bbc1275a02b6a2c83e05d6d1230d9c407f2da0ba0470012217372eb8c50b1039c20b5474031bac13a765f96c000"
     "68ce8d2b6027118f77283c9d70e0a6db83adb505137525ff07158e12c410438bcf90462b7d375303d259d00824f43843"
     "7c6827baeeb3c12e8e037c4ce3f4831e63afc66590cd691989c02e187db1eb144853956b620fcb5a9a8f21e5f3c3a303"
     "e448569a13fca0b44c09abad8dca03a75def78b091054eae64a2d39121c722bd8712b0ec2b363e737b600b26a9b06c80"
     "2f8ee3366810e50f64425511685cb591fe714307cffec789603c6e987656073ec24626fac0efdf872a8714d83e370f10"
     "89819085118004badd1082dd85912c60c69af1cbae2f7ff5e80b1bc1b91f34a4e7792109f5f4210126a0ad3279d1211f"
     "23269dc3916909dfb797c4f56077f30a5086ce7badb14b7ee2346a92a593f1703ad91335939f7ea87a10695320f34262"
     "024d790f9ca0ac4b884032953e1b04a6bb31577367174b7876a29fa235528df5bb501a4031bed2438091a5a0842ee177"
     "46a6ccafc478ecc19099245cfabb4817b8780ff013c6465092e0b360c3cb1b58fc332b468652442d081f5507dc1b0281"
     "a244a6801678ef7c405df8a900a6fda2e3eb41d398f022d6571e82153c3f102eba9ac8b0a493fb7cd419a453e0ee50e2"
     "203256b560fb30424406a32c1bf694eb08231a2e1ca7ec603adb2de3b370d84df06c64940983e095d14689bdfdb3dace"
     "5f0fc3a3a4bbcd3c9b4701ac56386fdab6f9b842e249707ee603e0b5702ca3c021df8078f802ba6d6c0087c5bddb46ca"
     "f1d8ef2a6aaabe9951312fccf39e886773b68bdb81196b2cb15c40362bf0fc9b786cec63f382ece683b67020599533e2"
     "acf07c005d6ff1f1baed0c78b83238cad96121a926d93ddf1884cbe6474fde2d4faa0b8353bce4fa30ea9d904ea374e0"
     "130376889d9338011ba509c57385c3702b88088c9db8bc8a840b78158be5cf8a8c02f7e50781549bd36c3ba26dfc8926"
     "3bfe9d637d5429b77882804d9144067b237ba85a11b0f3d22c082035b5748c37cdc5e8972fdd14186bc2e97e6e2680ae"
     "79f5ed00408674274b0d9acfea860f6f230dcab65313fefcd6841aa1ba6a5b562b39f073354d4f08440e6c60ec5502d5"
     "5c8dbf27055c686e1283bdcbc56d020d116a4d6a2341e72b2f32e0fda6016770a1187200051e3cf8120556286a89e1a4"
     "157d6535dc472c798f5b940176d9c917c52bcf843858c3a22693017fc04f58f2a2a9cb5834924025c0e014284fa6db92"
     "f327fafeb00fb34dc28d11af2ee0da064b83052f2f90b170c0535e08a0455845dbad3257f424ba66b49593a627293a37"
     "868ef305825feef6b7c822a6d36c8d2b18c75a8c6092fe1841ea048dd1098e1ffb03627dac44db15a981971139a64d45"
     "3a4967d6db47face1f5623594b8bf5f830503bc07c312e8c8dee0b0559d6797a2836b10dd3b34e0879d7e08edbef4d32"
     "7eb4db407cc0ea5ea82a41e85841767fc0e27df627b9fdc0040561db35999d65b79d3cc73e8220ede2099ed5671c0124"
     "c9bff804284e147449670034b1d51ece182809e8b69ba7cca53579f8705f75c8c571370ff43c65cf1885d1251d723bfc"
     "65399e9c248407904d1b87149525f9ce32a2e00697cbb813d3ff416fd45853d161a7f37c4604f7c8ab4fe44aa4c11a45"
     "f2ccfba470ebb7dd92a0abb06a15c0d48aeb17d25352c27d854fa077254fffba6571b6ad737d94a02d0157e7d7655e1f"
     "4a651b69979139cadf204b854831ae1bd2f47472b6cadfe3bb50d5087a20633530755d66999865640358f254e02a1b58"
     "8092a10ccf479a0d84b1a118d1ebc41b32a67df63b680434a0f320418d18379f9b74fc0144c1b1881a601f0828e74d4e"
     "29a1ba99735db18c9818badbcb11c1e881a2c817c899033eb5d2d217830135308fc9a7148f751ec80da3c9608c07c3c3"
     "04e0e58ad300e8c5ccf7ed025dc0f6bf10087bb08d80438139d4a219fc6b24598075120af550679ae7f17246fd150596"
     "4f71c0708e30c4268c2e906bb2b50d3cd3927f00c3c4032d8318a3e91ebcfc4e5b42ad549a2404469c997dc6ed9684a7"
     "b268b4d58ee87d3ac13915653bf3357ab90e28d546f44254f1935e2d9d781994dfc8978d053e852c7205862d56668471"
     "ac0c45832519de62b53ee2528c1814e31049377ed103f8d5b469c134278cb4b94072e59889045adf937642730af5bab1"
     "00ba9bda976a2b3e216b1f121e94b5444ca0928d934e8726040bc5e486d2cb3c68ca3b52f50cc4137b28990d0895f175"
     "865e8269788aee8df75919b2b1db073876bf4e86823371be2f9f03ef28e36a24e09f4450fb8add6c8243809459a3b736"
     "81cc5dae19c4438a79ea44e2df2d1adbd867fdf6cde8b4016707a5e20dbc8118660cd888a093f9f70c083bdd3071c6c1"
     "acdfbb50511e1d14e247e377bd7fab2b8744229388dc2f65c323da0376c3683748b0a0278fe401dbdcaaede7e277a801"
     "11c8c8c3863daee426c7b6ec54c999f8697351cf0193f48934a7341ea28ccc3682d885c51bd9553b0872f20b19d414ce"
     "2012774f86828bb915169420413ad3240f7e52018ee5ac51d759a7b6482bdd7897093c479bc23036c13a7a70e3e0a4fa"
     "6ddc6d303827663ac2c47eb28487e077e2a53d79b017c7021ad7c818acf04c5c2bce68c10b2074486483109503d02f5a"
     "fe38c9b72436896526c4d1ca762d3be054f3cb49496a4e5ca400820107cc38d57363c405e880381b374020d0ce0138a1"
     "07c4e04240270fe60c5ca58601aeb1819b4da0dab014339aa2de8f3108d2f91a05c71bc0e4c0234a6c646826d3c91fd6"
     "589838c09a30ef0cd43e3405f10c33be87d30ae64ae454cab3d010a7de35f4f2044a6ada3c648f85e318d0f806988b1a"
     "067b223b9fc6f5f89c7ee83e43ff826da6111fd9286b63714ac9d0ae0a60a17de65a8e699096630c8972db706ce900e6"
     "515e314c39db49521e30337c1f0a72cd3bfa2c202e40618220c66834fc3a23c968790a60ac61ab90d1fc817082b4c8a1"
     "a2a185fb61cef17e0ae1a755ae51de8a443b7db5018056c1be2d2d2c9c27f68bc38075ed43c9bdfcc90fa4c2d3040146"
     "43d299aa90aed85937108f71b8b981171a7d6c6cb8522d7eb2f12b03e3927da5792ba71f36592c5c779b6e1cb0a1047e"
     "67052e5b3ae70db651e36b63e08895931161da4e50ab20f20c5cce67b824e6517aa30367d7ed68e5280115243f047017"
     "5009dc8952423f9c7c84ebb32b89762440c8a214fd2a634a5b838f71588422f4f3b9cbcb8e013e406000d09154e16463"
     "9579235d7c562e70aba8fd60775a49b7d0a08d880a0674f12cdde67177a7c3316cb39f5d1a24dcc7b48db5f925e8f233"
     "589a2c540a4e2c20ea1ba362ad10d88089a4e993f0b08ad130546e6694710496218f4cec1fc76f3ca6f2a401fe3bed3b"
     "939411f8a0cef16aa6bf95323d7e026c9431ee87bb59596e6dde0f071e1865878a93bd980b747dfcf0269019a7cabe7d"
     "2f9b7921b6ca39f861433e134e96d8c6e7083bc2da581ee73286093cd0c9cde7717deefc33a1cbb589701d09c90a1905"
     "41630192c3c6743f47f6cf8a6263e0b954a200e26ca31524087426fd3133f163f015c30391ce7098de526bc43dc7fc9a"
     "17660b79555070629bc123e1fba41f49e2eb7a90ebf1e88b04b3b22c364aab51950bbc55a80a110742a2cc7172037cca"
     "842b4c622378db5a7181553478234db5071965c6e61edc333a1d84363412e07e0abef9fedec8cd818f5dd8a8d45d1e5e"
     "1b802e06833b38d8f3c3db956c267f1790b220e9fc0f051931e181b69b469466670b4c0405119c204ff1c96b136fd1ad"
     "a45d29b008a0b0a84c78b0d03b806a53e5ea8e851b2e1ac6e807670cc07bc199ead8e03e8e30b707016193947b122fe7"
     "fc0219a50059a5732014d8b8ec64cc969bd212a6db0f9482ea29cde76072440a143e7b830dc5d6ba7faa3112cabb2622"
     "c09e45724833545095fa24cecffd1e59d16e7be3d1e95dce2512236efa90d86c182b1d1920726d9488c06227798c1479"
     "e3fda9d6722c0ebc07043ae05667a0e20ec7d3318f22a33937b9e7550d36c1623856018851e274efd8106cff1f0225d4"
     "b02186c99910ba053e80c99354db81618d2ee59d0f9bb0a69a489621bc9988823a99a66809ec274b44d11e420783a240"
     "3625708051da9cd7ea38b8b6a0056c054206252fc7abdc0e518e8379ef1829339a2c02914b259c735e86967978ed6e08"
     "fe5ad8705f658ea1642a70172db4503acfefe118738cb643be5161db50c41580dd31509aeb86e46a2757f567f3b9b0d2"
     "2c01005dadb261"))
(defparameter *zv5* (zv-bytes
     "28b52ffd64a00e9d1000faf2cc0704e00f81517a007a007a00880cf10b749e6eabd5a67fe88586bc737400debdc7d38e"
     "82de512bd6c63d13d004d0e291b077bbba9700b93e65583c0641e3d75b4716e1255228f877c8207be3863b46eb5b359f"
     "1b4a24546db92e395afd41e04824d5a9f875c47e4dc0d6045a920439a3ff5a589a2abe3e7edab7770e729c9aa9fea25f"
     "8833132c23c0a6e9b792cb8523d74fde8cbcdcb2f0ecae2845e19bd35b3e7bc75e7844819da441bdefd15d3274d61db5"
     "9449e47a2c04f605df9f8a5ebfdf8a40fd4954a6ca4ec946b638c603ca4143f86f3438dad13d906d95efd3ade63b7393"
     "183da7a968dd7c40ed8cd71a07a9df2573da8bffb983b0da6f532c6411c9144c122c4c48cdd0858d0b17efba1279fec9"
     "9d8cb06a5f3ec44a672906cbc72608f4ad261569ff6c046b9246b9c3f3c8f7673d42355b4e4fa5bc0ebac777db3b888b"
     "cfd03f4ab74fbeba712ea0a78bd847bae994aaadbf8981418fca55e980b436ca6de1f8609bf9f41f1c2d3b6d13938f48"
     "935405610e251169327553b95cb99d3fb54b4b5145c3858a7feab01c294a486f604ee606b7d86a99225cf6e23f9458f1"
     "d84622a25ed1cae5a937f938cce2e678a6ab09e5ff4a73bf72cf36101b3e51326d7567d897c023f78d20f14da5566042"
     "58104e2a97dde41d54f4e7cdce23a13257a9c5b799b411f22d062460f853bf6f0a0700528b4a2e6d40e324b593f1015c"
     "4429082f4db4b5249de24c0215e6a047b4"))
(defparameter *zv6* (zv-bytes
     "28b52ffda4e39304004c000008000100fcff391002020010005d000018656e640100dd131d00013e6d457e"))
(defparameter *zv7* (zv-bytes
     "28b52ffd60080ab52000c42c4d78a7a3ebb92865c8517ed02111f6a652da3524872b6a31d7ffe4587744d5eb783e9696"
     "8f89be828565e07e5f7d784e9060a721ca807d7633ed123402f376e5bf1496773d19616326be5be5850336b36f13bcae"
     "48166882136805a7d1be5e9f276810fdf720d033ca4f2e53cb8ad1919dd51a9fb6d4d509ba64c8cf6803de50d83a2ecf"
     "baeb5342071a48cb2dbd574ab29152572237c4fb659a4016f7a11bc62c5271cf64f25d6f15cc50c4b73f4c7e621513a5"
     "3cc7e99cd79d7fd9c7bce4e05b0b01faee78e4ea5bf2cc362241b7dcbb2ee21414422aa0281bc1450d21386343fb9354"
     "7121b38151a58ce94982f56a8679a3be12655dce528ea7c056873a18b8e73581c9be87c0bc4ab8a929e2755a1897819e"
     "a00011714c94ddd5ba1843fa74170b1b01b59b36b672d39a6672616d6573206a756d7073206c69746572616c73207175"
     "69636b2062726f776e20666f7820626c6f636b6f6666736574732074686573657175656e63657362726f776e206c617a"
     "79666f787a737464666f786f76657220666f7874686520667365687566666d616e667365666f78667365646f6774686f"
     "78746865646f67646f67646f67746865646f676f787374686520746865646f67746865646f6766730001020304050607"
     "08090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f3031323334353637"
     "38393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f6061626364656667"
     "68696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f9091929394959697"
     "98999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7"
     "c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7"
     "f8f9fafbfcfdfeff80b6a8318b989224eddf012002621463d80d12e8538a20754792b4feff7700fd065807fd8c08a14b"
     "4d051f8784da2db022a27e1f4c7a268a735268590c4c4c638121187b1c5a4e1a67eba83173069044533f46b54489699a"
     "ba357470272b87173de91bbd1a6d0982d31ab6c3bcc2df5e33694abbd8cc80f92a4d88892254c9c7633426036337ea11"
     "e06ad592903c5f8d16e408b630e516889af0baec50d9351f00ccca2093604f6c5e248d87e94efea1e7518cf3f6822943"
     "47751b673e567601c00f27d03fa5e2582b59ca5eb580d90000b9049d7784c7bf8b011b50d2dc48135ca30bd7162f232e"
     "29e3146011d69b850d4ea4557e643b08de4a858cf834f12bb988b43d1ca699e14b69f3e0dbe17494fccc08d1b639e3da"
     "502e10a707807a2e839a067125f05f88dc5af1f86416098138a5e8de5e50c25df0feeafa1309fe1b87629d7aa53c5e05"))
(defparameter *zv8* (zv-bytes
     "28b52ffd200e5c00002061626364015404020007450000207778797a01fc07"))
(defparameter *zv9* (zv-bytes
     "28b52ffd20811c0000297a00340200828710e10000000000000000000000000000000000000000000000000000000000"
     "000000000000000000000000000000000000000124499224499224499224499224499201002d00004340001c00"))
(defparameter *zv-skip* (zv-bytes "502a4d1804000000deadbeef"))
(defparameter *zv-badcheck* (zv-bytes "28b52ffd2403190000616263990977ac"))
(defparameter *zv-dict* (zv-bytes "28b52ffd2101190000616263990977ad"))
(defparameter *zv-cut* (zv-bytes
     "28b52ffd64fd13f51e00b2851111b03db049a5840cad222d81671856321611fcc4c702aa1b16fe761c7dbcafb482f42c"
     "16c3c6cfe5ed3ffe6e7f243c859ddebba4bbb04818d8f61370fc4cda670a9e7d56c07581eda8a10749a530ec6f2108c2"
     "6018a5944a0f21084a20118211b1644a52902419d667235d99fdff4c3a490e658517e87e97935e1624d458cdf9c51c85"
     "3b45e5af74cce77c228bb272a2f10779a131c663843b52407c9e11288d82546ec1944bb6566851ef41a3f55c2af36645"
     "d7763e7f890ebec9b7b41c691dbb690207b5af09845d6f9c23e2b0e3a0e3c6f7c94364861984fd083ec9ab8808160f83"
     "8d8ca48f5a3132c5071944acc8e72aa20f15ca0de301fc422d0509f3de1ba5498560443f70ac7ac3a35f0a33fda28e3a"
     "46bbe5b0297827909ac7844ebb7059c1275b90e68b2fd92c3d1871b8c13f06c75a46dfc43e4ceac6e562b461f91f5f7e"
     "44183a49a50fd8632a97534a0a8d8d8eb944f7b3c20b4726c48e13d7e48b1c9dba15c12718ed894a6495d3c9346f74b9"
     "324d71e2445ad20d51e2ae31d5e08f96335290176a6aad536a22c6c07ac3592341c04e2ec4aac92497f3cabe197d8c83"
     "00721fdb9b29664d9bef08063ab061721ac6d300c58e1a2b1c0ba53c284cfa8586c72f0c37e2ec71bb95c9a4e3bf4b63"
     "54ec0975f16c38452e139037e566af11cdf116b0"))
(defparameter *zv-zbic1* (zv-bytes
     "5a42494364fd130d1f00b24512140461c26901b049a5840cad222d81671856321611fcc4c702aa1b16fe761c7dbcafb4"
     "82f42c16c3c6cfe5ed3ffe6e7f243c859ddebba4bbb04818d8f61370fc4cda670a9e7d56c07581eda80850f9aa6142ef"
     "d50608fe3f5f78f667a49d0c6764a7a6e97f4fd71d4c307b67235d99fdff4c3a490e658517e87e97935e1624d458cdf9"
     "c51c853b45e5af74cce77c228bb272a2f10779a131c663843b52407c9e11288d82546ec1944bb6566851ef41a3f55c2a"
     "f36645d7763e7f890ebec9b7b41c691dbb690207b5af09845d6f9c23e2b0e3a0e3c6f7c94364861984fd083ec9ab8808"
     "160f838d8ca48f5a3132c5071944acc8e72aa20f15ca0de301fc422d0509f3de1ba5498560443f70ac7ac3a35f0a33fd"
     "a28e3a46bbe5b0297827909ac7844ebb7059c1275b90e68b2fd92c3d1871b8c13f06c75a46dfc43e4ceac6e562b461f9"
     "1f5f7e44183a49a50fd8632a97534a0a8d8d8eb944f7b3c20b4726c48e13d7e48b1c9dba15c12718ed894a6495d3c934"
     "6f74b9324d71e2445ad20d51e2ae31d5e08f96335290176a6aad536a22c6c07ac3592341c04e2ec4aac92497f3cabe19"
     "7d8c8300721fdb9b29664d9bef08063ab061721ac6d300c58e1a2b1c0ba53c284cfa8586c72f0c37e2ec71bb95c9a4e3"
     "bf4b6354ec0975f16c38452e139037e566af11cdf116b049d167aeb4f69ec353294e97a46713bbd52404ae29a018d023"
     "1ae95cf05e3b882184a022bf9b515e434a636a4e8b6aa9682730fb1b58a551b354c2b7bb1a8e15230569c9338462fc02"
     "81a01032e6c9af9a923351db2601f6420531965f740b69d6492a9c8f360679fa6c75edc42e18c0fa16f2b22db68c49fa"
     "7e313733ee3164ba8ca28edc5eb3e3d41527459e61ea4b01e8d28304d845d064a60c30f5702686618fa786baa3e73bb9"
     "ee548492faa4fe1cee62b7b27c8e72f4edb01d09dfc966043fc737241e81b51878ac06b2259ba2994523082458a9408e"
     "c3f07387d7398343b00af3a740e0513d0458b48b990515173e688a15803925e43d87b265f8ee0e12970b1c40644bce45"
     "82d6e09f7884eee9284a69bbd51756cef0f8f7c3a31539f7a4a88bc9740dd801e9da3402dbadff4253141a1d6e01a009"
     "b696c7161c5c3140a73375e9ca8d48c8eb5956430890b266b0550cc1ccd49f088254dcd71698ee827b2cb134bf2b2daa"
     "037eb81074882f77580bcbab5da8e37c2ea711bda4769c1a637ca09a3c34e444afa1420fa11130540b80703a8cf65beb"
     "8122307b98f886094705f123bdcfa7c2ca24ea1c0bc24e86f8be398fe42330df122026fd701261bd90ea18a45b8e3450"
     "7ac89a8b25f31b806fbd07843c36c61e221a72bc52b5ff8558da22861792fd22450bebe63ff3aad462a8027dc4a11f"))
(defparameter *zv-zbic2* (zv-bytes "5a4249432008bd0000204142434401a884e4ab7f7683e2c3cf83e1f7cffcff03"))
(defparameter *zv-zbic-badcheck* (zv-bytes
     "5a42494364fd130d1f00b24512140461c26901b049a5840cad222d81671856321611fcc4c702aa1b16fe761c7dbcafb4"
     "82f42c16c3c6cfe5ed3ffe6e7f243c859ddebba4bbb04818d8f61370fc4cda670a9e7d56c07581eda80850f9aa6142ef"
     "d50608fe3f5f78f667a49d0c6764a7a6e97f4fd71d4c307b67235d99fdff4c3a490e658517e87e97935e1624d458cdf9"
     "c51c853b45e5af74cce77c228bb272a2f10779a131c663843b52407c9e11288d82546ec1944bb6566851ef41a3f55c2a"
     "f36645d7763e7f890ebec9b7b41c691dbb690207b5af09845d6f9c23e2b0e3a0e3c6f7c94364861984fd083ec9ab8808"
     "160f838d8ca48f5a3132c5071944acc8e72aa20f15ca0de301fc422d0509f3de1ba5498560443f70ac7ac3a35f0a33fd"
     "a28e3a46bbe5b0297827909ac7844ebb7059c1275b90e68b2fd92c3d1871b8c13f06c75a46dfc43e4ceac6e562b461f9"
     "1f5f7e44183a49a50fd8632a97534a0a8d8d8eb944f7b3c20b4726c48e13d7e48b1c9dba15c12718ed894a6495d3c934"
     "6f74b9324d71e2445ad20d51e2ae31d5e08f96335290176a6aad536a22c6c07ac3592341c04e2ec4aac92497f3cabe19"
     "7d8c8300721fdb9b29664d9bef08063ab061721ac6d300c58e1a2b1c0ba53c284cfa8586c72f0c37e2ec71bb95c9a4e3"
     "bf4b6354ec0975f16c38452e139037e566af11cdf116b049d167aeb4f69ec353294e97a46713bbd52404ae29a018d023"
     "1ae95cf05e3b882184a022bf9b515e434a636a4e8b6aa9682730fb1b58a551b354c2b7bb1a8e15230569c9338462fc02"
     "81a01032e6c9af9a923351db2601f6420531965f740b69d6492a9c8f360679fa6c75edc42e18c0fa16f2b22db68c49fa"
     "7e313733ee3164ba8ca28edc5eb3e3d41527459e61ea4b01e8d28304d845d064a60c30f5702686618fa786baa3e73bb9"
     "ee548492faa4fe1cee62b7b27c8e72f4edb01d09dfc966043fc737241e81b51878ac06b2259ba2994523082458a9408e"
     "c3f07387d7398343b00af3a740e0513d0458b48b990515173e688a15803925e43d87b265f8ee0e12970b1c40644bce45"
     "82d6e09f7884eee9284a69bbd51756cef0f8f7c3a31539f7a4a88bc9740dd801e9da3402dbadff4253141a1d6e01a009"
     "b696c7161c5c3140a73375e9ca8d48c8eb5956430890b266b0550cc1ccd49f088254dcd71698ee827b2cb134bf2b2daa"
     "037eb81074882f77580bcbab5da8e37c2ea711bda4769c1a637ca09a3c34e444afa1420fa11130540b80703a8cf65beb"
     "8122307b98f886094705f123bdcfa7c2ca24ea1c0bc24e86f8be398fe42330df122026fd701261bd90ea18a45b8e3450"
     "7ac89a8b25f31b806fbd07843c36c61e221a72bc52b5ff8558da22861792fd22450bebe63ff3aad462a8027dc4a11e"))
(defparameter *zv-zbic-badhdr* (zv-bytes "5a4249432008bd0000204142434401a884e4ab7f7783e2c3cf83e1f7cffcff03"))
(defparameter *zv-trunc-seq* (zv-bytes "28b52ffd20011500000861"))
(defparameter *zv-trunc-rle* (zv-bytes "28b52ffd20010d000009"))

(defun zv-ok (good)
  (if good
      (host-write-string " ok")
      (progn (setq *zv-fails* (+ *zv-fails* 1)) (host-write-string " WRONG")))
  (host-newline))

(defmacro zv-stage (vec)
  "the frame VEC copied to the staging area -> its address"
  (let ((p (gensym "P")))
    `(let ((,p (stage-alloc ,(length (symbol-value vec)))))
       (dotimes (i ,(length (symbol-value vec))) (mem-write 8 (+ ,p i) (aref ,vec i)))
       ,p)))

(defun zv-hex-out (ea n)
  (declare (type u32 ea n))
  (dotimes (i n) (host-write-hex (mem-read 8 (+ ea i)) 2)))

(defmacro zv-check-fn (fn what vec n size sha)
  "VEC (N bytes) unpacked via FN: SIZE bytes whose SHA-256 is SHA, all its bytes taken"
  (let ((sha-bytes (zv-hex sha)))
    `(let* ((src (zv-stage ,vec)) (dst (stage-alloc #x80000)) (sum (stage-alloc 32)) (r (,fn src ,n dst #x80000)))
       (declare (type u32 src dst sum) (type (signed-byte 32) r))
       (host-write-string ,(concatenate 'string what ": "))
       (if (< r 0)
           (progn (host-write-string "refused ") (host-write-dec r) (zv-ok nil))
           (progn
             (sha256-message dst (wrap 32 r) sum)
             (host-write-udec (wrap 32 r)) (host-write-string " bytes, ") (host-write-udec *zstd-used*)
             (host-write-string " taken, SHA-256 ") (zv-hex-out sum 32)
             (zv-ok (and (= r ,size) (= *zstd-used* ,n)
                         ,@(loop for b in sha-bytes for i from 0 collect `(= (mem-read 8 (+ sum ,i)) ,b)))))))))

(defmacro zv-check (what vec n size sha)
  `(zv-check-fn zstd-frame ,what ,vec ,n ,size ,sha))

(defmacro zv-refused-fn (fn what vec code)
  "VEC refused via FN with CODE"
  `(let* ((src (zv-stage ,vec)) (dst (stage-alloc #x80000)) (r (,fn src ,(length (symbol-value vec)) dst #x80000)))
     (declare (type u32 src dst) (type (signed-byte 32) r))
     (host-write-string ,(concatenate 'string what ": "))
     (host-write-dec r)
     (zv-ok (= r ,code))))

(defmacro zv-refused (what vec code)
  `(zv-refused-fn zstd-frame ,what ,vec ,code))

(define-entry main "main" ()
  (stage-reset)
  (let ((buf (stage-alloc 128)))
    (declare (type u32 buf))
    (host-write-string "XXH64 of 0 bytes: ") (host-write-hex (xxh64 buf 0) 16)
    (zv-ok (= (xxh64 buf 0) #xEF46DB3751D8E999))
    (put-literal buf "abc")
    (host-write-string "XXH64 of abc: ") (host-write-hex (xxh64 buf 3) 16)
    (zv-ok (= (xxh64 buf 3) #x44BC2CF5AD770999))
    ;; 100 bytes: the 32-byte rounds, then 8, 4 and single bytes
    (let ((x (zv-stage *zv-x100*)))
      (declare (type u32 x))
      (host-write-string "XXH64 of 100 bytes: ") (host-write-hex (xxh64 x 100) 16)
      (zv-ok (= (xxh64 x 100) #x6525380034ABEF2A))))
    (zv-check "a raw block, checksum (zstd -19)" *zv0* 16 3 "BA7816BF8F01CFEA414140DE5DAE2223B00361A396177A9CB410FF61F20015AD")
    (zv-check "raw literals, predefined and RLE tables (zstd -1)" *zv1* 25 3510 "1FBE4155CA931EAD5260AD63A73BFFE00F7EFE4C56744B52AF86EABB4E4EF2B4")
    (zv-check "raw literals, predefined tables, checksum (zstd -19)" *zv2* 29 3510 "1FBE4155CA931EAD5260AD63A73BFFE00F7EFE4C56744B52AF86EABB4E4EF2B4")
    (zv-check "Huffman literals in 1 stream, FSE tables (zstd -19)" *zv3* 1004 5373 "80C22A070CE73BB07499BAAC09CEA1C4839D47356D6E2E9469EDE7DA0BA65706")
    (zv-check "Huffman literals in 4 streams, no sequence (zstd -19)" *zv4* 3271 6000 "DCB0E7A06DB8E97B69623AAFE7173602C4E8EF4BF625B19C86F1F72E34BEFF70")
    (zv-check "4 streams, predefined tables (zstd -19)" *zv5* 545 4000 "8506DD11DC83F6FEAB982EA122719728491C407F4C9A82877724D32497B93031")
    (zv-check "an RLE block between two (zstd -19)" *zv6* 43 300003 "1D1FF45D31A31B16026EF3E2EBF9C7CEE815F38C44DBA9F34ECE1A2146FF4EBF")
    (zv-check "raw literals, 182 sequences (zstd -1)" *zv7* 1056 2824 "A6A01DE555AE26471A1A433989F654E09557EB2C3E4B4E8B877803789215AD84")
    (zv-check "by hand: RLE tables, then the same tables repeated" *zv8* 31 14 "AFDC35C0C91F89D9B137AB216769B7D7FC1CA0A274E23C182D8FAAB25024B2D2")
    (zv-check "by hand: RLE literals, a tree of direct weights, then the tree again" *zv9* 93 129 "B24F02727BA7E758464617050B4A2B65B99A623F9F7D05737E023C4EC1C14DF0")
  (let* ((src (zv-stage *zv-skip*)) (r (zstd-frame src 12 (stage-alloc 64) 64)))
    (declare (type u32 src) (type (signed-byte 32) r))
    (host-write-string "a skippable frame: ") (host-write-dec r) (host-write-string " bytes, ")
    (host-write-udec *zstd-used*) (host-write-string " taken")
    (zv-ok (and (= r 0) (= *zstd-used* 12))))
  (zv-check-fn zbic-frame "ZBIC Huffman literals in 1 stream, FSE tables, checksum" *zv-zbic1* 1007 5373 "80C22A070CE73BB07499BAAC09CEA1C4839D47356D6E2E9469EDE7DA0BA65706")
  (zv-check-fn zbic-frame "ZBIC FSE sequence tables with -1 counts" *zv-zbic2* 32 8 "3D425D6AD0489BBDD31171AAC99096520BC5AF415A493EF6C8274953F3144BD1")
  (zv-refused "a checksum that is not the content's" *zv-badcheck* zstd-e-check)
  (zv-refused "a dictionary" *zv-dict* zstd-e-dict)
  (zv-refused "a frame cut short" *zv-cut* zstd-e-format)
  (zv-refused "a ZBIC magic given to zstd-frame" *zv-zbic2* zstd-e-format)
  (zv-refused-fn zbic-frame "a Zstd magic given to zbic-frame" *zv0* zstd-e-format)
  (zv-refused-fn zbic-frame "a ZBIC checksum that is not the content's" *zv-zbic-badcheck* zstd-e-check)
  (zv-refused-fn zbic-frame "a ZBIC FSE header with wrong remaining" *zv-zbic-badhdr* zstd-e-format)
  (zv-refused "a compressed block missing Sequences_Section" *zv-trunc-seq* zstd-e-format)
  (zv-refused "an RLE literals block missing its byte" *zv-trunc-rle* zstd-e-format)
  (if (= *zv-fails* 0)
      (host-write-string "all ok")
      (progn (host-write-udec *zv-fails*) (host-write-string " WRONG")))
  (host-newline))
