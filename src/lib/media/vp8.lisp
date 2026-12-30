;;;; vp8.lisp - pure-Lisp RFC 6386 VP8 video decoder with configurable probability tables.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Complete VP8 decoder (keyframe + interframe, 16x16/4x4 intra, inter MV/SPLITMV prediction,
;;;; 6-tap bicubic + bilinear MC, 4x4 WHT + 4x4 IDCT, normal/simple loop filter, segmentation,
;;;; 3 reference slots last/golden/altref, invisible altref tracking, and external prob-table input).
;;;; 100% static Lisp, zero FFmpeg, zero libm, zero heap allocation.

(in-package :lib)

;;; ---- VP8 RFC 6386 constant tables -----------------------------------------------------------

(declaim (type (simple-array (unsigned-byte 8) (900)) *vp8-kf-bmode-prob*)
         (type (simple-array (unsigned-byte 8) (1056)) *vp8-tok-def* *vp8-tok-upd*)
         (type (simple-array (unsigned-byte 8) (128)) *vp8-dc-q*)
         (type (simple-array (unsigned-byte 16) (128)) *vp8-ac-q*)
         (type (simple-array (unsigned-byte 8) (16)) *vp8-zigzag* *vp8-coeff-band*)
         (type (simple-array (unsigned-byte 8) (38)) *vp8-mv-def* *vp8-mv-upd*)
         (type (simple-array (unsigned-byte 8) (24)) *vp8-mode-ctx*)
         (type (simple-array (unsigned-byte 8) (15)) *vp8-submv-prob*)
         (type (simple-array (unsigned-byte 8) (64)) *vp8-mbsplits* *vp8-mbfirst*)
         (type (simple-array (unsigned-byte 8) (4)) *vp8-mbsplit-cnt* *vp8-kf-y16-prob* *vp8-def-y16-prob*)
         (type (simple-array (unsigned-byte 8) (3)) *vp8-kf-uv-prob* *vp8-def-uv-prob*)
         (type (simple-array (unsigned-byte 8) (9)) *vp8-inter-bmode-prob*)
         (type (simple-array (unsigned-byte 8) (25)) *vp8-cat-probs*))

(defparameter *vp8-kf-bmode-prob*
  (make-array 900 :element-type '(unsigned-byte 8)
              :initial-contents
              '(
                231 120  48  89 115 113 120 152 112 152 179  64 126 170 118  46  70  95
                175  69 143  80  85  82  72 155 103  56  58  10 171 218 189  17  13 152
                144  71  10  38 171 213 144  34  26 114  26  17 163  44 195  21  10 173
                121  24  80 195  26  62  44  64  85 170  46  55  19 136 160  33 206  71
                 63  20   8 114 114 208  12   9 226  81  40  11  96 182  84  29  16  36
                134 183  89 137  98 101 106 165 148  72 187 100 130 157 111  32  75  80
                 66 102 167  99  74  62  40 234 128  41  53   9 178 241 141  26   8 107
                104  79  12  27 217 255  87  17   7  74  43  26 146  73 166  49  23 157
                 65  38 105 160  51  52  31 115 128  87  68  71  44 114  51  15 186  23
                 47  41  14 110 182 183  21  17 194  66  45  25 102 197 189  23  18  22
                 88  88 147 150  42  46  45 196 205  43  97 183 117  85  38  35 179  61
                 39  53 200  87  26  21  43 232 171  56  34  51 104 114 102  29  93  77
                107  54  32  26  51   1  81  43  31  39  28  85 171  58 165  90  98  64
                 34  22 116 206  23  34  43 166  73  68  25 106  22  64 171  36 225 114
                 34  19  21 102 132 188  16  76 124  62  18  78  95  85  57  50  48  51
                193 101  35 159 215 111  89  46 111  60 148  31 172 219 228  21  18 111
                112 113  77  85 179 255  38 120 114  40  42   1 196 245 209  10  25 109
                100  80   8  43 154   1  51  26  71  88  43  29 140 166 213  37  43 154
                 61  63  30 155  67  45  68   1 209 142  78  78  16 255 128  34 197 171
                 41  40   5 102 211 183   4   1 221  51  50  17 168 209 192  23  25  82
                125  98  42  88 104  85 117 175  82  95  84  53  89 128 100 113 101  45
                 75  79 123  47  51 128  81 171   1  57  17   5  71 102  57  53  41  49
                115  21   2  10 102 255 166  23   6  38  33  13 121  57  73  26   1  85
                 41  10  67 138  77 110  90  47 114 101  29  16  10  85 128 101 196  26
                 57  18  10 102 102 213  34  20  43 117  20  15  36 163 128  68   1  26
                138  31  36 171  27 166  38  44 229  67  87  58 169  82 115  26  59 179
                 63  59  90 180  59 166  93  73 154  40  40  21 116 143 209  34  39 175
                 57  46  22  24 128   1  54  17  37  47  15  16 183  34 223  49  45 183
                 46  17  33 183   6  98  15  32 183  65  32  73 115  28 128  23 128 205
                 40   3   9 115  51 192  18   6 223  87  37   9 115  59  77  64  21  47
                104  55  44 218   9  54  53 130 226  64  90  70 205  40  41  23  26  57
                 54  57 112 184   5  41  38 166 213  30  34  26 133 152 116  10  32 134
                 75  32  12  51 192 255 160  43  51  39  19  53 221  26 114  32  73 255
                 31   9  65 234   2  15   1 118  73  88  31  35  67 102  85  55 186  85
                 56  21  23 111  59 205  45  37 192  55  38  70 124  73 102   1  34  98
                102  61  71  37  34  53  31 243 192  69  60  71  38  73 119  28 222  37
                 68  45 128  34   1  47  11 245 171  62  17  19  70 146  85  55  62  70
                 75  15   9   9  64 255 184 119  16  37  43  37 154 100 163  85 160   1
                 63   9  92 136  28  64  32 201  85  86   6  28   5  64 255  25 248   1
                 56   8  17 132 137 255  55 116 128  58  15  20  82 135  57  26 121  40
                164  50  31 137 154 133  25  35 218  51 103  44 131 131 123  31   6 158
                 86  40  64 135 148 224  45 183 128  22  26  17 131 240 154  14   1 209
                 83  12  13  54 192 255  68  47  28  45  16  21  91  64 222   7   1 197
                 56  21  39 155  60 138  23 102 213  85  26  85  85 128 128  32 146 171
                 18  11   7  63 144 171   4   4 246  35  27  10 146 174 171  12  26 128
                190  80  35  99 180  80 126  54  45  85 126  47  87 176  51  41  20  32
                101  75 128 139 118 146 116 128  85  56  41  15 176 236  85  37   9  62
                146  36  19  30 171 255  97  27  20  71  30  17 119 118 255  17  18 138
                101  38  60 138  55  70  43  26 142 138  45  61  62 219   1  81 188  64
                 32  41  20 117 151 142  20  21 163 112  19  12  61 195 128  48   4  24)))

(defparameter *vp8-tok-def*
  (make-array 1056 :element-type '(unsigned-byte 8)
              :initial-contents
              '(
                128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128
                128 128 128 128 128 128 128 128 128 128 128 253 136 254 255 228 219 128 128 128 128 128
                189 129 242 255 227 213 255 219 128 128 128 106 126 227 252 214 209 255 255 128 128 128
                  1  98 248 255 236 226 255 255 128 128 128 181 133 238 254 221 234 255 154 128 128 128
                 78 134 202 247 198 180 255 219 128 128 128   1 185 249 255 243 255 128 128 128 128 128
                184 150 247 255 236 224 128 128 128 128 128  77 110 216 255 236 230 128 128 128 128 128
                  1 101 251 255 241 255 128 128 128 128 128 170 139 241 252 236 209 255 255 128 128 128
                 37 116 196 243 228 255 255 255 128 128 128   1 204 254 255 245 255 128 128 128 128 128
                207 160 250 255 238 128 128 128 128 128 128 102 103 231 255 211 171 128 128 128 128 128
                  1 152 252 255 240 255 128 128 128 128 128 177 135 243 255 234 225 128 128 128 128 128
                 80 129 211 255 194 224 128 128 128 128 128   1   1 255 128 128 128 128 128 128 128 128
                246   1 255 128 128 128 128 128 128 128 128 255 128 128 128 128 128 128 128 128 128 128
                198  35 237 223 193 187 162 160 145 155  62 131  45 198 221 172 176 220 157 252 221   1
                 68  47 146 208 149 167 221 162 255 223 128   1 149 241 255 221 224 255 255 128 128 128
                184 141 234 253 222 220 255 199 128 128 128  81  99 181 242 176 190 249 202 255 255 128
                  1 129 232 253 214 197 242 196 255 255 128  99 121 210 250 201 198 255 202 128 128 128
                 23  91 163 242 170 187 247 210 255 255 128   1 200 246 255 234 255 128 128 128 128 128
                109 178 241 255 231 245 255 255 128 128 128  44 130 201 253 205 192 255 255 128 128 128
                  1 132 239 251 219 209 255 165 128 128 128  94 136 225 251 218 190 255 255 128 128 128
                 22 100 174 245 186 161 255 199 128 128 128   1 182 249 255 232 235 128 128 128 128 128
                124 143 241 255 227 234 128 128 128 128 128  35  77 181 251 193 211 255 205 128 128 128
                  1 157 247 255 236 231 255 255 128 128 128 121 141 235 255 225 227 255 255 128 128 128
                 45  99 188 251 195 217 255 224 128 128 128   1   1 251 255 213 255 128 128 128 128 128
                203   1 248 255 255 128 128 128 128 128 128 137   1 177 255 224 255 128 128 128 128 128
                253   9 248 251 207 208 255 192 128 128 128 175  13 224 243 193 185 249 198 255 255 128
                 73  17 171 221 161 179 236 167 255 234 128   1  95 247 253 212 183 255 255 128 128 128
                239  90 244 250 211 209 255 255 128 128 128 155  77 195 248 188 195 255 255 128 128 128
                  1  24 239 251 218 219 255 205 128 128 128 201  51 219 255 196 186 128 128 128 128 128
                 69  46 190 239 201 218 255 228 128 128 128   1 191 251 255 255 128 128 128 128 128 128
                223 165 249 255 213 255 128 128 128 128 128 141 124 248 255 255 128 128 128 128 128 128
                  1  16 248 255 255 128 128 128 128 128 128 190  36 230 255 236 255 128 128 128 128 128
                149   1 255 128 128 128 128 128 128 128 128   1 226 255 128 128 128 128 128 128 128 128
                247 192 255 128 128 128 128 128 128 128 128 240 128 255 128 128 128 128 128 128 128 128
                  1 134 252 255 255 128 128 128 128 128 128 213  62 250 255 255 128 128 128 128 128 128
                 55  93 255 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128
                128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128 128
                202  24 213 235 186 191 220 160 240 175 255 126  38 182 232 169 184 228 174 255 187 128
                 61  46 138 219 151 178 240 170 255 216 128   1 112 230 250 199 191 247 159 255 255 128
                166 109 228 252 211 215 255 174 128 128 128  39  77 162 232 172 180 245 178 255 255 128
                  1  52 220 246 198 199 249 220 255 255 128 124  74 191 243 183 193 250 221 255 255 128
                 24  71 130 219 154 170 243 182 255 255 128   1 182 225 249 219 240 255 224 128 128 128
                149 150 226 252 216 205 255 171 128 128 128  28 108 170 242 183 194 254 223 255 255 128
                  1  81 230 252 204 203 255 192 128 128 128 123 102 209 247 188 196 255 233 128 128 128
                 20  95 153 243 164 173 255 203 128 128 128   1 222 248 255 216 213 128 128 128 128 128
                168 175 246 252 235 205 255 255 128 128 128  47 116 215 255 211 212 255 255 128 128 128
                  1 121 236 253 212 214 255 255 128 128 128 141  84 213 252 201 202 255 219 128 128 128
                 42  80 160 240 162 185 255 205 128 128 128   1   1 255 128 128 128 128 128 128 128 128
                244   1 255 128 128 128 128 128 128 128 128 238   1 255 128 128 128 128 128 128 128 128)))

(defparameter *vp8-tok-upd*
  (make-array 1056 :element-type '(unsigned-byte 8)
              :initial-contents
              '(
                255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 176 246 255 255 255 255 255 255 255 255 255
                223 241 252 255 255 255 255 255 255 255 255 249 253 253 255 255 255 255 255 255 255 255
                255 244 252 255 255 255 255 255 255 255 255 234 254 254 255 255 255 255 255 255 255 255
                253 255 255 255 255 255 255 255 255 255 255 255 246 254 255 255 255 255 255 255 255 255
                239 253 254 255 255 255 255 255 255 255 255 254 255 254 255 255 255 255 255 255 255 255
                255 248 254 255 255 255 255 255 255 255 255 251 255 254 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 253 254 255 255 255 255 255 255 255 255
                251 254 254 255 255 255 255 255 255 255 255 254 255 254 255 255 255 255 255 255 255 255
                255 254 253 255 254 255 255 255 255 255 255 250 255 254 255 254 255 255 255 255 255 255
                254 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                217 255 255 255 255 255 255 255 255 255 255 225 252 241 253 255 255 254 255 255 255 255
                234 250 241 250 253 255 253 254 255 255 255 255 254 255 255 255 255 255 255 255 255 255
                223 254 254 255 255 255 255 255 255 255 255 238 253 254 254 255 255 255 255 255 255 255
                255 248 254 255 255 255 255 255 255 255 255 249 254 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 253 255 255 255 255 255 255 255 255 255
                247 254 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                255 253 254 255 255 255 255 255 255 255 255 252 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 254 254 255 255 255 255 255 255 255 255
                253 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                255 254 253 255 255 255 255 255 255 255 255 250 255 255 255 255 255 255 255 255 255 255
                254 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                186 251 250 255 255 255 255 255 255 255 255 234 251 244 254 255 255 255 255 255 255 255
                251 251 243 253 254 255 254 255 255 255 255 255 253 254 255 255 255 255 255 255 255 255
                236 253 254 255 255 255 255 255 255 255 255 251 253 253 254 254 255 255 255 255 255 255
                255 254 254 255 255 255 255 255 255 255 255 254 254 254 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 254 255 255 255 255 255 255 255 255 255
                254 254 255 255 255 255 255 255 255 255 255 254 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 254 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                248 255 255 255 255 255 255 255 255 255 255 250 254 252 254 255 255 255 255 255 255 255
                248 254 249 253 255 255 255 255 255 255 255 255 253 253 255 255 255 255 255 255 255 255
                246 253 253 255 255 255 255 255 255 255 255 252 254 251 254 254 255 255 255 255 255 255
                255 254 252 255 255 255 255 255 255 255 255 248 254 253 255 255 255 255 255 255 255 255
                253 255 254 254 255 255 255 255 255 255 255 255 251 254 255 255 255 255 255 255 255 255
                245 251 254 255 255 255 255 255 255 255 255 253 253 254 255 255 255 255 255 255 255 255
                255 251 253 255 255 255 255 255 255 255 255 252 253 254 255 255 255 255 255 255 255 255
                255 254 255 255 255 255 255 255 255 255 255 255 252 255 255 255 255 255 255 255 255 255
                249 255 254 255 255 255 255 255 255 255 255 255 255 254 255 255 255 255 255 255 255 255
                255 255 253 255 255 255 255 255 255 255 255 250 255 255 255 255 255 255 255 255 255 255
                255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255
                254 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255 255)))

(defparameter *vp8-dc-q*
  (make-array 128 :element-type '(unsigned-byte 8)
              :initial-contents
              '(
                  4   5   6   7   8   9  10  10  11  12  13  14  15  16  17  17
                 18  19  20  20  21  21  22  22  23  23  24  25  25  26  27  28
                 29  30  31  32  33  34  35  36  37  37  38  39  40  41  42  43
                 44  45  46  46  47  48  49  50  51  52  53  54  55  56  57  58
                 59  60  61  62  63  64  65  66  67  68  69  70  71  72  73  74
                 75  76  76  77  78  79  80  81  82  83  84  85  86  87  88  89
                 91  93  95  96  98 100 101 102 104 106 108 110 112 114 116 118
                122 124 126 128 130 132 134 136 138 140 143 145 148 151 154 157)))

(defparameter *vp8-ac-q*
  (make-array 128 :element-type '(unsigned-byte 16)
              :initial-contents
              '(
                  4   5   6   7   8   9  10  11  12  13  14  15  16  17  18  19
                 20  21  22  23  24  25  26  27  28  29  30  31  32  33  34  35
                 36  37  38  39  40  41  42  43  44  45  46  47  48  49  50  51
                 52  53  54  55  56  57  58  60  62  64  66  68  70  72  74  76
                 78  80  82  84  86  88  90  92  94  96  98 100 102 104 106 108
                110 112 114 116 119 122 125 128 131 134 137 140 143 146 149 152
                155 158 161 164 167 170 173 177 181 185 189 193 197 201 205 209
                213 217 221 225 229 234 239 245 249 254 259 264 269 274 279 284)))

(defparameter *vp8-zigzag*
  (make-array 16 :element-type '(unsigned-byte 8)
              :initial-contents '(0 1 4 8 5 2 3 6 9 12 13 10 7 11 14 15)))

(defparameter *vp8-coeff-band*
  (make-array 16 :element-type '(unsigned-byte 8)
              :initial-contents '(0 1 2 3 6 4 5 6 6 6 6 6 6 6 6 7)))

(defparameter *vp8-mv-def*
  (make-array 38 :element-type '(unsigned-byte 8)
              :initial-contents
              '(162 128 225 146 172 147 214  39 156 128 129 132  75 145 178 206 239 254 254
                164 128 204 170 119 235 140 230 228 128 130 130  74 148 180 203 236 254 254)))

(defparameter *vp8-mv-upd*
  (make-array 38 :element-type '(unsigned-byte 8)
              :initial-contents
              '(237 246 253 253 254 254 254 254 254 254 254 254 254 254 250 250 252 254 254
                231 243 245 253 254 254 254 254 254 254 254 254 254 254 251 251 254 254 254)))

(defparameter *vp8-mode-ctx*
  (make-array 24 :element-type '(unsigned-byte 8)
              :initial-contents
              '(  7   1   1 143
                 14  18  14 107
                135  64  57  68
                 60  56 128  65
                159 134 128  34
                234 188 128  28)))

(defparameter *vp8-submv-prob*
  (make-array 15 :element-type '(unsigned-byte 8)
              :initial-contents
              '(147 136  18
                106 145   1
                179 121   1
                223   1  34
                208   1   1)))

(defparameter *vp8-mbsplits*
  (make-array 64 :element-type '(unsigned-byte 8)
              :initial-contents
              '(0 0 0 0 0 0 0 0 1 1  1  1  1  1  1  1
                0 0 1 1 0 0 1 1 0 0  1  1  0  0  1  1
                0 0 1 1 0 0 1 1 2 2  3  3  2  2  3  3
                0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)))

(defparameter *vp8-mbfirst*
  (make-array 64 :element-type '(unsigned-byte 8)
              :initial-contents
              '(0 8 0 0 0 0 0 0 0 0  0  0  0  0  0  0
                0 2 0 0 0 0 0 0 0 0  0  0  0  0  0  0
                0 2 8 10 0 0 0 0 0 0 0  0  0  0  0  0
                0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15)))

(defparameter *vp8-mbsplit-cnt* (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(2 2 4 16)))
(defparameter *vp8-kf-y16-prob* (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(145 156 163 128)))
(defparameter *vp8-def-y16-prob* (make-array 4 :element-type '(unsigned-byte 8) :initial-contents '(112 86 140 37)))
(defparameter *vp8-kf-uv-prob*  (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(142 114 183)))
(defparameter *vp8-def-uv-prob* (make-array 3 :element-type '(unsigned-byte 8) :initial-contents '(162 101 204)))
(defparameter *vp8-inter-bmode-prob* (make-array 9 :element-type '(unsigned-byte 8) :initial-contents '(120 90 79 133 87 85 80 111 151)))
;; Packed CAT3(3) + CAT4(4) + CAT5(5) + CAT6(11) = 23 + 2 pad
(defparameter *vp8-cat-probs*
  (make-array 25 :element-type '(unsigned-byte 8)
              :initial-contents '(173 148 140
                                  176 155 140 135
                                  180 157 141 134 130
                                  254 254 243 230 196 177 153 140 133 130 129
                                  0 0)))

;;; ---- Static VP8 decoder state ---------------------------------------------------------------

(defconstant +vp8-max-mbw+ 120)
(defconstant +vp8-max-mbh+ 68)
(defconstant +vp8-max-mbs+ 8160)

;; Y/MB modes: 0=DC, 1=V, 2=H, 3=TM, 4=B_PRED, 5=ZEROMV, 6=MV, 7=SPLITMV
(defconstant +vp8-mode-dc+    0)
(defconstant +vp8-mode-v+     1)
(defconstant +vp8-mode-h+     2)
(defconstant +vp8-mode-tm+    3)
(defconstant +vp8-mode-bpred+ 4)
(defconstant +vp8-mode-zero+  5)
(defconstant +vp8-mode-mv+    6)
(defconstant +vp8-mode-split+ 7)

(declaim (type u32 *vp8-w* *vp8-h* *vp8-mbw* *vp8-mbh* *vp8-keyframe* *vp8-profile*
               *vp8-invisible* *vp8-last-invisible* *vp8-nvdec-mode* *vp8-ext-probs*
               *vp8-seg-en* *vp8-seg-upd-map* *vp8-seg-abs*
               *vp8-lf-simple* *vp8-lf-level* *vp8-lf-sharp* *vp8-lf-delta-en*
               *vp8-nparts* *vp8-mbskip-en* *vp8-prob-skip*
               *vp8-prob-intra* *vp8-prob-last* *vp8-prob-golden*
               *vp8-upd-probs* *vp8-upd-last* *vp8-upd-golden* *vp8-upd-altref*
               *vp8-slot-cur* *vp8-slot-last* *vp8-slot-golden* *vp8-slot-altref*
               *vp8-colorspace* *vp8-fullrange*)
         (type (simple-array (unsigned-byte 8) (4)) *vp8-sign-bias*)
         (type (simple-array (signed-byte 32) (4)) *vp8-seg-q* *vp8-seg-lf* *vp8-lf-ref-d* *vp8-lf-mode-d*)
         (type (simple-array (unsigned-byte 8) (3)) *vp8-seg-prob* *vp8-uv-prob* *vp8-saved-uv-prob*)
         (type (simple-array (unsigned-byte 8) (4)) *vp8-y16-prob* *vp8-saved-y16-prob*)
         (type (simple-array (unsigned-byte 8) (38)) *vp8-mv-prob* *vp8-saved-mv-prob*)
         (type (simple-array (unsigned-byte 8) (1056)) *vp8-tok-prob* *vp8-saved-tok-prob*)
         (type (simple-array (signed-byte 16) (24)) *vp8-qmat*)  ; 4 segs * (ydc, yac, y2dc, y2ac, uvdc, uvac)
         (type (simple-array (unsigned-byte 8) (#.+vp8-max-mbs+))
               *vp8-mb-seg* *vp8-mb-ref* *vp8-mb-mode* *vp8-mb-skip* *vp8-mb-part*)
         (type (simple-array (signed-byte 16) (#.+vp8-max-mbs+)) *vp8-mb-mvx* *vp8-mb-mvy*)
         (type (simple-array (signed-byte 16) (480)) *vp8-top-bmvx* *vp8-top-bmvy*)
         (type (simple-array (signed-byte 16) (4)) *vp8-left-bmvx* *vp8-left-bmvy*)
         (type (simple-array (signed-byte 16) (16)) *vp8-cur-bmvx* *vp8-cur-bmvy* *vp8-y2-dc*)
         (type (simple-array (unsigned-byte 8) (16)) *vp8-cur-bmode*)
         (type (simple-array (unsigned-byte 8) (480)) *vp8-top-bmode*)
         (type (simple-array (unsigned-byte 8) (4)) *vp8-left-bmode*)
         (type (simple-array (unsigned-byte 8) (1080)) *vp8-top-nnz*)
         (type (simple-array (unsigned-byte 8) (9)) *vp8-left-nnz*)
         (type (simple-array (signed-byte 16) (400)) *vp8-blocks*) ; 24 blocks * 16 + pad
         (type (simple-array (unsigned-byte 8) (24)) *vp8-blk-eob*))

(defparameter *vp8-w* 0)
(defparameter *vp8-h* 0)
(defparameter *vp8-mbw* 0)
(defparameter *vp8-mbh* 0)
(defparameter *vp8-keyframe* 0)
(defparameter *vp8-profile* 0)
(defparameter *vp8-invisible* 0)
(defparameter *vp8-last-invisible* 0)
(defparameter *vp8-nvdec-mode* 0)
(defparameter *vp8-ext-probs* 0)
(defparameter *vp8-seg-en* 0)
(defparameter *vp8-seg-upd-map* 0)
(defparameter *vp8-seg-abs* 0)
(defparameter *vp8-lf-simple* 0)
(defparameter *vp8-lf-level* 0)
(defparameter *vp8-lf-sharp* 0)
(defparameter *vp8-lf-delta-en* 0)
(defparameter *vp8-nparts* 1)
(defparameter *vp8-mbskip-en* 0)
(defparameter *vp8-prob-skip* 0)
(defparameter *vp8-prob-intra* 0)
(defparameter *vp8-prob-last* 0)
(defparameter *vp8-prob-golden* 0)
(defparameter *vp8-upd-probs* 0)
(defparameter *vp8-upd-last* 0)
(defparameter *vp8-upd-golden* 0)
(defparameter *vp8-upd-altref* 0)
(defparameter *vp8-slot-cur* 9)
(defparameter *vp8-slot-last* 10)
(defparameter *vp8-slot-golden* 11)
(defparameter *vp8-slot-altref* 12)
(defparameter *vp8-colorspace* 0)
(defparameter *vp8-fullrange* 0)

(defparameter *vp8-sign-bias* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-seg-q*     (make-array 4 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *vp8-seg-lf*    (make-array 4 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *vp8-lf-ref-d*  (make-array 4 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *vp8-lf-mode-d* (make-array 4 :element-type '(signed-byte 32) :initial-element 0))
(defparameter *vp8-seg-prob*  (make-array 3 :element-type '(unsigned-byte 8) :initial-element 255))
(defparameter *vp8-uv-prob*   (make-array 3 :element-type '(unsigned-byte 8) :initial-element 128))
(defparameter *vp8-saved-uv-prob* (make-array 3 :element-type '(unsigned-byte 8) :initial-element 128))
(defparameter *vp8-y16-prob*  (make-array 4 :element-type '(unsigned-byte 8) :initial-element 128))
(defparameter *vp8-saved-y16-prob* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 128))
(defparameter *vp8-mv-prob*   (make-array 38 :element-type '(unsigned-byte 8) :initial-element 128))
(defparameter *vp8-saved-mv-prob* (make-array 38 :element-type '(unsigned-byte 8) :initial-element 128))
(defparameter *vp8-tok-prob*  (make-array 1056 :element-type '(unsigned-byte 8) :initial-element 128))
(defparameter *vp8-saved-tok-prob* (make-array 1056 :element-type '(unsigned-byte 8) :initial-element 128))
(defparameter *vp8-qmat*      (make-array 24 :element-type '(signed-byte 16) :initial-element 4))

(defparameter *vp8-mb-seg*  (make-array +vp8-max-mbs+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-mb-ref*  (make-array +vp8-max-mbs+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-mb-mode* (make-array +vp8-max-mbs+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-mb-skip* (make-array +vp8-max-mbs+ :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-mb-part* (make-array +vp8-max-mbs+ :element-type '(unsigned-byte 8) :initial-element 4))
(defparameter *vp8-mb-mvx*  (make-array +vp8-max-mbs+ :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-mb-mvy*  (make-array +vp8-max-mbs+ :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-top-bmvx*  (make-array 480 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-top-bmvy*  (make-array 480 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-left-bmvx* (make-array 4 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-left-bmvy* (make-array 4 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-cur-bmvx*  (make-array 16 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-cur-bmvy*  (make-array 16 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-y2-dc*     (make-array 16 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-cur-bmode* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-top-bmode* (make-array 480 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-left-bmode* (make-array 4 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-top-nnz*   (make-array 1080 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-left-nnz*  (make-array 9 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *vp8-blocks*    (make-array 400 :element-type '(signed-byte 16) :initial-element 0))
(defparameter *vp8-blk-eob*   (make-array 24 :element-type '(unsigned-byte 8) :initial-element 0))

;;; ---- Configurable probability table & state API ---------------------------------------------

(defun vp8-reset-probs ()
  "Reset active VP8 entropy probability tables to RFC 6386 defaults."
  (dotimes (i 1056) (setf (aref *vp8-tok-prob* i) (aref *vp8-tok-def* i)))
  (dotimes (i 4)    (setf (aref *vp8-y16-prob* i) (aref *vp8-def-y16-prob* i)))
  (dotimes (i 3)    (setf (aref *vp8-uv-prob* i)  (aref *vp8-def-uv-prob* i)))
  (dotimes (i 38)   (setf (aref *vp8-mv-prob* i)  (aref *vp8-mv-def* i)))
  (setq *vp8-ext-probs* 0)
  nil)

(defun vp8-set-probs (tok y16 uv mv)
  "Install caller-supplied VP8 probability tables directly (for hardware/NVDEC callers)."
  (declare (type (simple-array (unsigned-byte 8) (1056)) tok)
           (type (simple-array (unsigned-byte 8) (4)) y16)
           (type (simple-array (unsigned-byte 8) (3)) uv)
           (type (simple-array (unsigned-byte 8) (38)) mv))
  (dotimes (i 1056) (setf (aref *vp8-tok-prob* i) (aref tok i)))
  (dotimes (i 4)    (setf (aref *vp8-y16-prob* i) (aref y16 i)))
  (dotimes (i 3)    (setf (aref *vp8-uv-prob* i)  (aref uv i)))
  (dotimes (i 38)   (setf (aref *vp8-mv-prob* i)  (aref mv i)))
  (setq *vp8-ext-probs* 1)
  nil)

(defun vp8-export-probs (tok y16 uv mv)
  "Export current active VP8 probability tables to caller buffers."
  (declare (type (simple-array (unsigned-byte 8) (1056)) tok)
           (type (simple-array (unsigned-byte 8) (4)) y16)
           (type (simple-array (unsigned-byte 8) (3)) uv)
           (type (simple-array (unsigned-byte 8) (38)) mv))
  (dotimes (i 1056) (setf (aref tok i) (aref *vp8-tok-prob* i)))
  (dotimes (i 4)    (setf (aref y16 i) (aref *vp8-y16-prob* i)))
  (dotimes (i 3)    (setf (aref uv i)  (aref *vp8-uv-prob* i)))
  (dotimes (i 38)   (setf (aref mv i)  (aref *vp8-mv-prob* i)))
  nil)

(defun vp8-last-invisible-p ()
  *vp8-last-invisible*)

(defun vp8-set-nvdec-mode (h on)
  (declare (type u32 h on))
  (setq *vp8-nvdec-mode* (if (/= on 0) 1 0))
  h)

(defun vp8-reset (h)
  (declare (type u32 h))
  (setq *vp8-w* 0 *vp8-h* 0 *vp8-mbw* 0 *vp8-mbh* 0
        *vp8-invisible* 0 *vp8-last-invisible* 0 *vp8-nvdec-mode* 0
        *vp8-seg-en* 0 *vp8-seg-upd-map* 0 *vp8-seg-abs* 0
        *vp8-lf-delta-en* 0
        *vp8-slot-cur* 9 *vp8-slot-last* 10 *vp8-slot-golden* 11 *vp8-slot-altref* 12)
  (dotimes (i 4)
    (setf (aref *vp8-seg-q* i) 0 (aref *vp8-seg-lf* i) 0
          (aref *vp8-lf-ref-d* i) 0 (aref *vp8-lf-mode-d* i) 0
          (aref *vp8-sign-bias* i) 0))
  (dotimes (i 3) (setf (aref *vp8-seg-prob* i) 255))
  (vp8-reset-probs)
  h)

;;; ---- VP8 Header Parsing ---------------------------------------------------------------------

(defun vp8-read-opt-sint (buf bits)
  (declare (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf)
           (type u32 bits))
  (if (= (vid-bd-flag 0 buf) 0) 0 (vid-bd-sint 0 buf bits)))

(defun vp8-parse-header (buf n)
  "Parse VP8 uncompressed + compressed frame header -> 0 on success, -4 on invalid."
  (declare (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf)
           (type u32 n))
  (when (< n 3) (return-from vp8-parse-header host-media-invalid))
  (let* ((b0 (aref buf 0))
         (tag (logior b0 (ash (aref buf 1) 8) (ash (aref buf 2) 16)))
         (key (if (= (logand b0 1) 0) 1 0))
         (prof (logand (ash b0 -1) 7))
         (show (logand (ash b0 -4) 1))
         (hdr-sz (ash tag -5))
         (pos 3))
    (declare (type u32 b0 tag key prof show hdr-sz pos))
    (setq *vp8-keyframe* key
          *vp8-profile* prof
          *vp8-invisible* (if (= show 0) 1 0))
    (when (> (+ pos (if (/= key 0) 7 0) hdr-sz) n)
      (return-from vp8-parse-header host-media-invalid))
    (when (/= key 0)
      (when (or (/= (aref buf 3) #x9D) (/= (aref buf 4) #x01) (/= (aref buf 5) #x2A))
        (return-from vp8-parse-header host-media-invalid))
      (let ((w (logand (logior (aref buf 6) (ash (aref buf 7) 8)) #x3FFF))
            (h (logand (logior (aref buf 8) (ash (aref buf 9) 8)) #x3FFF)))
        (declare (type u32 w h))
        (when (or (= w 0) (= h 0) (> w +vid-max-w+) (> h +vid-max-h+))
          (return-from vp8-parse-header host-media-invalid))
        (setq *vp8-w* w *vp8-h* h
              *vp8-mbw* (ash (+ w 15) -4)
              *vp8-mbh* (ash (+ h 15) -4)))
      (setq pos 10)
      (when (= *vp8-ext-probs* 0) (vp8-reset-probs))
      (setq *vp8-seg-en* 0 *vp8-seg-upd-map* 0 *vp8-seg-abs* 0 *vp8-lf-delta-en* 0)
      (dotimes (i 4)
        (setf (aref *vp8-seg-q* i) 0 (aref *vp8-seg-lf* i) 0
              (aref *vp8-lf-ref-d* i) 0 (aref *vp8-lf-mode-d* i) 0
              (aref *vp8-sign-bias* i) 0))
      (dotimes (i 3) (setf (aref *vp8-seg-prob* i) 255))
      (let ((nmbs (* *vp8-mbw* *vp8-mbh*)))
        (declare (type u32 nmbs))
        (dotimes (i nmbs) (setf (aref *vp8-mb-seg* i) 0))))
    (when (or (= *vp8-w* 0) (= *vp8-h* 0))
      (return-from vp8-parse-header host-media-invalid))
    ;; Init partition 0 boolean decoder
    (when (< (vid-bd-init 0 buf pos hdr-sz) 0)
      (return-from vp8-parse-header host-media-invalid))
    (setq pos (+ pos hdr-sz))
    (when (/= key 0)
      (setq *vp8-colorspace* (vid-bd-flag 0 buf)
            *vp8-fullrange*  (vid-bd-flag 0 buf)))
    ;; Segmentation
    (setq *vp8-seg-en* (vid-bd-flag 0 buf))
    (if (/= *vp8-seg-en* 0)
        (let ((um (vid-bd-flag 0 buf))
              (ud (vid-bd-flag 0 buf)))
          (declare (type u32 um ud))
          (setq *vp8-seg-upd-map* um)
          (when (/= ud 0)
            (setq *vp8-seg-abs* (vid-bd-flag 0 buf))
            (dotimes (i 4) (setf (aref *vp8-seg-q* i)  (vp8-read-opt-sint buf 7)))
            (dotimes (i 4) (setf (aref *vp8-seg-lf* i) (vp8-read-opt-sint buf 6))))
          (when (/= um 0)
            (dotimes (i 3)
              (setf (aref *vp8-seg-prob* i)
                    (if (/= (vid-bd-flag 0 buf) 0) (vid-bd-uint 0 buf 8) 255)))))
        (setq *vp8-seg-upd-map* 0))
    ;; Loop filter
    (setq *vp8-lf-simple* (vid-bd-flag 0 buf)
          *vp8-lf-level*  (vid-bd-uint 0 buf 6)
          *vp8-lf-sharp*  (vid-bd-uint 0 buf 3)
          *vp8-lf-delta-en* (vid-bd-flag 0 buf))
    (when (/= *vp8-lf-delta-en* 0)
      (when (/= (vid-bd-flag 0 buf) 0)
        (dotimes (i 4)
          (when (/= (vid-bd-flag 0 buf) 0) (setf (aref *vp8-lf-ref-d* i) (vid-bd-sint 0 buf 6))))
        (dotimes (i 4)
          (when (/= (vid-bd-flag 0 buf) 0) (setf (aref *vp8-lf-mode-d* i) (vid-bd-sint 0 buf 6))))))
    ;; Token partitions (slots 1..nparts)
    (let* ((log2-np (vid-bd-uint 0 buf 2))
           (np (ash 1 log2-np))
           (sz-off pos)
           (data-off (+ pos (* 3 (- np 1)))))
      (declare (type u32 log2-np np sz-off data-off))
      (setq *vp8-nparts* np)
      (when (> data-off n) (return-from vp8-parse-header host-media-invalid))
      (dotimes (i (- np 1))
        (let* ((so (+ sz-off (* i 3)))
               (psz (logior (aref buf so) (ash (aref buf (+ so 1)) 8) (ash (aref buf (+ so 2)) 16))))
          (declare (type u32 so psz))
          (when (> (+ data-off psz) n) (return-from vp8-parse-header host-media-invalid))
          (when (< (vid-bd-init (+ i 1) buf data-off psz) 0)
            (return-from vp8-parse-header host-media-invalid))
          (setq data-off (+ data-off psz))))
      (when (< (vid-bd-init np buf data-off (- n data-off)) 0)
        (return-from vp8-parse-header host-media-invalid)))
    ;; Quantizers
    (let ((yac  (the s32 (vid-bd-uint 0 buf 7)))
          (ydc  (vp8-read-opt-sint buf 4))
          (y2dc (vp8-read-opt-sint buf 4))
          (y2ac (vp8-read-opt-sint buf 4))
          (uvdc (vp8-read-opt-sint buf 4))
          (uvac (vp8-read-opt-sint buf 4)))
      (declare (type s32 yac ydc y2dc y2ac uvdc uvac))
      (dotimes (s 4)
        (let* ((bq (if (/= *vp8-seg-en* 0)
                       (if (/= *vp8-seg-abs* 0) (aref *vp8-seg-q* s) (+ yac (aref *vp8-seg-q* s)))
                       yac))
               (c0 (vid-max-s32 0 (vid-min-s32 127 (+ bq ydc))))
               (c1 (vid-max-s32 0 (vid-min-s32 127 bq)))
               (c2 (vid-max-s32 0 (vid-min-s32 127 (+ bq y2dc))))
               (c3 (vid-max-s32 0 (vid-min-s32 127 (+ bq y2ac))))
               (c4 (vid-max-s32 0 (vid-min-s32 127 (+ bq uvdc))))
               (c5 (vid-max-s32 0 (vid-min-s32 127 (+ bq uvac))))
               (q-y2ac (vid-max-s32 8 (ash (* (the s32 (aref *vp8-ac-q* (the u32 c3))) 101581) -16)))
               (q-uvdc (vid-min-s32 132 (the s32 (aref *vp8-dc-q* (the u32 c4)))))
               (qb (* s 6)))
          (declare (type s32 bq c0 c1 c2 c3 c4 c5 q-y2ac q-uvdc) (type u32 qb))
          (setf (aref *vp8-qmat* qb)       (the s16 (aref *vp8-dc-q* (the u32 c0)))
                (aref *vp8-qmat* (+ qb 1)) (the s16 (aref *vp8-ac-q* (the u32 c1)))
                (aref *vp8-qmat* (+ qb 2)) (the s16 (* 2 (the s32 (aref *vp8-dc-q* (the u32 c2)))))
                (aref *vp8-qmat* (+ qb 3)) (the s16 q-y2ac)
                (aref *vp8-qmat* (+ qb 4)) (the s16 q-uvdc)
                (aref *vp8-qmat* (+ qb 5)) (the s16 (aref *vp8-ac-q* (the u32 c5)))))))
    ;; Reference frame updates (0=none, 1=cur, 2=last, 3=golden/altref swap)
    (if (/= key 0)
        (setq *vp8-upd-golden* 1 *vp8-upd-altref* 1)
        (let ((ug (vid-bd-flag 0 buf))
              (ua (vid-bd-flag 0 buf)))
          (declare (type u32 ug ua))
          (setq *vp8-upd-golden* (if (/= ug 0) 1
                                     (let ((c (vid-bd-uint 0 buf 2)))
                                       (declare (type u32 c))
                                       (case c (1 2) (2 3) (t 0))))
                *vp8-upd-altref* (if (/= ua 0) 1
                                     (let ((c (vid-bd-uint 0 buf 2)))
                                       (declare (type u32 c))
                                       (case c (1 2) (2 3) (t 0)))))
          (setf (aref *vp8-sign-bias* 2) (vid-bd-flag 0 buf)
                (aref *vp8-sign-bias* 3) (vid-bd-flag 0 buf))))
    ;; Save probs if refresh_entropy_probs == 0
    (setq *vp8-upd-probs* (vid-bd-flag 0 buf))
    (when (= *vp8-upd-probs* 0)
      (dotimes (i 1056) (setf (aref *vp8-saved-tok-prob* i) (aref *vp8-tok-prob* i)))
      (dotimes (i 4)    (setf (aref *vp8-saved-y16-prob* i) (aref *vp8-y16-prob* i)))
      (dotimes (i 3)    (setf (aref *vp8-saved-uv-prob* i)  (aref *vp8-uv-prob* i)))
      (dotimes (i 38)   (setf (aref *vp8-saved-mv-prob* i)  (aref *vp8-mv-prob* i))))
    (setq *vp8-upd-last* (if (/= key 0) 1 (vid-bd-flag 0 buf)))
    ;; Token probability updates (register-hoisted across all 1056 symbols)
    (vid-with-bd0
      (dotimes (idx 1056)
        (when (/= (vid-local-bd-bit buf (aref *vp8-tok-upd* idx)) 0)
          (setf (aref *vp8-tok-prob* idx) (vid-local-bd-uint buf 8))))
      ;; mb_no_skip_coeff
      (setq *vp8-mbskip-en* (vid-local-bd-bit buf 128))
      (when (/= *vp8-mbskip-en* 0) (setq *vp8-prob-skip* (vid-local-bd-uint buf 8)))
      ;; Interframe probs
      (when (= key 0)
        (setq *vp8-prob-intra*  (vid-local-bd-uint buf 8)
              *vp8-prob-last*   (vid-local-bd-uint buf 8)
              *vp8-prob-golden* (vid-local-bd-uint buf 8))
        (when (/= (vid-local-bd-bit buf 128) 0)
          (dotimes (i 4) (setf (aref *vp8-y16-prob* i) (vid-local-bd-uint buf 8))))
        (when (/= (vid-local-bd-bit buf 128) 0)
          (dotimes (i 3) (setf (aref *vp8-uv-prob* i) (vid-local-bd-uint buf 8))))
        (dotimes (idx 38)
          (when (/= (vid-local-bd-bit buf (aref *vp8-mv-upd* idx)) 0)
            (let ((v (ash (vid-local-bd-uint buf 7) 1)))
              (declare (type u32 v))
              (setf (aref *vp8-mv-prob* idx) (if (= v 0) 1 v)))))))
    (setq *vp8-ext-probs* 0)
    0))

;;; ---- VP8 Tree & MV Decoders -----------------------------------------------------------------

(defun vp8-read-y16-kf (buf)
  (declare (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf))
  (vid-with-bd0
    (vid-local-bd-refill buf)
    (if (= (vid-local-bd-bit-fast 145) 0)
        +vp8-mode-bpred+
        (if (= (vid-local-bd-bit-fast 156) 0)
            (if (= (vid-local-bd-bit-fast 163) 0) +vp8-mode-dc+ +vp8-mode-v+)
            (if (= (vid-local-bd-bit-fast 128) 0) +vp8-mode-h+ +vp8-mode-tm+)))))

(defun vp8-read-y16-inter (buf)
  (declare (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf))
  (vid-with-bd0
    (vid-local-bd-refill buf)
    (if (= (vid-local-bd-bit-fast (aref *vp8-y16-prob* 0)) 0)
        +vp8-mode-dc+
        (if (= (vid-local-bd-bit-fast (aref *vp8-y16-prob* 1)) 0)
            (if (= (vid-local-bd-bit-fast (aref *vp8-y16-prob* 2)) 0) +vp8-mode-v+ +vp8-mode-h+)
            (if (= (vid-local-bd-bit-fast (aref *vp8-y16-prob* 3)) 0) +vp8-mode-tm+ +vp8-mode-bpred+)))))

(defun vp8-read-uv-mode (buf p0 p1 p2)
  (declare (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf)
           (type u32 p0 p1 p2))
  (vid-with-bd0
    (vid-local-bd-refill buf)
    (if (= (vid-local-bd-bit-fast p0) 0)
        +vp8-mode-dc+
        (if (= (vid-local-bd-bit-fast p1) 0)
            +vp8-mode-v+
            (if (= (vid-local-bd-bit-fast p2) 0) +vp8-mode-h+ +vp8-mode-tm+)))))

(defun vp8-read-bmode (buf probs off)
  (declare (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf)
           (type u32 off))
  (vid-with-bd0
    (if (= (vid-local-bd-bit buf (aref probs off)) 0) 0
        (if (= (vid-local-bd-bit buf (aref probs (+ off 1))) 0) 1
            (if (= (vid-local-bd-bit buf (aref probs (+ off 2))) 0) 2
                (if (= (vid-local-bd-bit buf (aref probs (+ off 3))) 0)
                    (if (= (vid-local-bd-bit buf (aref probs (+ off 4))) 0) 3
                        (if (= (vid-local-bd-bit buf (aref probs (+ off 5))) 0) 5 6))
                    (if (= (vid-local-bd-bit buf (aref probs (+ off 6))) 0) 4
                        (if (= (vid-local-bd-bit buf (aref probs (+ off 7))) 0) 7
                            (if (= (vid-local-bd-bit buf (aref probs (+ off 8))) 0) 8 9)))))))))

(defun vp8-read-mv-comp (buf comp)
  "Decode one VP8 MV component (comp 0=Y, 1=X) -> signed 1/4-pel delta."
  (declare (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf)
           (type u32 comp))
  (vid-with-bd0
    (let ((base (* comp 19))
          (x 0))
      (declare (type u32 base) (type s32 x))
      (if (/= (vid-local-bd-bit buf (aref *vp8-mv-prob* base)) 0)
          (progn
            (dotimes (i 3)
              (setq x (+ x (the s32 (ash (vid-local-bd-bit buf (aref *vp8-mv-prob* (+ base 9 i))) i)))))
            (let ((i 9))
              (declare (type u32 i))
              (loop while (> i 3) do
                (setq x (+ x (the s32 (ash (vid-local-bd-bit buf (aref *vp8-mv-prob* (+ base 9 i))) i))))
                (setq i (- i 1))))
            (when (or (= (logand (the u32 x) #xFFF0) 0)
                      (/= (vid-local-bd-bit buf (aref *vp8-mv-prob* (+ base 12))) 0))
              (setq x (+ x 8))))
          (let* ((ps (+ base 2))
                 (b0 (vid-local-bd-bit buf (aref *vp8-mv-prob* ps)))
                 (ps1 (+ ps 1 (* 3 b0)))
                 (b1 (vid-local-bd-bit buf (aref *vp8-mv-prob* ps1)))
                 (ps2 (+ ps1 1 b1))
                 (b2 (vid-local-bd-bit buf (aref *vp8-mv-prob* ps2))))
            (declare (type u32 ps b0 ps1 b1 ps2 b2))
            (setq x (the s32 (+ (* 4 b0) (* 2 b1) b2)))))
      (if (and (/= x 0) (/= (vid-local-bd-bit buf (aref *vp8-mv-prob* (+ base 1))) 0))
          (- x)
          x))))

(defun vp8-decode-splitmvs (buf mb-x mb-y best-x best-y)
  (declare (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf)
           (type u32 mb-x mb-y) (type s32 best-x best-y))
  (let* ((part-idx (if (/= (vid-bd-bit 0 buf 110) 0)
                       (if (/= (vid-bd-bit 0 buf 111) 0)
                           (vid-bd-bit 0 buf 150)  ; 0=16x8, 1=8x16
                           2)                      ; 2=8x8
                       3))                         ; 3=4x4
         (num (aref *vp8-mbsplit-cnt* part-idx))
         (pbase (* part-idx 16))
         (tb (* mb-x 4)))
    (declare (type u32 part-idx num pbase tb))
    (dotimes (n num)
      (let* ((k (aref *vp8-mbfirst* (+ pbase n)))
             (lx 0) (ly 0) (ax 0) (ay 0))
        (declare (type u32 k) (type s32 lx ly ax ay))
        (if (= (logand k 3) 0)
            (when (> mb-x 0)
              (let ((row (ash k -2)))
                (declare (type u32 row))
                (setq lx (the s32 (aref *vp8-left-bmvx* row))
                      ly (the s32 (aref *vp8-left-bmvy* row)))))
            (let ((idx (aref *vp8-mbsplits* (+ pbase (- k 1)))))
              (declare (type u32 idx))
              (setq lx (the s32 (aref *vp8-cur-bmvx* idx))
                    ly (the s32 (aref *vp8-cur-bmvy* idx)))))
        (if (<= k 3)
            (when (> mb-y 0)
              (setq ax (the s32 (aref *vp8-top-bmvx* (+ tb k)))
                    ay (the s32 (aref *vp8-top-bmvy* (+ tb k)))))
            (let ((idx (aref *vp8-mbsplits* (+ pbase (- k 4)))))
              (declare (type u32 idx))
              (setq ax (the s32 (aref *vp8-cur-bmvx* idx))
                    ay (the s32 (aref *vp8-cur-bmvy* idx)))))
        (let* ((lzero (and (= lx 0) (= ly 0)))
               (azero (and (= ax 0) (= ay 0)))
               (ctx (cond ((and (= lx ax) (= ly ay)) (if lzero 4 3))
                          (azero 2)
                          (lzero 1)
                          (t 0)))
               (sb (* ctx 3))
               (mx 0) (my 0))
          (declare (type u32 ctx sb) (type s32 mx my))
          (if (/= (vid-bd-bit 0 buf (aref *vp8-submv-prob* sb)) 0)
              (if (/= (vid-bd-bit 0 buf (aref *vp8-submv-prob* (+ sb 1))) 0)
                  (when (/= (vid-bd-bit 0 buf (aref *vp8-submv-prob* (+ sb 2))) 0)
                    (setq my (+ best-y (vp8-read-mv-comp buf 0))
                          mx (+ best-x (vp8-read-mv-comp buf 1))))
                  (setq mx ax my ay))
              (setq mx lx my ly))
          (setf (aref *vp8-cur-bmvx* n) (the s16 mx)
                (aref *vp8-cur-bmvy* n) (the s16 my)))))
    ;; Expand split MVs to 16 subblock slots for uniform lookup
    (let ((mx-last (the s32 (aref *vp8-cur-bmvx* (- num 1))))
          (my-last (the s32 (aref *vp8-cur-bmvy* (- num 1)))))
      (declare (type s32 mx-last my-last))
      ;; Store top/left borders for subsequent MBs (using *vp8-mbsplits*)
      (dotimes (i 4)
        (let ((bi (aref *vp8-mbsplits* (+ pbase 12 i)))
              (ri (aref *vp8-mbsplits* (+ pbase (* i 4) 3))))
          (declare (type u32 bi ri))
          (setf (aref *vp8-top-bmvx* (+ tb i)) (aref *vp8-cur-bmvx* bi)
                (aref *vp8-top-bmvy* (+ tb i)) (aref *vp8-cur-bmvy* bi)
                (aref *vp8-left-bmvx* i)       (aref *vp8-cur-bmvx* ri)
                (aref *vp8-left-bmvy* i)       (aref *vp8-cur-bmvy* ri))))
      (values part-idx mx-last my-last))))

(defun vp8-decode-mvs (buf mb-x mb-y mb-idx ref)
  "Decode inter MB mode and MVs (RFC 6386 Section 16.3) -> (values mode part mvx mvy)."
  (declare (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf)
           (type u32 mb-x mb-y mb-idx ref))
  (let ((mbw *vp8-mbw*)
        (cur-sb (aref *vp8-sign-bias* ref))
        (nx0 0) (ny0 0) (nx1 0) (ny1 0) (nx2 0) (ny2 0) (nx3 0) (ny3 0)
        (c0 0) (c1 0) (c2 0) (c3 0)
        (idx 0)
        (s-left 0) (s-top 0) (s-tl 0))
    (declare (type u32 mbw cur-sb c0 c1 c2 c3 idx s-left s-top s-tl)
             (type s32 nx0 ny0 nx1 ny1 nx2 ny2 nx3 ny3))
    ;; Check 3 neighbors: 0=top, 1=left, 2=top-left
    (dotimes (nb 3)
      (let ((valid (case nb (0 (> mb-y 0)) (1 (> mb-x 0)) (t (and (> mb-x 0) (> mb-y 0))))))
        (when valid
          (let* ((ni (case nb (0 (- mb-idx mbw)) (1 (- mb-idx 1)) (t (- (- mb-idx mbw) 1))))
                 (er (aref *vp8-mb-ref* ni))
                 (em (aref *vp8-mb-mode* ni)))
            (declare (type u32 ni er em))
            (when (= em +vp8-mode-split+)
              (case nb (0 (setq s-top 1)) (1 (setq s-left 1)) (t (setq s-tl 1))))
            (when (/= er 0)
              (let ((ex (the s32 (aref *vp8-mb-mvx* ni)))
                    (ey (the s32 (aref *vp8-mb-mvy* ni)))
                    (w (if (= nb 2) 1 2)))
                (declare (type s32 ex ey) (type u32 w))
                (if (and (= ex 0) (= ey 0))
                    (setq c0 (+ c0 w))
                    (progn
                      (when (/= cur-sb (aref *vp8-sign-bias* er))
                        (setq ex (- ex) ey (- ey)))
                      (let ((lastx (case idx (1 nx1) (2 nx2) (3 nx3) (t nx0)))
                            (lasty (case idx (1 ny1) (2 ny2) (3 ny3) (t ny0))))
                        (declare (type s32 lastx lasty))
                        (when (or (= nb 0) (/= ex lastx) (/= ey lasty))
                          (setq idx (+ idx 1))
                          (case idx
                            (1 (setq nx1 ex ny1 ey))
                            (2 (setq nx2 ex ny2 ey))
                            (t (setq nx3 ex ny3 ey)))))
                      (case idx
                        (1 (setq c1 (+ c1 w)))
                        (2 (setq c2 (+ c2 w)))
                        (t (setq c3 (+ c3 w))))))))))))
    ;; MV clamp bounds in 1/4-pel units
    (let ((min-x (- -64 (the s32 (ash mb-x 6))))
          (max-x (+ (the s32 (ash (- (- mbw 1) mb-x) 6)) 64))
          (min-y (- -64 (the s32 (ash mb-y 6))))
          (max-y (+ (the s32 (ash (- (- *vp8-mbh* 1) mb-y) 6)) 64)))
      (declare (type s32 min-x max-x min-y max-y))
      (when (= (vid-bd-bit 0 buf (aref *vp8-mode-ctx* (* c0 4))) 0)
        (return-from vp8-decode-mvs (values +vp8-mode-zero+ 4 0 0)))
      ;; Merge first & third distinct MVs if identical
      (when (and (/= c3 0) (= nx1 nx3) (= ny1 ny3))
        (setq c1 (+ c1 1)))
      ;; Swap near and nearest if c2 > c1
      (when (> c2 c1)
        (let ((tc c1) (tx nx1) (ty ny1))
          (declare (type u32 tc) (type s32 tx ty))
          (setq c1 c2 c2 tc nx1 nx2 nx2 tx ny1 ny2 ny2 ty)))
      (when (= (vid-bd-bit 0 buf (aref *vp8-mode-ctx* (+ (* c1 4) 1))) 0)
        (return-from vp8-decode-mvs
          (values +vp8-mode-mv+ 4
                  (vid-max-s32 min-x (vid-min-s32 max-x nx1))
                  (vid-max-s32 min-y (vid-min-s32 max-y ny1)))))
      (when (= (vid-bd-bit 0 buf (aref *vp8-mode-ctx* (+ (* c2 4) 2))) 0)
        (return-from vp8-decode-mvs
          (values +vp8-mode-mv+ 4
                  (vid-max-s32 min-x (vid-min-s32 max-x nx2))
                  (vid-max-s32 min-y (vid-min-s32 max-y ny2)))))
      ;; Best predictor between (0,0) and nearest
      (let* ((use-n (>= c1 c0))
             (bx (if use-n (vid-max-s32 min-x (vid-min-s32 max-x nx1)) 0))
             (by (if use-n (vid-max-s32 min-y (vid-min-s32 max-y ny1)) 0))
             (sctx (+ (* (+ s-left s-top) 2) s-tl)))
        (declare (type s32 bx by) (type u32 sctx))
        (if (/= (vid-bd-bit 0 buf (aref *vp8-mode-ctx* (+ (* sctx 4) 3))) 0)
            (multiple-value-bind (pidx lmx lmy) (vp8-decode-splitmvs buf mb-x mb-y bx by)
              (declare (type u32 pidx) (type s32 lmx lmy))
              (values +vp8-mode-split+ pidx lmx lmy))
            (let ((my (+ by (vp8-read-mv-comp buf 0)))
                  (mx (+ bx (vp8-read-mv-comp buf 1))))
              (declare (type s32 my mx))
              (values +vp8-mode-mv+ 4 mx my)))))))

;;; ---- VP8 Coefficient Decoding ---------------------------------------------------------------

(defun vp8-decode-block (part buf out out-off ptype start-i ctx0 qdc qac)
  "Decode one 4x4 VP8 coefficient block into OUT[OUT-OFF..+15] -> last coeff idx+1 (0 if all zero)."
  (declare (type u32 part out-off ptype start-i ctx0)
           (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf)
           (type s32 qdc qac))
  (let ((olen (length out)))
    (declare (type u32 olen))
    (when (or (>= part 10) (>= ptype 4) (>= start-i 16) (>= ctx0 3) (> (+ out-off 16) olen))
      (return-from vp8-decode-block 0))
    (let* ((i start-i)
           (pbase (* ptype 264))
           (pb (+ pbase (* (aref *vp8-coeff-band* (logand i 15)) 33) (* ctx0 11)))
           (bd-high (aref *vbd-high* part))
           (bd-val  (aref *vbd-val* part))
           (bd-bits (aref *vbd-bits* part))
           (bd-pos  (aref *vbd-pos* part))
           (bd-end  (aref *vbd-end* part)))
      (declare (type u32 i pbase pb bd-pos bd-end)
               (type u8 bd-high bd-bits) (type u64 bd-val))
      (vid-local-bd-refill buf)
      (when (or (> (+ pb 10) 1055)
                (= (vid-local-bd-bit-fast (aref *vp8-tok-prob* pb)) 0))
        (setf (aref *vbd-high* part) bd-high
              (aref *vbd-val* part) bd-val
              (aref *vbd-bits* part) bd-bits
              (aref *vbd-pos* part) bd-pos)
        (return-from vp8-decode-block 0))
      (let ((skip-eob 1))
        (declare (type u32 skip-eob))
        (loop while (< i 16) do
          (when (> (+ pb 10) 1055) (return))
          (vid-local-bd-refill buf)
          (when (= skip-eob 0)
            (when (= (vid-local-bd-bit-fast (aref *vp8-tok-prob* pb)) 0)
              (return)))
          (setq skip-eob 0)
          (if (= (vid-local-bd-bit-fast (aref *vp8-tok-prob* (+ pb 1))) 0)
              (progn
                (setq i (+ i 1))
                (when (= i 16) (return))
                (setq pb (+ pbase (* (aref *vp8-coeff-band* (logand i 15)) 33))
                      skip-eob 1))
              (let ((coeff 1) (nctx 1))
                (declare (type s32 coeff) (type u32 nctx))
                (when (/= (vid-local-bd-bit-fast (aref *vp8-tok-prob* (+ pb 2))) 0)
                  (setq nctx 2)
                  (vid-local-bd-refill buf)
                  (if (= (vid-local-bd-bit-fast (aref *vp8-tok-prob* (+ pb 3))) 0)
                      (let ((c (vid-local-bd-bit-fast (aref *vp8-tok-prob* (+ pb 4)))))
                        (declare (type u32 c))
                        (when (/= c 0)
                          (setq c (+ c (vid-local-bd-bit-fast (aref *vp8-tok-prob* (+ pb 5))))))
                        (setq coeff (the s32 (+ c 2))))
                      (if (= (vid-local-bd-bit-fast (aref *vp8-tok-prob* (+ pb 6))) 0)
                          (if (= (vid-local-bd-bit-fast (aref *vp8-tok-prob* (+ pb 7))) 0)
                              (setq coeff (the s32 (+ 5 (vid-local-bd-bit-fast 159))))
                              (setq coeff (the s32 (+ 7 (ash (vid-local-bd-bit-fast 165) 1)
                                                        (vid-local-bd-bit buf 145)))))
                          (let* ((a (vid-local-bd-bit-fast (aref *vp8-tok-prob* (+ pb 8))))
                                 (b (vid-local-bd-bit-fast (aref *vp8-tok-prob* (+ pb 9 a))))
                                 (cat (logior (ash a 1) b))
                                 (coff (case cat (0 0) (1 3) (2 7) (t 12)))
                                 (clen (case cat (0 3) (1 4) (2 5) (t 11)))
                                 (v 0))
                            (declare (type u32 a b cat coff clen v))
                            (when (<= (+ coff clen) 25)
                              (dotimes (k clen)
                                (setq v (logior (ash v 1) (vid-local-bd-bit buf (aref *vp8-cat-probs* (+ coff k)))))))
                            (setq coeff (the s32 (+ 3 (ash 8 cat) v))))))
                  (vid-local-bd-refill buf))
                (when (/= (vid-local-bd-sign-fast) 0) (setq coeff (- coeff)))
                (let ((q (if (= i 0) qdc qac))
                      (z (logand (aref *vp8-zigzag* (logand i 15)) 15)))
                  (declare (type s32 q) (type u32 z))
                  (setf (aref out (+ out-off z)) (the s16 (* coeff q))))
                (setq i (+ i 1))
                (when (< i 16)
                  (setq pb (+ pbase (* (aref *vp8-coeff-band* (logand i 15)) 33) (* nctx 11))))))))
      (setf (aref *vbd-high* part) bd-high
            (aref *vbd-val* part) bd-val
            (aref *vbd-bits* part) bd-bits
            (aref *vbd-pos* part) bd-pos)
      i)))

;;; ---- VP8 Motion Compensation Helper ---------------------------------------------------------

(defun vp8-mc-plane (dst-plane doff dstride src-plane sorigin sstride sw sh bx by bw bh mvx mvy luma-p)
  (declare 
           (type u32 doff dstride sorigin sstride sw sh bw bh luma-p)
           (type s32 bx by mvx mvy))
  (let* ((fx (if (/= luma-p 0) (logand (ash mvx 1) 7) (logand mvx 7)))
         (fy (if (/= luma-p 0) (logand (ash mvy 1) 7) (logand mvy 7)))
         (ix (+ bx (if (/= luma-p 0) (ash mvx -2) (ash mvx -3))))
         (iy (+ by (if (/= luma-p 0) (ash mvy -2) (ash mvy -3))))
         (bilin (if (> *vp8-profile* 0) 1 0))
         (pad (if (/= luma-p 0) 28 12)))
    (declare (type u32 fx fy bilin) (type s32 ix iy pad))
    (if (and (>= ix (- pad)) (<= (+ ix (the s32 bw)) (+ (the s32 sw) pad))
             (>= iy (- pad)) (<= (+ iy (the s32 bh)) (+ (the s32 sh) pad)))
        (let ((soff (the u32 (+ (the s32 sorigin) (* iy (the s32 sstride)) ix))))
          (declare (type u32 soff))
          (vid-vp8-mc dst-plane doff dstride src-plane soff sstride bw bh fx fy bilin))
        (progn
          (vid-emulate-edge src-plane sorigin sstride sw sh (- ix 2) (- iy 2) (+ bw 5) (+ bh 5))
          (vid-vp8-mc dst-plane doff dstride *vid-edge-buf* (+ (* 2 72) 2) 72 bw bh fx fy bilin))))
  nil)

(defun vp8-mc-part (cur-slot ref-slot bx by bw bh mvx mvy)
  (declare (type u32 cur-slot ref-slot bw bh) (type s32 bx by mvx mvy))
  (let* ((ys (aref *vid-slot-ys* cur-slot))
         (yo (aref *vid-slot-yo* cur-slot))
         (cs (aref *vid-slot-cs* cur-slot))
         (co (aref *vid-slot-co* cur-slot))
         (rys (aref *vid-slot-ys* ref-slot))
         (ryo (aref *vid-slot-yo* ref-slot))
         (rcs (aref *vid-slot-cs* ref-slot))
         (rco (aref *vid-slot-co* ref-slot))
         (pw (ash *vp8-mbw* 4))
         (ph (ash *vp8-mbh* 4))
         (uvmvx (if (= *vp8-profile* 3) (logand mvx -8) mvx))
         (uvmvy (if (= *vp8-profile* 3) (logand mvy -8) mvy)))
    (declare (type u32 ys yo cs co rys ryo rcs rco pw ph) (type s32 uvmvx uvmvy))
    ;; Y
    (vp8-mc-plane *vid-pool-y* (the u32 (+ (the s32 yo) (* by (the s32 ys)) bx)) ys
                  *vid-pool-y* ryo rys pw ph bx by bw bh mvx mvy 1)
    ;; U & V
    (let ((cbx (ash bx -1)) (cby (ash by -1)) (cbw (ash bw -1)) (cbh (ash bh -1))
          (cpw (ash pw -1)) (cph (ash ph -1)))
      (declare (type s32 cbx cby) (type u32 cbw cbh cpw cph))
      (let ((cdoff (the u32 (+ (the s32 co) (* cby (the s32 cs)) cbx))))
        (declare (type u32 cdoff))
        (vp8-mc-plane *vid-pool-u* cdoff cs *vid-pool-u* rco rcs cpw cph cbx cby cbw cbh uvmvx uvmvy 0)
        (vp8-mc-plane *vid-pool-v* cdoff cs *vid-pool-v* rco rcs cpw cph cbx cby cbw cbh uvmvx uvmvy 0))))
  nil)

;;; ---- VP8 Frame Decode Pipeline --------------------------------------------------------------

(defun vp8-ref-slot-idx (ref)
  (declare (type u32 ref))
  (case ref (1 *vp8-slot-last*) (2 *vp8-slot-golden*) (t *vp8-slot-altref*)))

(defun vp8-filter-frame (cur-slot)
  (declare (type u32 cur-slot))
  (when (= *vp8-lf-level* 0) (return-from vp8-filter-frame nil))
  (let ((mbw *vp8-mbw*) (mbh *vp8-mbh*)
        (ys (aref *vid-slot-ys* cur-slot)) (yo (aref *vid-slot-yo* cur-slot))
        (cs (aref *vid-slot-cs* cur-slot)) (co (aref *vid-slot-co* cur-slot))
        (sharp *vp8-lf-sharp*) (simple *vp8-lf-simple*) (key *vp8-keyframe*))
    (declare (type u32 mbw mbh ys yo cs co sharp simple key))
    (dotimes (mby mbh)
      (dotimes (mbx mbw)
        (let* ((mi (+ (* mby mbw) mbx))
               (seg (aref *vp8-mb-seg* mi))
               (ref (aref *vp8-mb-ref* mi))
               (mode (aref *vp8-mb-mode* mi))
               (skip (aref *vp8-mb-skip* mi))
               (lvl (if (/= *vp8-seg-en* 0)
                        (if (/= *vp8-seg-abs* 0)
                            (aref *vp8-seg-lf* seg)
                            (+ (the s32 *vp8-lf-level*) (aref *vp8-seg-lf* seg)))
                        (the s32 *vp8-lf-level*))))
          (declare (type u32 mi seg ref mode skip) (type s32 lvl))
          (when (/= *vp8-lf-delta-en* 0)
            (setq lvl (+ lvl (aref *vp8-lf-ref-d* ref)))
            (when (>= mode +vp8-mode-bpred+)
              (setq lvl (+ lvl (aref *vp8-lf-mode-d* (- mode +vp8-mode-bpred+))))))
          (setq lvl (vid-max-s32 0 (vid-min-s32 63 lvl)))
          (when (> lvl 0)
            (let* ((ilim lvl))
              (declare (type s32 ilim))
              (when (> sharp 0)
                (setq ilim (ash ilim (- (the s32 (ash (+ sharp 3) -2)))))
                (setq ilim (vid-min-s32 ilim (- 9 (the s32 sharp)))))
              (setq ilim (vid-max-s32 ilim 1))
              (let* ((blim (+ (* 2 lvl) ilim))
                     (mlim (+ blim 4))
                     (hev (cond ((< lvl 15) 0)
                                ((/= key 0) (if (< lvl 40) 1 2))
                                ((< lvl 20) 1)
                                ((< lvl 40) 2)
                                (t 3)))
                     (inner (or (= skip 0) (= mode +vp8-mode-bpred+) (= mode +vp8-mode-split+)))
                     (yp (+ yo (* (* mby 16) ys) (* mbx 16)))
                     (cp (+ co (* (* mby 8) cs) (* mbx 8))))
                (declare (type s32 blim mlim hev) (type u32 yp cp))
                ;; Vertical edges (filtered horizontally: along=stride, perp=1)
                (when (> mbx 0)
                  (vid-vp8-lpf-edge *vid-pool-y* yp 16 ys 1 mlim ilim hev 1 simple)
                  (when (= simple 0)
                    (vid-vp8-lpf-edge *vid-pool-u* cp 8 cs 1 mlim ilim hev 1 0)
                    (vid-vp8-lpf-edge *vid-pool-v* cp 8 cs 1 mlim ilim hev 1 0)))
                (when inner
                  (vid-vp8-lpf-edge *vid-pool-y* (+ yp 4)  16 ys 1 blim ilim hev 0 simple)
                  (vid-vp8-lpf-edge *vid-pool-y* (+ yp 8)  16 ys 1 blim ilim hev 0 simple)
                  (vid-vp8-lpf-edge *vid-pool-y* (+ yp 12) 16 ys 1 blim ilim hev 0 simple)
                  (when (= simple 0)
                    (vid-vp8-lpf-edge *vid-pool-u* (+ cp 4) 8 cs 1 blim ilim hev 0 0)
                    (vid-vp8-lpf-edge *vid-pool-v* (+ cp 4) 8 cs 1 blim ilim hev 0 0)))
                ;; Horizontal edges (filtered vertically: along=1, perp=stride)
                (when (> mby 0)
                  (vid-vp8-lpf-edge *vid-pool-y* yp 16 1 ys mlim ilim hev 1 simple)
                  (when (= simple 0)
                    (vid-vp8-lpf-edge *vid-pool-u* cp 8 1 cs mlim ilim hev 1 0)
                    (vid-vp8-lpf-edge *vid-pool-v* cp 8 1 cs mlim ilim hev 1 0)))
                (when inner
                  (vid-vp8-lpf-edge *vid-pool-y* (+ yp (* 4 ys))  16 1 ys blim ilim hev 0 simple)
                  (vid-vp8-lpf-edge *vid-pool-y* (+ yp (* 8 ys))  16 1 ys blim ilim hev 0 simple)
                  (vid-vp8-lpf-edge *vid-pool-y* (+ yp (* 12 ys)) 16 1 ys blim ilim hev 0 simple)
                  (when (= simple 0)
                    (vid-vp8-lpf-edge *vid-pool-u* (+ cp (* 4 cs)) 8 1 cs blim ilim hev 0 0)
                    (vid-vp8-lpf-edge *vid-pool-v* (+ cp (* 4 cs)) 8 1 cs blim ilim hev 0 0))))))))))
  nil)

(defun vp8-pick-free-slot ()
  "Find a slot in 9..12 not currently held by last/golden/altref."
  (dotimes (i 4)
    (let ((s (+ 9 i)))
      (declare (type u32 s))
      (when (and (/= s *vp8-slot-last*) (/= s *vp8-slot-golden*) (/= s *vp8-slot-altref*))
        (return-from vp8-pick-free-slot s))))
  9)

(defun vp8-decode-frame (h buf n)
  "Decode one VP8 frame from BUF[0..N) -> 1 (shown or nvdec mode), 0 (invisible), or -4 (invalid)."
  (declare (type u32 h n)
           (type (simple-array (unsigned-byte 8) (#.+media-stage-cap+)) buf))
  (let ((rc (vp8-parse-header buf n)))
    (declare (type s32 rc))
    (when (< rc 0) (return-from vp8-decode-frame rc)))
  (let* ((cur (vp8-pick-free-slot))
         (mbw *vp8-mbw*) (mbh *vp8-mbh*)
         (nparts *vp8-nparts*) (pmask (- nparts 1)))
    (declare (type u32 cur mbw mbh nparts pmask))
    (setq *vp8-slot-cur* cur)
    (vid-slot-init cur *vp8-w* *vp8-h* 16)
    (let ((ys (aref *vid-slot-ys* cur)) (yo (aref *vid-slot-yo* cur))
          (cs (aref *vid-slot-cs* cur)) (co (aref *vid-slot-co* cur)))
      (declare (type u32 ys yo cs co))
      ;; Initialize above-row border to 127 for mby=0 top-right 4x4 intra pred
      (dotimes (i (+ (* mbw 16) 4))
        (setf (aref *vid-pool-y* (+ (- yo ys) i)) 127))
      ;; Zero top contexts for frame start
      (dotimes (i (* mbw 9)) (setf (aref *vp8-top-nnz* i) 0))
      (dotimes (i (* mbw 4))
        (setf (aref *vp8-top-bmode* i) 0 (aref *vp8-top-bmvx* i) 0 (aref *vp8-top-bmvy* i) 0))
      ;; Decode macroblocks in raster order
      (dotimes (mby mbh)
        (let ((part (+ 1 (logand mby pmask))))
          (declare (type u32 part))
          (dotimes (i 9) (setf (aref *vp8-left-nnz* i) 0))
          (dotimes (i 4)
            (setf (aref *vp8-left-bmode* i) 0 (aref *vp8-left-bmvx* i) 0 (aref *vp8-left-bmvy* i) 0))
          (dotimes (mbx mbw)
            (let* ((mi (+ (* mby mbw) mbx))
                   (seg (if (/= *vp8-seg-upd-map* 0)
                            (let ((b0 (vid-bd-bit 0 buf (aref *vp8-seg-prob* 0))))
                              (declare (type u32 b0))
                              (+ (vid-bd-bit 0 buf (aref *vp8-seg-prob* (+ 1 b0))) (* 2 b0)))
                            (if (/= *vp8-seg-en* 0) (aref *vp8-mb-seg* mi) 0)))
                   (skip (if (/= *vp8-mbskip-en* 0) (vid-bd-bit 0 buf *vp8-prob-skip*) 0))
                   (ref 0) (mode 0) (uv-mode 0) (part-idx 4) (mvx 0) (mvy 0))
              (declare (type u32 mi seg skip ref mode uv-mode part-idx) (type s32 mvx mvy))
              (setf (aref *vp8-mb-seg* mi) seg)
              ;; Decode MB mode & MVs
              (cond
                ((/= *vp8-keyframe* 0)
                 (setq mode (vp8-read-y16-kf buf))
                 (if (= mode +vp8-mode-bpred+)
                     (let ((tb (* mbx 4)))
                       (declare (type u32 tb))
                       (dotimes (by 4)
                         (dotimes (bx 4)
                           (let* ((am (aref *vp8-top-bmode* (+ tb bx)))
                                  (lm (aref *vp8-left-bmode* by))
                                  (bm (vp8-read-bmode buf *vp8-kf-bmode-prob* (* (+ (* am 10) lm) 9))))
                             (declare (type u32 am lm bm))
                             (setf (aref *vp8-cur-bmode* (+ (* by 4) bx)) bm
                                   (aref *vp8-top-bmode* (+ tb bx)) bm
                                   (aref *vp8-left-bmode* by) bm)))))
                     (let ((bm (case mode (0 0) (1 2) (2 3) (t 1)))
                           (tb (* mbx 4)))
                       (declare (type u32 bm tb))
                       (dotimes (i 4)
                         (setf (aref *vp8-top-bmode* (+ tb i)) bm
                               (aref *vp8-left-bmode* i) bm))))
                 (setq uv-mode (vp8-read-uv-mode buf 142 114 183)))
                ((/= (vid-bd-bit 0 buf *vp8-prob-intra*) 0)
                 ;; Inter MB
                 (setq ref (if (= (vid-bd-bit 0 buf *vp8-prob-last*) 0)
                               1
                               (if (= (vid-bd-bit 0 buf *vp8-prob-golden*) 0) 2 3)))
                 (multiple-value-setq (mode part-idx mvx mvy) (vp8-decode-mvs buf mbx mby mi ref))
                 (when (/= mode +vp8-mode-split+)
                   (let ((tb (* mbx 4)))
                     (declare (type u32 tb))
                     (dotimes (i 4)
                       (setf (aref *vp8-top-bmvx* (+ tb i)) (the s16 mvx)
                             (aref *vp8-top-bmvy* (+ tb i)) (the s16 mvy)
                             (aref *vp8-left-bmvx* i) (the s16 mvx)
                             (aref *vp8-left-bmvy* i) (the s16 mvy))))))
                (t
                 ;; Intra MB in interframe
                 (setq mode (vp8-read-y16-inter buf))
                 (when (= mode +vp8-mode-bpred+)
                   (dotimes (i 16)
                     (setf (aref *vp8-cur-bmode* i) (vp8-read-bmode buf *vp8-inter-bmode-prob* 0))))
                 (setq uv-mode (vp8-read-uv-mode buf (aref *vp8-uv-prob* 0)
                                                 (aref *vp8-uv-prob* 1) (aref *vp8-uv-prob* 2)))
                 (let ((tb (* mbx 4)))
                   (declare (type u32 tb))
                   (dotimes (i 4)
                     (setf (aref *vp8-top-bmvx* (+ tb i)) 0 (aref *vp8-top-bmvy* (+ tb i)) 0
                           (aref *vp8-left-bmvx* i) 0 (aref *vp8-left-bmvy* i) 0)))))
              (setf (aref *vp8-mb-ref* mi) ref
                    (aref *vp8-mb-mode* mi) mode
                    (aref *vp8-mb-part* mi) part-idx
                    (aref *vp8-mb-mvx* mi) (the s16 mvx)
                    (aref *vp8-mb-mvy* mi) (the s16 mvy))
              ;; Decode coefficients
              (let ((nnz-tot 0)
                    (tb (* mbx 9))
                    (has-y2 (and (/= mode +vp8-mode-bpred+) (/= mode +vp8-mode-split+))))
                (declare (type u32 nnz-tot tb))
                (if (/= skip 0)
                    (progn
                      (dotimes (i 24) (setf (aref *vp8-blk-eob* i) 0))
                      (dotimes (i 8) (setf (aref *vp8-top-nnz* (+ tb i)) 0 (aref *vp8-left-nnz* i) 0))
                      (when has-y2 (setf (aref *vp8-top-nnz* (+ tb 8)) 0 (aref *vp8-left-nnz* 8) 0)))
                    (let* ((qb (* seg 6))
                           (q-ydc  (the s32 (aref *vp8-qmat* qb)))
                           (q-yac  (the s32 (aref *vp8-qmat* (+ qb 1))))
                           (q-y2dc (the s32 (aref *vp8-qmat* (+ qb 2))))
                           (q-y2ac (the s32 (aref *vp8-qmat* (+ qb 3))))
                           (q-uvdc (the s32 (aref *vp8-qmat* (+ qb 4))))
                           (q-uvac (the s32 (aref *vp8-qmat* (+ qb 5))))
                           (lstart (if has-y2 1 0))
                           (ltype  (if has-y2 0 3))
                           (bdc 0))
                      (declare (type u32 qb lstart ltype bdc) (type s32 q-ydc q-yac q-y2dc q-y2ac q-uvdc q-uvac))
                      (when has-y2
                        (let* ((ctx (+ (aref *vp8-top-nnz* (+ tb 8)) (aref *vp8-left-nnz* 8)))
                               (eob (vp8-decode-block part buf *vp8-y2-dc* 0 1 0 ctx q-y2dc q-y2ac))
                               (nz (if (/= eob 0) 1 0)))
                          (declare (type u32 ctx eob nz))
                          (setf (aref *vp8-top-nnz* (+ tb 8)) nz (aref *vp8-left-nnz* 8) nz)
                          (when (/= eob 0)
                            (setq nnz-tot (+ nnz-tot eob) bdc 1)
                            (vid-vp8-iwht4x4 *vp8-y2-dc* *vp8-blocks*))))
                      (dotimes (by 4)
                        (dotimes (bx 4)
                          (let* ((bi (+ (* by 4) bx))
                                 (ctx (+ (aref *vp8-top-nnz* (+ tb bx)) (aref *vp8-left-nnz* by)))
                                 (eob (vp8-decode-block part buf *vp8-blocks* (ash bi 4) ltype lstart ctx q-ydc q-yac))
                                 (nz (if (/= eob 0) 1 0)))
                            (declare (type u32 bi ctx eob nz))
                            (setf (aref *vp8-blk-eob* bi) (+ eob bdc)
                                  (aref *vp8-top-nnz* (+ tb bx)) nz
                                  (aref *vp8-left-nnz* by) nz)
                            (setq nnz-tot (+ nnz-tot eob)))))
                      ;; U blocks (bi 16..19, nnz indices 4..5)
                      (dotimes (by 2)
                        (dotimes (bx 2)
                          (let* ((bi (+ 16 (* by 2) bx))
                                 (ctx (+ (aref *vp8-top-nnz* (+ tb 4 bx)) (aref *vp8-left-nnz* (+ 4 by))))
                                 (eob (vp8-decode-block part buf *vp8-blocks* (ash bi 4) 2 0 ctx q-uvdc q-uvac))
                                 (nz (if (/= eob 0) 1 0)))
                            (declare (type u32 bi ctx eob nz))
                            (setf (aref *vp8-blk-eob* bi) eob
                                  (aref *vp8-top-nnz* (+ tb 4 bx)) nz
                                  (aref *vp8-left-nnz* (+ 4 by)) nz)
                            (setq nnz-tot (+ nnz-tot eob)))))
                      ;; V blocks (bi 20..23, nnz indices 6..7)
                      (dotimes (by 2)
                        (dotimes (bx 2)
                          (let* ((bi (+ 20 (* by 2) bx))
                                 (ctx (+ (aref *vp8-top-nnz* (+ tb 6 bx)) (aref *vp8-left-nnz* (+ 6 by))))
                                 (eob (vp8-decode-block part buf *vp8-blocks* (ash bi 4) 2 0 ctx q-uvdc q-uvac))
                                 (nz (if (/= eob 0) 1 0)))
                            (declare (type u32 bi ctx eob nz))
                            (setf (aref *vp8-blk-eob* bi) eob
                                  (aref *vp8-top-nnz* (+ tb 6 bx)) nz
                                  (aref *vp8-left-nnz* (+ 6 by)) nz)
                            (setq nnz-tot (+ nnz-tot eob)))))))
                (setf (aref *vp8-mb-skip* mi) (if (= nnz-tot 0) 1 0))
                ;; Prediction + IDCT reconstruction
                (let ((yp (+ yo (* (* mby 16) ys) (* mbx 16)))
                      (cp (+ co (* (* mby 8) cs) (* mbx 8))))
                  (declare (type u32 yp cp))
                  (if (= ref 0)
                      ;; Intra reconstruction
                      (progn
                        (if (= mode +vp8-mode-bpred+)
                            (let ((tr-right (+ (- yp ys) 16)))
                              (declare (type u32 tr-right))
                              (when (and (> mby 0) (= (+ mbx 1) mbw))
                                ;; Rightmost MB column: extend top MB's last pixel (at yp - ys + 15)
                                (let ((ep (aref *vid-pool-y* (+ (- yp ys) 15))))
                                  (declare (type u32 ep))
                                  (setf (aref *vid-pool-y* (+ (- yp ys) 16)) ep
                                        (aref *vid-pool-y* (+ (- yp ys) 17)) ep
                                        (aref *vid-pool-y* (+ (- yp ys) 18)) ep
                                        (aref *vid-pool-y* (+ (- yp ys) 19)) ep)))
                              (dotimes (by 4)
                                (dotimes (bx 4)
                                  (let* ((bi (+ (* by 4) bx))
                                         (bp (+ yp (* (* by 4) ys) (* bx 4)))
                                         (ht (if (or (> mby 0) (> by 0)) 1 0))
                                         (hl (if (or (> mbx 0) (> bx 0)) 1 0))
                                         (tro (cond ((and (= mby 0) (= by 0)) 0)
                                                    ((< bx 3) (+ (- bp ys) 4))
                                                    (t tr-right))))
                                    (declare (type u32 bi bp ht hl tro))
                                    (vid-vp8-pred-4x4 *vid-pool-y* bp ys (aref *vp8-cur-bmode* bi) ht hl tro)
                                    (vid-vp8-idct4x4-add *vid-pool-y* bp ys *vp8-blocks* (ash bi 4) (aref *vp8-blk-eob* bi))))))
                            (progn
                              (vid-vp8-pred-mb *vid-pool-y* yp ys 16 mode (if (> mby 0) 1 0) (if (> mbx 0) 1 0))
                              (when (/= nnz-tot 0)
                                (dotimes (by 4)
                                  (dotimes (bx 4)
                                    (let ((bi (+ (* by 4) bx)))
                                      (declare (type u32 bi))
                                      (vid-vp8-idct4x4-add *vid-pool-y* (+ yp (* (* by 4) ys) (* bx 4)) ys
                                                           *vp8-blocks* (ash bi 4) (aref *vp8-blk-eob* bi))))))))
                        (vid-vp8-pred-mb *vid-pool-u* cp cs 8 uv-mode (if (> mby 0) 1 0) (if (> mbx 0) 1 0))
                        (vid-vp8-pred-mb *vid-pool-v* cp cs 8 uv-mode (if (> mby 0) 1 0) (if (> mbx 0) 1 0))
                        (when (/= nnz-tot 0)
                          (dotimes (by 2)
                            (dotimes (bx 2)
                              (let ((uoff (+ cp (* (* by 4) cs) (* bx 4)))
                                    (ui (+ 16 (* by 2) bx))
                                    (vi (+ 20 (* by 2) bx)))
                                (declare (type u32 uoff ui vi))
                                (vid-vp8-idct4x4-add *vid-pool-u* uoff cs *vp8-blocks* (ash ui 4) (aref *vp8-blk-eob* ui))
                                (vid-vp8-idct4x4-add *vid-pool-v* uoff cs *vp8-blocks* (ash vi 4) (aref *vp8-blk-eob* vi)))))))
                      ;; Inter reconstruction
                      (let ((rslot (vp8-ref-slot-idx ref))
                            (x0 (the s32 (* mbx 16)))
                            (y0 (the s32 (* mby 16))))
                        (declare (type u32 rslot) (type s32 x0 y0))
                        (case part-idx
                          (4 (vp8-mc-part cur rslot x0 y0 16 16 mvx mvy))
                          (0 (vp8-mc-part cur rslot x0 y0       16 8 (the s32 (aref *vp8-cur-bmvx* 0)) (the s32 (aref *vp8-cur-bmvy* 0)))
                             (vp8-mc-part cur rslot x0 (+ y0 8) 16 8 (the s32 (aref *vp8-cur-bmvx* 1)) (the s32 (aref *vp8-cur-bmvy* 1))))
                          (1 (vp8-mc-part cur rslot x0       y0 8 16 (the s32 (aref *vp8-cur-bmvx* 0)) (the s32 (aref *vp8-cur-bmvy* 0)))
                             (vp8-mc-part cur rslot (+ x0 8) y0 8 16 (the s32 (aref *vp8-cur-bmvx* 1)) (the s32 (aref *vp8-cur-bmvy* 1))))
                          (2 (vp8-mc-part cur rslot x0       y0       8 8 (the s32 (aref *vp8-cur-bmvx* 0)) (the s32 (aref *vp8-cur-bmvy* 0)))
                             (vp8-mc-part cur rslot (+ x0 8) y0       8 8 (the s32 (aref *vp8-cur-bmvx* 1)) (the s32 (aref *vp8-cur-bmvy* 1)))
                             (vp8-mc-part cur rslot x0       (+ y0 8) 8 8 (the s32 (aref *vp8-cur-bmvx* 2)) (the s32 (aref *vp8-cur-bmvy* 2)))
                             (vp8-mc-part cur rslot (+ x0 8) (+ y0 8) 8 8 (the s32 (aref *vp8-cur-bmvx* 3)) (the s32 (aref *vp8-cur-bmvy* 3))))
                          (t ;; 3: 4x4 split
                           (let ((rys (aref *vid-slot-ys* rslot)) (ryo (aref *vid-slot-yo* rslot))
                                 (rcs (aref *vid-slot-cs* rslot)) (rco (aref *vid-slot-co* rslot))
                                 (pw (ash mbw 4)) (ph (ash mbh 4)))
                             (declare (type u32 rys ryo rcs rco pw ph))
                             (dotimes (by 4)
                               (dotimes (bx 4)
                                 (let ((bi (+ (* by 4) bx)))
                                   (declare (type u32 bi))
                                   (vp8-mc-plane *vid-pool-y* (+ yp (* (* by 4) ys) (* bx 4)) ys
                                                 *vid-pool-y* ryo rys pw ph (+ x0 (the s32 (* bx 4))) (+ y0 (the s32 (* by 4)))
                                                 4 4 (the s32 (aref *vp8-cur-bmvx* bi)) (the s32 (aref *vp8-cur-bmvy* bi)) 1))))
                             (let ((cpw (ash pw -1)) (cph (ash ph -1))
                                   (cx0 (ash x0 -1)) (cy0 (ash y0 -1)))
                               (declare (type u32 cpw cph) (type s32 cx0 cy0))
                               (dotimes (by 2)
                                 (dotimes (bx 2)
                                   (let* ((i0 (+ (* (* by 2) 4) (* bx 2)))
                                          (sx (+ (the s32 (aref *vp8-cur-bmvx* i0))
                                                 (the s32 (aref *vp8-cur-bmvx* (+ i0 1)))
                                                 (the s32 (aref *vp8-cur-bmvx* (+ i0 4)))
                                                 (the s32 (aref *vp8-cur-bmvx* (+ i0 5)))))
                                          (sy (+ (the s32 (aref *vp8-cur-bmvy* i0))
                                                 (the s32 (aref *vp8-cur-bmvy* (+ i0 1)))
                                                 (the s32 (aref *vp8-cur-bmvy* (+ i0 4)))
                                                 (the s32 (aref *vp8-cur-bmvy* (+ i0 5)))))
                                          (ux (ash (+ sx (if (< sx 0) 1 2)) -2))
                                          (uy (ash (+ sy (if (< sy 0) 1 2)) -2))
                                          (cdoff (+ cp (* (* by 4) cs) (* bx 4))))
                                     (declare (type u32 i0 cdoff) (type s32 sx sy ux uy))
                                     (when (= *vp8-profile* 3) (setq ux (logand ux -8) uy (logand uy -8)))
                                     (vp8-mc-plane *vid-pool-u* cdoff cs *vid-pool-u* rco rcs cpw cph
                                                   (+ cx0 (the s32 (* bx 4))) (+ cy0 (the s32 (* by 4))) 4 4 ux uy 0)
                                     (vp8-mc-plane *vid-pool-v* cdoff cs *vid-pool-v* rco rcs cpw cph
                                                   (+ cx0 (the s32 (* bx 4))) (+ cy0 (the s32 (* by 4))) 4 4 ux uy 0))))))))
                        (when (/= nnz-tot 0)
                          (dotimes (by 4)
                            (dotimes (bx 4)
                              (let ((bi (+ (* by 4) bx)))
                                (declare (type u32 bi))
                                (vid-vp8-idct4x4-add *vid-pool-y* (+ yp (* (* by 4) ys) (* bx 4)) ys
                                                     *vp8-blocks* (ash bi 4) (aref *vp8-blk-eob* bi)))))
                          (dotimes (by 2)
                            (dotimes (bx 2)
                              (let ((uoff (+ cp (* (* by 4) cs) (* bx 4)))
                                    (ui (+ 16 (* by 2) bx))
                                    (vi (+ 20 (* by 2) bx)))
                                (declare (type u32 uoff ui vi))
                                (vid-vp8-idct4x4-add *vid-pool-u* uoff cs *vp8-blocks* (ash ui 4) (aref *vp8-blk-eob* ui))
                                (vid-vp8-idct4x4-add *vid-pool-v* uoff cs *vp8-blocks* (ash vi 4) (aref *vp8-blk-eob* vi))))))))))))))
    ;; In-loop deblocking filter + pad reference frame borders (VP8 pads from MB-aligned dimensions!)
    (vp8-filter-frame cur)
    (vid-pad-slot cur (ash mbw 4) (ash mbh 4))
    ;; Update reference slots
    (let ((old-last *vp8-slot-last*)
          (old-gold *vp8-slot-golden*)
          (old-alt  *vp8-slot-altref*))
      (declare (type u32 old-last old-gold old-alt))
      (case *vp8-upd-golden*
        (1 (setq *vp8-slot-golden* cur))
        (2 (setq *vp8-slot-golden* old-last))
        (3 (setq *vp8-slot-golden* old-alt)))
      (case *vp8-upd-altref*
        (1 (setq *vp8-slot-altref* cur))
        (2 (setq *vp8-slot-altref* old-last))
        (3 (setq *vp8-slot-altref* old-gold)))
      (when (/= *vp8-upd-last* 0)
        (setq *vp8-slot-last* cur)))
    ;; Restore probabilities if refresh_entropy_probs == 0
    (when (= *vp8-upd-probs* 0)
      (dotimes (i 1056) (setf (aref *vp8-tok-prob* i) (aref *vp8-saved-tok-prob* i)))
      (dotimes (i 4)    (setf (aref *vp8-y16-prob* i) (aref *vp8-saved-y16-prob* i)))
      (dotimes (i 3)    (setf (aref *vp8-uv-prob* i)  (aref *vp8-saved-uv-prob* i)))
      (dotimes (i 38)   (setf (aref *vp8-mv-prob* i)  (aref *vp8-saved-mv-prob* i))))
    (setq *vp8-last-invisible* *vp8-invisible*)
    ;; Record active zero-copy output slot if shown OR in NVDEC decode-order mode
    (if (or (= *vp8-invisible* 0) (/= *vp8-nvdec-mode* 0))
        (progn
          (vid-set-out-slot cur)
          1)
        0))))
