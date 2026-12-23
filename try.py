import ctypes

lib = ctypes.CDLL("./_build/default/capi/shiki_capi.so")

# 関数の引数と戻り値の型を宣言する(これを忘れると値が壊れる)
lib.shiki_init.restype = ctypes.c_int
lib.shiki_compile.argtypes = [ctypes.c_char_p]
lib.shiki_compile.restype = ctypes.c_int
lib.shiki_eval.argtypes = [
    ctypes.c_int,
    ctypes.c_int,
    ctypes.POINTER(ctypes.c_char_p),
    ctypes.POINTER(ctypes.c_double),
    ctypes.POINTER(ctypes.c_int),
]
lib.shiki_eval.restype = ctypes.c_double
lib.shiki_last_error.restype = ctypes.c_char_p
lib.shiki_free.argtypes = [ctypes.c_int]

lib.shiki_init()

h = lib.shiki_compile(b"$value * 10 + 1")
print("handle:", h)

names = (ctypes.c_char_p * 1)(b"value")
values = (ctypes.c_double * 1)(5.0)
err = ctypes.c_int(0)

result = lib.shiki_eval(h, 1, names, values, ctypes.byref(err))
if err.value:
    print("error:", lib.shiki_last_error().decode())
else:
    print("result:", result)
lib.shiki_free(h)