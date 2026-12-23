#ifndef SHIKI_CAPI_H
#define SHIKI_CAPI_H

/* 最初に1回だけ呼ぶ */
int shiki_init(void);

/* 式をコンパイルしてハンドルを返す。失敗したら -1 */
int shiki_compile(const char *src);

/* 式を評価する。失敗したら *err に 1 が入る */
double shiki_eval(int handle,
                 int n, const char **names, const double *values,
                 int *err);

/* 直前のエラーメッセージ */
const char *shiki_last_error(void);

/* ハンドルを解放する */
void shiki_free(int handle);

#endif