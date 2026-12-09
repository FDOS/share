/* Part of FreeDOS SHARE - this file is released to the Public Domain (CC0) */
/* 
  Minimal c runtime library works with dossup.asm
 */

#define NULL 0
typedef unsigned size_t;

int main(int argc, char **argv);
int Tprintf(const char * fmt, ...);

#define NON_RES_TEXT

/*
intdos
*/

int _argc = 0;
extern char * _heap;
extern char sstack;

#ifdef __TURBOC__
/* external reference created by Borland compiler when using int main(int argc, char **argv){} */
void _setargv__() { }
#endif


void *malloc(size_t size) 
{
	char *p = _heap;
	if ( (_heap+size) >= (&sstack-0x800) ) 
	{
		/* memory exhausted, we are bumping into our stack! */
		return NULL;
	}
	_heap += size;
	return p;
}


/* returns nonzero if c is a whitespace character - 
   space, horizontal tab, line feed, carriage return, form feed, or vertical tab 
 */
int isspace(int c)
{
	return (c==' ') || (c=='\t') || (c=='\n') || (c=='\r') || (c=='\f') || (c=='\v');
}

/* returns nonzero if c is a control character, c */
int iscntrl(int c)
{
	return (c <= 0x1f) || (c==0x7f);
}

#define isargdelim(c) (isspace(c) || iscntrl(c) || (c==',') || (c==';') || (c=='='))

/* returns DOS exit code if doesn't stay resident */
int _cstart(void) 
{
	char *cmdline = &sstack;  /* 0x81 is offset of command line in _psp, copied to start of stack */
	char *argv[9];
	char *p;
	int i;

	for (p = cmdline, i = 1, argv[0]=cmdline; *p && (*p!='\r'); p++)
	{
		register char c = *p;
		if (isargdelim(c))
		{
			/* terminate argv[i] */
			*p = '\0';  
			/* skip whitespace and other characters to advance to start of next argument (or reach end) */
			for(p++; *p && (*p!='\r') && isargdelim(*p); p++) {}
			if (*p && (*p!='\r')) 
			{
				/* get start of next argument */
				argv[i] = p;
				i++;
			}
		}
	}
	*p = '\0';
	_argc = i;
	
#ifdef DEBUG
	Tprintf("argc = %i\n", _argc);
	Tprintf("cmdline=[%s]\n", cmdline);
	for (i = 0; i < _argc; i++)
	{
		Tprintf("argv[%i]=[%s]\n", i, argv[i]);
	}
#endif
	
	return main(_argc, argv);
}


#ifndef NOCATS
/* used by kitten only, see <string.h> */
size_t strlen(const char *s) 
{
  register int i = 0;

  while (*s++)
    i++;

  return i;
}

void * memcpy(void * dst, const void * src, size_t len) 
{
  register const char *s = (const char *)src;
  register char *d = (char *)dst;
  while (len--)
    *d++ = *s++;
  return dst;
}

char * strcpy(char * dst, const char * src) 
{
  register char *d;
  for (d = dst; *src; src++, d++)
  {
    *d = *src;
  }
  *d = *src;

  return dst;
}

char * strcat(char * dst, const char * src) 
{
  strcpy(dst + strlen(dst), src);
  return dst;
}
#endif /* NOCATS */

/* returns pointer to first match to c or NULL if not in str */
char * strchr(const char *str, int c) {
	const char *p;
	for (p = str; *p; p++)
		if (*p == (char)c) return (char *)p;
	return NULL;
}

/* sets memory to val */
void * memset(void *src, int val, size_t size) {
	char *p;
	size_t i;
	for (p = src, i=0; i < size; i++, p++)
		*p = (char)val;
	return src;
}

/* Naive implementation of atol(), only decimal digits allowed, no signs */
long atol(const char *s) NON_RES_TEXT;
long atol(const char *s) {
	long val;
	const char *p;

	for (val = 0, p = s; *p; p++) {
		if (*p == ' ')
			continue;
		if (*p < '0' || *p > '9')
			break;
		val *= 10;
		val += *p - '0';
	}

	return val;
}

#ifndef NOCATS
/* kitten uses environment variables LANG and NLSPATH to find catalog file */

/* segment of the environment block, saved from PSP:2Ch by startup (dossup.asm) */
extern unsigned _environ;

#ifdef __GNUC__
#define far __far
#endif

/* the block is in its own segment, so the value is copied to a near buffer,
   valid until the next call (kitten copies LANG before it asks for NLSPATH) */
static char envvalue[128];

/* returns the value of environment variable name or NULL if not set; the
   block is a series of ASCIIZ "NAME=value" strings ended by an empty one.
   Names are compared as given (COMMAND.COM stores them in upper case).
   Only valid before free_environment() releases the block. */
char *getenv(const char *name)
{
	const char far *envptr;
	const char *n;
	size_t i;

	/* safety check, if empty return not found */
	if (!_environ || (name == NULL) || !*name)
		return NULL;

	for (envptr = (const char far *)((unsigned long)_environ << 16); *envptr; )
	{
		/* compare name with the text before the '=' */
		for (n = name; *n && (*envptr == *n); n++, envptr++)
			;
		/* was a match found */
		if ((*n == '\0') && (*envptr == '='))
		{
			/* yes, then return [truncated] copy of its value */
			for (envptr++, i = 0; *envptr && (i < sizeof(envvalue) - 1); envptr++, i++)
				envvalue[i] = *envptr;
			envvalue[i] = '\0';
			return envvalue;
		}
		/* skip rest of this string, including its '\0' */
		while (*envptr++) {}
	}

	return NULL;
}
#endif
