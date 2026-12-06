! Reconhecimento de listas de autores com regex POSIX (regcomp/regexec da libc)..
! Compilar: gfortran teste.f90 -o regex_autores
! Testado para Linux/glibc.
program regex_autores
  use iso_c_binding
  implicit none

  interface
    function regcomp(preg, pattern, cflags) bind(C, name="regcomp")
      import :: c_int, c_int64_t, c_char
      integer(c_int64_t) :: preg(*)
      character(kind=c_char) :: pattern(*)
      integer(c_int), value :: cflags
      integer(c_int) :: regcomp
    end function regcomp

    function regexec(preg, str, nmatch, pmatch, eflags) bind(C, name="regexec")
      import :: c_int, c_int64_t, c_char, c_size_t, c_ptr
      integer(c_int64_t) :: preg(*)
      character(kind=c_char) :: str(*)
      integer(c_size_t), value :: nmatch
      type(c_ptr), value :: pmatch
      integer(c_int), value :: eflags
      integer(c_int) :: regexec
    end function regexec

    subroutine regfree(preg) bind(C, name="regfree")
      import :: c_int64_t
      integer(c_int64_t) :: preg(*)
    end subroutine regfree
  end interface

  integer(c_int), parameter :: REG_EXTENDED = 1_c_int
  integer(c_int), parameter :: REG_NOSUB    = 8_c_int

  character(len=*), parameter :: autor = &
    '[A-Z][A-Z]+( [A-Z][A-Z]+)?,? [A-Z]\.( ([A-Z]|de|da|e)\.)*'

  character(len=*), parameter :: padrao = &
    '^(' // autor // '( ' // autor // ')*|' // autor // ' et al\.)$'

  integer, parameter :: NEX = 8
  character(len=60) :: exemplos(NEX)
  character(len=40) :: motivos(NEX)
  logical :: esperado(NEX)

  integer(c_int64_t) :: regex(32)
  integer(c_int) :: rc
  integer :: i, acertos
  logical :: aceita

  exemplos(1) = 'ALVES FILHO S. et al.'
  motivos(1)  = 'um autor, sufixo, sem virgula, et al.'
  esperado(1) = .true.

  exemplos(2) = 'ALVES FILHO, S.'
  motivos(2)  = 'um autor com sufixo e virgula'
  esperado(2) = .true.

  exemplos(3) = 'SOUZA, J. da. S. e.'
  motivos(3)  = 'um autor com infixos da. e e.'
  esperado(3) = .true.

  exemplos(4) = 'ALVES, S. SOUZA, J. SILVA NETO, M. R.'
  motivos(4)  = 'tres autores, sufixo, duas iniciais'
  esperado(4) = .true.

  exemplos(5) = 'ALVES, S. SOUZA, J. et al.'
  motivos(5)  = 'et al. depois de dois autores'
  esperado(5) = .false.

  exemplos(6) = 'alves, S.'
  motivos(6)  = 'sobrenome em minusculas'
  esperado(6) = .false.

  exemplos(7) = 'ALVES, S'
  motivos(7)  = 'inicial sem ponto'
  esperado(7) = .false.

  exemplos(8) = 'A, S.'
  motivos(8)  = 'sobrenome com apenas uma letra'
  esperado(8) = .false.

  rc = regcomp(regex, padrao // c_null_char, ior(REG_EXTENDED, REG_NOSUB))
  if (rc /= 0_c_int) then
    print *, 'Erro ao compilar a expressao regular. Codigo: ', rc
    stop 1
  end if

  print '(A)', '=============================================================='
  print '(A)', ' Reconhecimento de listas de autores (regex POSIX em Fortran)'
  print '(A)', '=============================================================='
  print '(A)', ' Expressao: '
  print '(2X,A)', padrao
  print '(A)', '--------------------------------------------------------------'

  acertos = 0
  do i = 1, NEX
    rc = regexec(regex, trim(exemplos(i)) // c_null_char, 0_c_size_t, &
                 c_null_ptr, 0_c_int)
    aceita = (rc == 0_c_int)

    if (i == 1) print '(A)', ' EXEMPLOS CORRETOS (esperado: ACEITA)'
    if (i == 5) then
      print '(A)', '--------------------------------------------------------------'
      print '(A)', ' EXEMPLOS INCORRETOS (esperado: REJEITA)'
    end if

    print '(A,I1,A,A)', '  ', mod(i - 1, 4) + 1, ') ', trim(exemplos(i))
    if (aceita) then
      print '(A,A)', '     Resultado: ACEITA    | ', trim(motivos(i))
    else
      print '(A,A)', '     Resultado: REJEITADA | ', trim(motivos(i))
    end if

    if (aceita .eqv. esperado(i)) acertos = acertos + 1
  end do

  print '(A)', '--------------------------------------------------------------'
  print '(A,I0,A,I0,A)', ' Resultados conforme o esperado: ', acertos, ' de ', NEX, '.'
  print '(A)', '=============================================================='

  call regfree(regex)
end program regex_autores
