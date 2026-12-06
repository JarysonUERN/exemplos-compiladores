! Analisador sintatico descendente recursivo (LL(1)) para a gramatica:
!   S  -> a [ A ] S'
!   S' -> [ A ] S' | vazio
!   A  -> B | S
!   B  -> C B'
!   B' -> : C | vazio
!   C  -> c | vazio
! Compilar: gfortran -o analisador analisador.f90
! Uso:      ./analisador "a[c:c][c]"   (sem argumento: roda os testes embutidos)
! As posicoes reportadas referem-se a entrada original (espacos contam).
module analisador_mod
  implicit none
  character(len=:), allocatable :: ent
  integer, allocatable :: mapa(:)
  integer :: pos, posErro
  logical :: erro
contains

  ! Remove espacos e acrescenta a sentinela '$'. mapa(k) guarda a posicao
  ! original do k-esimo simbolo.
  subroutine preparar(entrada)
    character(len=*), intent(in) :: entrada
    character(len=len(entrada)+1) :: buf
    integer :: m(len(entrada)+1)
    integer :: i, n

    n = 0
    do i = 1, len(entrada)
      if (entrada(i:i) /= ' ') then
        n = n + 1
        buf(n:n) = entrada(i:i)
        m(n) = i
      end if
    end do
    n = n + 1
    buf(n:n) = '$'
    m(n) = len(entrada) + 1

    ent = buf(1:n)
    mapa = m(1:n)
    pos = 1
    erro = .false.
  end subroutine preparar

  character function atual()
    atual = ent(pos:pos)
  end function atual

  subroutine erro_sintatico(esperado)
    character(len=*), intent(in) :: esperado
    character(len=12) :: num

    erro = .true.
    posErro = mapa(pos)
    write(num, '(I0)') posErro
    if (atual() == '$') then
      print '(A)', 'ERRO na posicao ' // trim(num) // ': esperado ' // esperado // &
                   ', encontrado fim da entrada inesperado'
    else
      print '(A)', 'ERRO na posicao ' // trim(num) // ': esperado ' // esperado // &
                   ', encontrado ' // "'" // atual() // "'"
    end if
  end subroutine erro_sintatico

  ! Consome o terminal esperado ou sinaliza erro.
  subroutine casar(esperado)
    character, intent(in) :: esperado

    if (erro) return
    if (atual() == esperado) then
      pos = pos + 1
    else
      call erro_sintatico("'" // esperado // "'")
    end if
  end subroutine casar

  ! S -> a [ A ] S'
  recursive subroutine S()
    if (erro) return
    call casar('a')
    call casar('[')
    call A()
    call casar(']')
    call Sl()
  end subroutine S

  ! S' -> [ A ] S'   (FIRST = '[')
  ! S' -> vazio      (FOLLOW = ']', '$')
  recursive subroutine Sl()
    if (erro) return
    select case (atual())
    case ('[')
      call casar('[')
      call A()
      call casar(']')
      call Sl()
    case (']', '$')
      ! vazio
    case default
      call erro_sintatico("'[', ']' ou fim da entrada")
    end select
  end subroutine Sl

  ! A -> S           (FIRST(S) = 'a')
  ! A -> B           (FIRST(B) = 'c', ':'; FOLLOW(A) = ']')
  recursive subroutine A()
    if (erro) return
    select case (atual())
    case ('a')
      call S()
    case ('c', ':', ']')
      call B()
    case default
      call erro_sintatico("'a', 'c', ':' ou ']'")
    end select
  end subroutine A

  ! B -> C B'
  recursive subroutine B()
    if (erro) return
    select case (atual())
    case ('c', ':', ']')
      call C()
      call Bl()
    case default
      call erro_sintatico("'c', ':' ou ']'")
    end select
  end subroutine B

  ! B' -> : C        (FIRST = ':')
  ! B' -> vazio     (FOLLOW = ']')
  recursive subroutine Bl()
    if (erro) return
    select case (atual())
    case (':')
      call casar(':')
      call C()
    case (']')
      ! vazio
    case default
      call erro_sintatico("':' ou ']'")
    end select
  end subroutine Bl

  ! C -> c           (FIRST = 'c')
  ! C -> vazio       (FOLLOW = ':', ']')
  recursive subroutine C()
    if (erro) return
    select case (atual())
    case ('c')
      call casar('c')
    case (':', ']')
      ! vazio
    case default
      call erro_sintatico("'c', ':' ou ']'")
    end select
  end subroutine C

  subroutine analisar(entrada, ok)
    character(len=*), intent(in) :: entrada
    logical, intent(out) :: ok

    call preparar(entrada)
    call S()
    if (.not. erro) then
      if (atual() /= '$') call erro_sintatico("fim da entrada")
    end if
    ok = .not. erro
    if (ok) print '(A)', 'ACEITA'
  end subroutine analisar

  subroutine testes()
    character(len=20), parameter :: casos(7) = [character(len=20) :: &
      'a[c:c][c]', 'a[a[c:c]]', 'a[]', 'a[:]', 'a[c:c:][c]', 'a[c', 'c[c]']
    character(len=10), parameter :: esperados(7) = [character(len=10) :: &
      'ACEITA', 'ACEITA', 'ACEITA', 'ACEITA', 'ERRO 6', 'ERRO 4', 'ERRO 1']
    character(len=10) :: obtido
    logical :: ok
    integer :: i, falhas

    falhas = 0
    do i = 1, size(casos)
      print '(A)', ''
      print '(A)', 'Entrada: ' // trim(casos(i))
      call analisar(trim(casos(i)), ok)
      if (ok) then
        obtido = 'ACEITA'
      else
        write(obtido, '(A,I0)') 'ERRO ', posErro
      end if
      if (trim(obtido) == trim(esperados(i))) then
        print '(A)', '  [OK] esperado: ' // trim(esperados(i))
      else
        print '(A)', '  [FALHOU] esperado: ' // trim(esperados(i)) // ', obtido: ' // trim(obtido)
        falhas = falhas + 1
      end if
    end do
    print '(A)', ''
    print '(A,I0,A,I0,A)', 'Resultado: ', size(casos) - falhas, ' de ', size(casos), ' casos OK.'
  end subroutine testes

end module analisador_mod


program analisador
  use analisador_mod
  implicit none
  character(len=:), allocatable :: entrada
  integer :: L
  logical :: ok

  if (command_argument_count() > 0) then
    call get_command_argument(1, length=L)
    allocate(character(len=L) :: entrada)
    call get_command_argument(1, entrada)
    call analisar(entrada, ok)
  else
    call testes()
  end if
end program analisador
