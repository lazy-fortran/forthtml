! Names in SVG and MathML, which the tokens give in small letters.
! Source: html.spec.whatwg.org/multipage/parsing.html#creating-and-inserting-nodes
module html_foreign
  use html_letters, only: is_same, lower
  use html_tokens, only: tokenizer
  use html_trees, only: svg_space, math_space, xlink_space, xml_space, xmlns_space
  implicit none
  private
  public :: adjust_attributes, svg_name

  character(len=*), parameter :: svg_attributes = &
    ' attributeName attributeType baseFrequency baseProfile calcMode clipPathUnits diffuseConstant edgeMode filterUnits'// &
    ' glyphRef gradientTransform gradientUnits kernelMatrix kernelUnitLength keyPoints keySplines keyTimes lengthAdjust'// &
    ' limitingConeAngle markerHeight markerUnits markerWidth maskContentUnits maskUnits numOctaves pathLength'// &
    ' patternContentUnits patternTransform patternUnits pointsAtX pointsAtY pointsAtZ preserveAlpha preserveAspectRatio'// &
    ' primitiveUnits refX refY repeatCount repeatDur requiredExtensions requiredFeatures specularConstant'// &
    ' specularExponent spreadMethod startOffset stdDeviation stitchTiles surfaceScale systemLanguage tableValues targetX'// &
    ' targetY textLength viewBox viewTarget xChannelSelector yChannelSelector zoomAndPan '
  character(len=*), parameter :: svg_elements = &
    ' altGlyph altGlyphDef altGlyphItem animateColor animateMotion animateTransform clipPath feBlend feColorMatrix'// &
    ' feComponentTransfer feComposite feConvolveMatrix feDiffuseLighting feDisplacementMap feDistantLight feDropShadow'// &
    ' feFlood feFuncA feFuncB feFuncG feFuncR feGaussianBlur feImage feMerge feMergeNode feMorphology feOffset'// &
    ' fePointLight feSpecularLighting feSpotLight feTile feTurbulence foreignObject glyphRef linearGradient'// &
    ' radialGradient textPath '

contains

  subroutine adjust_attributes(t, space)
    type(tokenizer), intent(inout) :: t
    integer, intent(in) :: space
    integer :: i
    do i = 1, t%attribute_count
      associate (a => t%attributes(i))
        a%space = 0
        if (space == math_space .and. is_same(t%text(a%first:a%last), 'definitionurl')) &
          t%text(a%first:a%last) = 'definitionURL'
        if (space == svg_space) call adjust_case(svg_attributes, t%text(a%first:a%last))
        call take_prefix(t%text(a%first:a%last), a%first, a%space)
      end associate
    end do
  end subroutine adjust_attributes

  subroutine take_prefix(name, first, space)         ! name begins at first, and moves behind its prefix
    character(len=*), intent(in) :: name
    integer, intent(inout) :: first, space
    integer :: n
    n = len(name)
    if (is_same(name, 'xmlns') .or. is_same(name, 'xmlns:xlink')) then
      space = xmlns_space
      if (n > 5) first = first + 6
    else if (is_same(name, 'xml:lang') .or. is_same(name, 'xml:space')) then
      space = xml_space
      first = first + 4
    else if (n > 6) then
      if (name(1:6) /= 'xlink:' .or. index(name(7:), ' ') > 0) return
      if (index(' actuate arcrole href role show title type ', ' '//name(7:)//' ') == 0) return
      space = xlink_space
      first = first + 6
    end if
  end subroutine take_prefix

  subroutine adjust_case(names, name)
    character(len=*), intent(in) :: names
    character(len=*), intent(inout) :: name
    integer :: at
    if (len(name) == 0 .or. index(name, ' ') > 0) return
    at = index(lower(names), ' '//name//' ')
    if (at > 0) name = names(at + 1:at + len(name))
  end subroutine adjust_case

  subroutine svg_name(lower_name, name)              ! of an element
    character(len=*), intent(in) :: lower_name
    character(len=:), allocatable, intent(out) :: name
    name = lower_name
    call adjust_case(svg_elements, name)
  end subroutine svg_name
end module html_foreign
