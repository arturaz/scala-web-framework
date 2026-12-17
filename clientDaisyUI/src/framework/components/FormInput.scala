package framework.components

import alleycats.Empty
import cats.syntax.all.*
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.L
import com.raquo.laminar.api.L.*
import com.raquo.laminar.inserters.DynamicInserter
import com.raquo.laminar.modifiers.Modifier
import com.raquo.laminar.nodes.{ChildNode, ReactiveElement, ReactiveHtmlElement}
import framework.data.{
  AutocompleteData,
  FormFileHolder,
  FrameworkDate,
  FrameworkDateTime,
  MaybeCollection,
  MaybeSeq,
  MaybeSignal,
}
import framework.localization.{LocalizationSupport, LocalizedErrorMessages}
import framework.sourcecode.DefinedAt
import framework.utils.{FetchRequest, UpdatableSignal, ZoomedOwnerlessSignal}
import io.scalaland.chimney.{PartialTransformer, Transformer}
import monocle.Focus.MkFocus
import org.scalajs.dom.{
  html,
  window,
  Comment,
  Element,
  HTMLDivElement,
  HTMLInputElement,
  HTMLLabelElement,
  HTMLTextAreaElement,
  HTMLUListElement,
}
import yantl.Validator

import scala.annotation.targetName
import scala.util.chaining.*

/** Various helpers for form inputs. */
object FormInput {
  def idForLabel(label: String): String = {
    label.toLowerCase.replaceAll("\\W", "_")
  }

  def validationMessages[A, TError](
    signal: Signal[A],
    validation: Option[LocalizedErrorMessages[A]],
  ): Modifier[ReactiveElement[Element]] = {
    validation match {
      case None             => emptyNode
      case Some(validation) => validationMessages(signal)(using validation)
    }
  }

  def validationMessages[A, TError](
    signal: Signal[A]
  )(using validator: LocalizedErrorMessages[A]): DynamicInserter = {
    val errorMsgs = signal.flatMapSwitch(validator.errorMessages).map { errors =>
      if (errors.isEmpty) None
      else
        Some {
          val classNameMod = cls := "text-error min-h-4"

          if (errors.sizeIs == 1) p(classNameMod, errors.head)
          else ul(classNameMod, errors.iterator.map { err => li(err) }.toArray)
        }
    }
    child.maybe <-- errorMsgs
  }

  def string[A](
    signal: ZoomedOwnerlessSignal[A],
    modifiers: Modifier[Input]*
  )(using asString: Transformer[A, String], asA: Transformer[String, A]): ReactiveHtmlElement[HTMLInputElement] = {
    input(
      `type` := "text",
      cls := "grow",
      controlled(
        value <-- signal.signal.map(asString.transform),
        onInput.mapToValue.map(asA.transform) --> signal.setTo,
      ),
      modifiers,
    )
  }

  def stringWithLabel[A](
    label: String,
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    beforeInput: Seq[Modifier[Div]] = Seq.empty,
    afterInput: Seq[Modifier[Div]] = Seq.empty,
    inputModifiers: Seq[Modifier[Input]] = Seq.empty,
    placeholder: Option[String] = None,
  )(using Transformer[A, String], Transformer[String, A]): Label = {
    L.label(
      when(label.nonEmpty || altLabel.nonEmpty)(
        div(
          cls := "label",
          beforeLabel,
          when(label.nonEmpty)(span(cls := "label-text", label)),
          when(altLabel.nonEmpty)(span(cls := "label-text-alt", altLabel)),
        )
      ),
      div(
        cls := "input input-bordered flex items-center gap-2",
        beforeInput,
        string(signal, placeholder.map(L.placeholder := _), inputModifiers),
        afterInput,
      ),
      validationMessages(signal.signal, validation),
    )
  }

  def stringWithLabelLocalized[A](
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    beforeInput: Seq[Modifier[Div]] = Seq.empty,
    afterInput: Seq[Modifier[Div]] = Seq.empty,
    inputModifiers: Seq[Modifier[Input]] = Seq.empty,
  )(using l18n: LocalizationSupport)(using Transformer[A, String], Transformer[String, A], l18n.LocaleEnum)(using
    lto: l18n.LocalizedTextOf[A]
  ): Label =
    stringWithLabel(
      label = lto.text,
      signal = signal,
      validation = validation,
      altLabel = altLabel,
      beforeLabel = beforeLabel,
      beforeInput = beforeInput,
      afterInput = afterInput,
      inputModifiers = inputModifiers,
    )

  def stringWithLabelReadOnly[A](
    label: String,
    signal: Signal[A],
    beforeInput: Seq[Modifier[ReactiveHtmlElement[html.Element]]] = Seq.empty,
    afterInput: Seq[Modifier[ReactiveHtmlElement[html.Element]]] = Seq.empty,
    inputModifiers: Seq[Modifier[ReactiveHtmlElement[HTMLDivElement]]] = Seq.empty,
  )(using transformer: Transformer[A, String]): Label = {
    L.label(
      div(cls := "label", span(cls := "label-text", label)),
      div(
        cls := "input input-bordered flex items-center gap-2",
        beforeInput,
        div(
          inputModifiers,
          child.text <-- signal.map(transformer.transform),
        ),
        afterInput,
      ),
    )
  }

  def textArea[A](
    signal: ZoomedOwnerlessSignal[A],
    modifiers: Modifier[ReactiveHtmlElement[HTMLTextAreaElement]]*
  )(using asString: Transformer[A, String], asA: Transformer[String, A]): ReactiveHtmlElement[HTMLTextAreaElement] = {
    L.textArea(
      controlled(
        value <-- signal.signal.map(asString.transform),
        onInput.mapToValue.map(asA.transform) --> signal.setTo,
      ),
      modifiers,
    )
  }

  def textAreaWithLabel[A](
    label: Seq[Modifier[Span]],
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    beforeBottomLabel: Seq[Modifier[Div]] = Seq.empty,
    bottomLabel: Seq[Modifier[Span]] = Seq.empty,
    bottomAltLabel: Seq[Modifier[Span]] = Seq.empty,
    textAreaModifiers: Seq[Modifier[ReactiveHtmlElement[HTMLTextAreaElement]]] = Seq.empty,
  )(using Transformer[A, String], Transformer[String, A]): ReactiveHtmlElement[HTMLLabelElement] = {
    L.label(
      cls := "form-control",
      when(beforeLabel.nonEmpty || label.nonEmpty || altLabel.nonEmpty)(
        div(
          cls := "label",
          beforeLabel,
          when(label.nonEmpty)(span(cls := "label-text grow", label)),
          when(altLabel.nonEmpty)(span(cls := "label-text-alt", altLabel)),
        )
      ),
      textArea(signal, cls := "textarea textarea-bordered h-24", textAreaModifiers),
      when(beforeBottomLabel.nonEmpty || bottomLabel.nonEmpty || bottomAltLabel.nonEmpty)(
        div(
          cls := "label",
          beforeBottomLabel,
          when(bottomLabel.nonEmpty)(span(cls := "label-text grow", bottomLabel)),
          when(bottomAltLabel.nonEmpty)(span(cls := "label-text-alt", bottomAltLabel)),
        )
      ),
      validationMessages(signal.signal, validation),
    )
  }

  def textAreaWithLabelLocalized[A](
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    textAreaModifiers: Seq[Modifier[ReactiveHtmlElement[HTMLTextAreaElement]]] = Seq.empty,
  )(using l18n: LocalizationSupport)(using Transformer[A, String], Transformer[String, A], l18n.LocaleEnum)(using
    lto: l18n.LocalizedTextOf[A]
  ): ReactiveHtmlElement[HTMLLabelElement] =
    textAreaWithLabel(
      label = Seq(lto.text),
      signal = signal,
      validation = validation,
      beforeLabel = beforeLabel,
      altLabel = altLabel,
      textAreaModifiers = textAreaModifiers,
    )

  def textAreaWithLabelReadOnly[A](
    label: String,
    signal: Signal[A],
    beforeLabel: Seq[Modifier[ReactiveHtmlElement[html.Element]]] = Seq.empty,
    textAreaModifiers: Seq[Modifier[ReactiveHtmlElement[HTMLDivElement]]] = Seq.empty,
  )(using t: Transformer[A, String]): ReactiveHtmlElement[HTMLLabelElement] = {
    val id = idForLabel(label)

    L.label(
      className := "form-control",
      div(
        cls := "label",
        beforeLabel,
        span(cls := "label-text grow", label),
      ),
      div(
        idAttr := id,
        cls := "textarea textarea-bordered h-24",
        textAreaModifiers,
        children <-- signal.map { a =>
          val str = t.transform(a)
          str.linesIterator.map(p(_)).toVector
        },
      ),
    )
  }

  def textLike[A](
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    inputModifiers: Seq[HtmlMod] = Seq.empty,
  )(using Transformer[A, String], Transformer[String, A])(using
    textKind: TextKindFor[A]
  ) = textKind.textKind match {
    case TextKind.SingleLine =>
      stringWithLabel(
        label = "",
        signal = signal,
        validation = validation,
        inputModifiers = inputModifiers,
      )

    case TextKind.MultiLine =>
      textAreaWithLabel(
        label = Seq.empty,
        signal = signal,
        validation = validation,
        textAreaModifiers = inputModifiers,
      )
  }

  def textLikeWithLabelLocalized[A](
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    beforeLabel: Seq[Modifier[ReactiveHtmlElement[html.Element]]] = Seq.empty,
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    inputModifiers: Seq[HtmlMod] = Seq.empty,
  )(using
    l18n: LocalizationSupport,
    toString: Transformer[A, String],
    fromString: Transformer[String, A],
    locale: l18n.LocaleEnum,
    lto: l18n.LocalizedTextOf[A],
    textKind: TextKindFor[A],
  ) = textKind.textKind match {
    case TextKind.SingleLine =>
      stringWithLabelLocalized(
        signal = signal,
        validation = validation,
        beforeLabel = beforeLabel,
        altLabel = altLabel,
        inputModifiers = inputModifiers,
      )

    case TextKind.MultiLine =>
      textAreaWithLabelLocalized(
        signal = signal,
        validation = validation,
        beforeLabel = beforeLabel,
        altLabel = altLabel,
        textAreaModifiers = inputModifiers,
      )
  }

  /** Helper to wrap an input with label elements. */
  private def withLabelWrapper(
    label: String,
    beforeLabel: Seq[Modifier[Div]],
    altLabel: Seq[Modifier[Span]],
    modInput: L.Input => L.Modifier[L.Element],
    renderPosition: RenderPosition,
  )(inputElem: L.Input): L.Modifier[L.Label] = {
    val labelElem = Option.when(label.nonEmpty)(
      span(
        cls := "label-text grow",
        renderPosition match {
          case RenderPosition.Below    => label
          case RenderPosition.Sideways => show"$label:"
        },
      )
    )

    val altLabelElem = Option.when(altLabel.nonEmpty)(
      span(
        cls := "label-text-alt",
        altLabel,
      )
    )

    val newInputElem = modInput(inputElem)

    renderPosition match {
      case RenderPosition.Below =>
        div(
          when(labelElem.isDefined || altLabelElem.isDefined)(
            div(cls := "label", beforeLabel, labelElem, altLabelElem)
          ),
          newInputElem,
        )
      case RenderPosition.Sideways =>
        div(
          cls := "flex grid-cols-2 gap-4 justify-start content-start",
          labelElem.map(elem => div(cls := "label", elem)),
          newInputElem,
          altLabelElem.map(elem => nodeSeq(div(cls := "grow"), div(cls := "label", elem))),
        )
    }
  }

  /** Helper for date/datetime input components. */
  private def dateInputBase[A](
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    modInput: L.Input => L.Modifier[L.Label],
    inputType: String,
    widthClass: String,
    toStr: A => String,
    fromStr: String => A,
  ): ReactiveHtmlElement[HTMLLabelElement] =
    L.label(
      className := "form-control",
      modInput(
        L.input(
          cls := s"input input-bordered $widthClass pl-3 pr-0",
          `type` := inputType,
          controlled(
            value <-- signal.signal.map(toStr),
            onInput.mapToValue.map(fromStr) --> signal.setTo,
          ),
        )
      ),
      validationMessages(signal.signal, validation),
    )

  def date[A](
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    modInput: L.Input => L.Modifier[L.Label] = input => input,
  )(using
    toDate: Transformer[A, FrameworkDate],
    fromDate: Transformer[FrameworkDate, A],
  ): ReactiveHtmlElement[HTMLLabelElement] =
    dateInputBase(
      signal,
      validation,
      modInput,
      inputType = "date",
      widthClass = "w-40",
      toStr = a => toDate.transform(a).asString,
      fromStr = str => fromDate.transform(FrameworkDate.fromString(str).getOrThrow),
    )

  def dateWithLabel[A](
    label: String,
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    modInput: L.Input => L.Modifier[L.Element] = input => input,
    renderPosition: RenderPosition = RenderPosition.Below,
  )(using
    toDate: Transformer[A, FrameworkDate],
    fromDate: Transformer[FrameworkDate, A],
  ): ReactiveHtmlElement[HTMLLabelElement] =
    date(signal, validation, modInput = withLabelWrapper(label, beforeLabel, altLabel, modInput, renderPosition))

  def dateWithLabelLocalized[A](
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    modInput: L.Input => L.Modifier[L.Element] = input => input,
    renderPosition: RenderPosition = RenderPosition.Below,
  )(using
    l18n: LocalizationSupport
  )(using Transformer[A, FrameworkDate], Transformer[FrameworkDate, A], l18n.LocaleEnum)(using
    lto: l18n.LocalizedTextOf[A]
  ): ReactiveHtmlElement[HTMLLabelElement] =
    dateWithLabel(lto.text, signal, validation, beforeLabel, altLabel, modInput, renderPosition)

  private val dateTimeLocalFormatter = java.time.format.DateTimeFormatter.ofPattern("yyyy-MM-dd'T'HH:mm")

  def dateTime[A](
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    modInput: L.Input => L.Modifier[L.Label] = input => input,
  )(using
    toDateTime: Transformer[A, FrameworkDateTime],
    fromDateTime: Transformer[FrameworkDateTime, A],
  ): ReactiveHtmlElement[HTMLLabelElement] =
    dateInputBase(
      signal,
      validation,
      modInput,
      inputType = "datetime-local",
      widthClass = "w-48",
      toStr = a => toDateTime.transform(a).ldt.format(dateTimeLocalFormatter),
      fromStr =
        str => fromDateTime.transform(FrameworkDateTime(java.time.LocalDateTime.parse(str, dateTimeLocalFormatter))),
    )

  def dateTimeWithLabel[A](
    label: String,
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    modInput: L.Input => L.Modifier[L.Element] = input => input,
    renderPosition: RenderPosition = RenderPosition.Below,
  )(using
    toDateTime: Transformer[A, FrameworkDateTime],
    fromDateTime: Transformer[FrameworkDateTime, A],
  ): ReactiveHtmlElement[HTMLLabelElement] =
    dateTime(signal, validation, modInput = withLabelWrapper(label, beforeLabel, altLabel, modInput, renderPosition))

  def dateTimeWithLabelLocalized[A](
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    modInput: L.Input => L.Modifier[L.Element] = input => input,
    renderPosition: RenderPosition = RenderPosition.Below,
  )(using
    l18n: LocalizationSupport
  )(using Transformer[A, FrameworkDateTime], Transformer[FrameworkDateTime, A], l18n.LocaleEnum)(using
    lto: l18n.LocalizedTextOf[A]
  ): ReactiveHtmlElement[HTMLLabelElement] =
    dateTimeWithLabel(lto.text, signal, validation, beforeLabel, altLabel, modInput, renderPosition)

  /** A select which always has an option selected. */
  def select[A](
    selected: ZoomedOwnerlessSignal[A],
    options: NonEmptyVector[(A, String)],
    beforeSelect: Seq[L.Node] = Seq.empty,
    beforeChange: () => Boolean = () => true,
    style: ComponentStyle = ComponentStyle.Standalone,
  )(using CanEqual[A, A], DefinedAt) = {
    val selectElem = selectElement(
      selected,
      options,
      beforeChange = beforeChange,
    ).amend(
      cls := (style match {
        case ComponentStyle.Standalone => "w-full"
        case ComponentStyle.TableCell  => "select-xs"
      })
    )

    style match {
      case ComponentStyle.Standalone =>
        nodeSeq(
          label(
            cls := "form-control w-full max-w-xs input input-bordered",
            div(cls := "flex items-center", beforeSelect, selectElem),
          )
        )
      case ComponentStyle.TableCell =>
        beforeSelect ++ nodeSeq(selectElem)
    }
  }

  /** A select which always has an option selected. */
  def selectElement[A: CanEqual1](
    selected: ZoomedOwnerlessSignal[A],
    options: NonEmptyVector[(A, String)],
    beforeChange: () => Boolean = () => true,
  )(using DefinedAt) = {
    L.select(
      cls := "select select-ghost pl-3 pr-0 min-w-14 max-w-xs",
      controlled(
        value <-- selected.signal.map { value =>
          val name = options.find(_._1 == value) match {
            case None =>
              log.error(s"Value $value not found in $options, this should never happen and is a bug.")
              "it's a bug :("
            case Some((_, name)) => name
          }

          name
        },
        onChange.filter(_ => beforeChange()).mapToValue.map { name =>
          options
            .find(_._2 == name)
            .getOrElse {
              log.error(s"Option $name not found in $options, this should never happen and is a bug.")
              options.head
            }
            ._1
        } --> selected.setTo,
      ),
      options.toVector.map { case (_, name) =>
        option(value := name, name)
      },
    )
  }

  def selectWithLabel[A](
    title: String,
    selected: ZoomedOwnerlessSignal[Option[A]],
    options: Vector[(A, String)],
    beforeSelect: Seq[Modifier.Base] = Seq.empty,
    beforeChange: () => Boolean = () => true,
  )(using CanEqual[A, A]) = {
    label(
      cls := "form-control w-full max-w-xs input input-bordered",
      div(
        cls := "flex items-center",
        beforeSelect,
        L.select(
          cls := "select select-ghost w-full max-w-xs pl-3 pr-0",
          controlled(
            value <-- selected.signal.map {
              case None        => title
              case Some(value) => options.find(_._1 == value).fold(title)(_._2)
            },
            onChange.filter(_ => beforeChange()).mapToValue.map { name =>
              options.find(_._2 == name).map(_._1)
            } --> selected.setTo,
          ),
          option(disabled := true, L.selected := true, value := title, title),
          options.map { case (_, name) =>
            option(value := name, name)
          },
        ),
      ),
    )
  }

  def bigDecimal[A](
    signal: ZoomedOwnerlessSignal[A],
    modifiers: Modifier[Input]*
  )(using fromA: Transformer[A, BigDecimal], toA: Transformer[BigDecimal, A]): ReactiveHtmlElement[HTMLInputElement] = {
    input(
      `type` := "number",
      modifiers,
      controlled(
        value <-- signal.signal.map(fromA.transform(_).show),
        onInput.mapToValueBigDecimal.orElseEmpty.map(toA.transform) --> signal.setTo,
      ),
    )
  }

  def integer[A](
    signal: ZoomedOwnerlessSignal[A],
    modifiers: Modifier[Input]*
  )(using fromA: Transformer[A, Int], toA: Transformer[Int, A]): ReactiveHtmlElement[HTMLInputElement] = {
    input(
      `type` := "number",
      modifiers,
      controlled(
        value <-- signal.signal.map(fromA.transform(_).show),
        onInput.mapToValueInt.orElseEmpty.map(toA.transform) --> signal.setTo,
      ),
    )
  }

  def integerWithLabel[A](
    label: String,
    signal: ZoomedOwnerlessSignal[A],
    validation: Option[LocalizedErrorMessages[A]],
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    beforeInput: Seq[Modifier[Div]] = Seq.empty,
    afterInput: Seq[Modifier[Div]] = Seq.empty,
    inputModifiers: Seq[Modifier[Input]] = Seq.empty,
    placeholder: Option[String] = None,
  )(using Transformer[A, Int], Transformer[Int, A]): Label = {
    L.label(
      when(label.nonEmpty || altLabel.nonEmpty)(
        div(
          cls := "label",
          beforeLabel,
          when(label.nonEmpty)(span(cls := "label-text", label)),
          when(altLabel.nonEmpty)(span(cls := "label-text-alt", altLabel)),
        )
      ),
      div(
        cls := "input input-bordered flex items-center gap-2",
        beforeInput,
        integer(signal, cls := "w-full", placeholder.map(L.placeholder := _), inputModifiers),
        afterInput,
      ),
      validationMessages(signal.signal, validation),
    )
  }

  @targetName("bigDecimalOption")
  def bigDecimal[A](
    signal: ZoomedOwnerlessSignal[Option[A]],
    modifiers: Modifier[ReactiveHtmlElement[HTMLInputElement]]*
  )(using fromA: Transformer[A, BigDecimal], toA: Transformer[BigDecimal, A]): ReactiveHtmlElement[HTMLInputElement] = {
    input(
      `type` := "number",
      modifiers,
      controlled(
        value <-- signal.signal.map(_.map(fromA.transform(_).show).getOrElse("")),
        onInput.mapToValueBigDecimal.map(_.map(toA.transform)) --> signal.setTo,
      ),
    )
  }

  def file[TError](
    holder: UpdatableSignal[FormFileHolder[TError]],
    inputModifiers: Seq[Modifier[Input]] = Seq.empty,
  )(using LocalizedErrorMessages[FormFileHolder[TError]]) = {
    div(
      input(
        `type` := "file",
        cls := "file-input file-input-bordered file-input-md w-full max-w-xs",
        accept <-- holder.signal.map(_.acceptAttributeValue),
        onChange.mapToFiles.map(_.headOption) --> { file => holder.update(_.withFile(file)) },
        inputModifiers,
      ),
      validationMessages(holder.signal, Some(summon)),
    )
  }

  def fileWithLabel[TError](
    label: String,
    holder: UpdatableSignal[FormFileHolder[TError]],
    altLabel: String = "",
    inputModifiers: Seq[Modifier[Input]] = Seq.empty,
  )(using LocalizedErrorMessages[FormFileHolder[TError]]) = {
    div(
      div(
        cls := "label",
        span(cls := "label-text", label),
        when(altLabel.nonEmpty)(span(cls := "label-text-alt", altLabel)),
      ),
      file(holder, inputModifiers),
    )
  }

  /** Renders a field from the form if it is [[Some]], otherwise renders an empty node.
    *
    * Example:
    * {{{
    * child <-- FormInput.optional(
    *   form.signal.bimap(_.shipper)(_.focus(_.shipper).replace(_))
    * ) { signal =>
    *   FormInput.stringWithLabel(
    *     "Shipper",
    *     signal,
    *     validation = Some(summon),
    *     inputModifiers = Vector(disabled <-- form.submitting),
    *   )
    * }
    * }}}
    */
  def optional[Field](
    fieldSignal: UpdatableSignal[Option[Field]]
  )(render: UpdatableSignal[Option[Field]] ?=> UpdatableSignal[Field] => L.Element): Signal[L.Node] = {
    fieldSignal.signal
      .splitOption(
        (_, signal) => {
          val updatableFieldSignal = UpdatableSignal(
            signal,
            () =>
              fieldSignal
                .now()
                .getOrElse(
                  throw new IllegalStateException(
                    "This branch should only be executed when the `Option` is `Some`, thus `get` should be safe! " +
                      "This is a bug."
                  )
                ),
            value => fieldSignal.setTo(Some(value)),
          )

          render(using fieldSignal)(updatableFieldSignal)
        },
        emptyNode,
      )
  }

  def checkboxWithLabel[Field](
    label: MaybeSignal[String],
    fieldSignal: UpdatableSignal[Field],
    inputModifiers: Modifier[Input] = Mod.empty,
    labelTextModifiers: Modifier[Span] = Mod.empty,
    filterEvent: Boolean => Boolean = _ => true,
  )(using toBool: Transformer[Field, Boolean], fromBool: Transformer[Boolean, Field]): Label = {
    L.label(
      cls := "label",
      input(
        `type` := "checkbox",
        cls := "checkbox",
        inputModifiers,
        controlled(
          checked <-- fieldSignal.signal.map(toBool.transform),
          onClick.mapToChecked.filter(filterEvent) --> { value => fieldSignal.setTo(fromBool.transform(value)) },
        ),
      ),
      span(cls := "label-text ml-2", labelTextModifiers, child.text <-- label.deunionizeSignal),
    )
  }

  /** Renders an optional field that has a checkbox to enable it.
    *
    * @param someWhenChecked
    *   whether the field should be `Some` when the checkbox is checked. If this is false, the field will be `None` when
    *   the checkbox is checked.
    */
  def optionalWithCheckbox[Field](
    fieldSignal: UpdatableSignal[Option[Field]],
    renderPosition: RenderPosition = RenderPosition.Below,
    someWhenChecked: Boolean = true,
  )(render: UpdatableSignal[Option[Field]] ?=> UpdatableSignal[Field] => L.Element)(using
    l18n: LocalizationSupport,
    lto: l18n.LocalizedTextOf[Field],
    locale: Signal[l18n.LocaleEnum],
    empty: Empty[Field],
  ): L.Element = {
    val isEnabledSignal = fieldSignal.signal.map(opt => if (someWhenChecked) opt.isDefined else opt.isEmpty)

    div(
      cls := "form-control",
      // STYLE: make the label take as little space as possible
      when(renderPosition.isSideways)(cls := "grid grid-cols-2 gap-4 justify-start content-start"),
      label(
        cls := "label cursor-pointer justify-start content-start",
        when(renderPosition.isSideways)(cls := "shrink"),
        input(
          `type` := "checkbox",
          cls := "checkbox mr-2",
          cls := (renderPosition match {
            case RenderPosition.Below    => "checkbox-sm"
            case RenderPosition.Sideways => "checkbox-lg"
          }),
          controlled(
            checked <-- isEnabledSignal,
            onClick.mapToChecked --> { checked =>
              val enabled = if (someWhenChecked) checked else !checked
              fieldSignal.setTo(if (enabled) Some(empty.empty) else None)
            },
          ),
        ),
        span(cls := "label-text", lto.textRx),
      ),
      child <-- optional(fieldSignal)(render(using fieldSignal)),
    )
  }

  /** As [[optional]] but returns the field name as well. */
  def optionalWithFieldName[Field](
    fieldSignal: UpdatableSignal[Option[Field]]
  )(
    render: UpdatableSignal[Option[Field]] ?=> UpdatableSignal[Field] => L.Element
  )(using
    l18n: LocalizationSupport
  )(using lto: l18n.LocalizedTextOf[Field], locale: l18n.LocaleEnum): (Signal[L.Node], String) = {
    val fieldName = lto.text
    val signal = optional(fieldSignal)(render)

    (signal, fieldName)
  }

  def oneOf[Field, Kind: CanEqual1](
    fieldSignal: UpdatableSignal[Field],
    kindLens: MkFocus[Field] => Lens[Field, Kind],
    kindOptions: NonEmptyVector[(Kind, String)],
  ) = {
    val kindRx = fieldSignal.bimapGenLens(kindLens)
    FormInput.select(kindRx, kindOptions)
  }

  /** A field description for [[extraFieldsSelector]].
    *
    * @param name
    *   the name of the field shown in the selector
    * @param isShown
    *   whether the field is currently shown to the user
    * @param hide
    *   hides the field
    * @param show
    *   shows the field
    */
  case class ExtraField[Form](name: String, isShown: Form => Boolean, hide: Form => Form, show: Form => Form) {
    val lowercaseName: String = name.toLowerCase()

    def toggle(form: Form): Form = if (isShown(form)) hide(form) else show(form)
  }
  object ExtraField {

    /** Creates an [[ExtraField]] for a field wrapped in [[Option]]. */
    def optional[Form, A: Empty](
      name: String,
      lens: Lens[Form, Option[A]],
    ): ExtraField[Form] =
      apply(
        name,
        isShown = form => lens.get(form).isDefined,
        hide = form => lens.replace(None)(form),
        show = form => lens.replace(empty[A].some)(form),
      )

    /** Creates an [[ExtraField]] for a field wrapped in [[Option]], gets the name from [[LocalizedTextOf]]. */
    def optional[Form, A: Empty](
      lens: Lens[Form, Option[A]]
    )(using
      l18n: LocalizationSupport
    )(using lto: l18n.LocalizedTextOf[A], locale: l18n.LocaleEnum): ExtraField[Form] =
      optional(lto.text, lens)

    /** Creates an [[ExtraField]] for a field wrapped in [[Option]], gets the name from [[LocalizedTextOf]]. */
    def optional[Form, A: Empty](
      makeLens: MkFocus[Form] => Lens[Form, Option[A]]
    )(using
      l18n: LocalizationSupport
    )(using lto: l18n.LocalizedTextOf[A], locale: l18n.LocaleEnum): ExtraField[Form] =
      optional(lto.text, makeLens(GenLens[Form]))
  }

  /** Content for [[extraFieldsSelector]]. */
  trait ExtraFieldsSelectorContent {
    def addExtraFieldsText: String

    def addExtraFieldsText(currentFieldCount: Int): String

    def removeIcon: L.Node
    def addIcon: L.Node
    def searchIcon: L.Node
    def searchText: String
  }

  /** Draws a selector for selecting extra fields in the form.
    *
    * @param fromTop
    *   whether the dropdown should open from the top
    * @param enableSorting
    *   whether the fields should be sorted alphabetically
    */
  def extraFieldsSelector[Form](
    formSignal: UpdatableSignal[Form],
    fromTop: Boolean = true,
    enableSorting: Boolean = true,
  )(
    fields: NonEmptyVector[ExtraField[Form]]
  )(using content: ExtraFieldsSelectorContent) = {
    val searchBar = Var("")
    val focusSearchBus = EventBus[Unit]()
    val processedSearchTerm = searchBar.signal.map(_.trim.toLowerCase())
    val selectedFieldCount = formSignal.signal.map(form => fields.iterator.count(_.isShown(form)))

    div(
      cls := "dropdown",
      when(fromTop)(cls := "dropdown-top"),
      div(
        tabIndex := 0,
        role := "button",
        cls := "btn mb-4",
        onClick.mapToUnit --> focusSearchBus.writer,
        child.text <-- selectedFieldCount.map {
          case 0 => content.addExtraFieldsText
          case n => content.addExtraFieldsText(n)
        },
      ),
      div(
        cls := "dropdown-content shadow menu p-2 z-[1] bg-base-200 rounded-box w-96 gap-2",
        ul(
          cls := "overflow-y-auto max-h-64",
          fields.toVector.pipe(fields => if (enableSorting) fields.sortBy(_.name) else fields).map { field =>
            val fieldEnabled = formSignal.signal.map(field.isShown)
            val shownBySearch = processedSearchTerm.map {
              case ""     => true
              case needle => field.lowercaseName.contains(needle)
            }

            child <-- shownBySearch.splitBoolean(
              whenTrue = _ =>
                li(
                  button(
                    `type` := "button",
                    cls := "btn btn-sm justify-start",
                    cls <-- fieldEnabled.map(if (_) Vector("btn-active") else Vector.empty),
                    child <-- fieldEnabled.map(if (_) content.removeIcon else content.addIcon),
                    field.name,
                    onClick --> { _ => formSignal.update(field.toggle) },
                  )
                ),
              whenFalse = _ => emptyNode,
            )
          },
        ),
        when(fields.size > 7) {
          stringWithLabel(
            content.searchText,
            searchBar,
            validation = None,
            beforeInput = Vector(content.searchIcon),
            inputModifiers = Vector(focus <-- focusSearchBus.events.mapToStrict(true)),
          ).amend(cls := "mt-2")
        },
      ),
    )
  }

  /** Content for [[removeOptionalFieldButton]]. */
  trait RemoveOptionalFieldButtonContent {
    def beforeLabel: Option[L.Node]

    def removeFieldText: Signal[String]

    /** "Are you sure you want to remove this field?" text with the localized name of the field. */
    def removalConfirmationText(fieldName: LocalizationSupport.AppliedLocalizedText): Signal[String]
  }

  /** Renders a button that removes an optional field.
    *
    * You most likely want to create a single [[RemoveOptionalFieldButtonContent]] instance for all your buttons in your
    * application.
    *
    * Example:
    * {{{
    * form.signal.bimapGenLens(_(_.originOfGoods)).pipe { optSignal =>
    *   FormInput.optionalWithFieldName(optSignal)(signal =>
    *     FormInput.stringWithLabelLocalized(
    *       signal,
    *       validation = PerformValidations.summon,
    *       inputModifiers = Vector(disabled <-- form.submitting),
    *       altLabel = Seq(FormInput.removeOptionalFieldButton(optSignal)),
    *     )
    *   )
    * }
    * }}}
    */
  def removeOptionalFieldButton[A: Empty: CanEqual1](
    signal: UpdatableSignal[Option[A]]
  )(using
    l18n: LocalizationSupport
  )(using l18n.LocaleEnum)(using lto: l18n.LocalizedTextOf[A], content: RemoveOptionalFieldButtonContent) = {
    div(
      cls := "btn btn-sm btn-secondary btn-outline",
      content.beforeLabel,
      child.text <-- content.removeFieldText,
      onClick(_.sample(content.removalConfirmationText(lto.applied))) --> { removalConfirmationText =>
        val current = signal.now()
        val needsConfirmation = current.exists(_.isNonEmpty)

        if (!needsConfirmation || window.confirm(removalConfirmationText)) {
          signal.setTo(None)
        }
      },
    )
  }

  /** Renders a toggle between two values.
    *
    * The false value is on the left, the true value is on the right.
    */
  def toggleBetween[Field: CanEqual1](
    fieldSignal: UpdatableSignal[Field],
    whenFalse: Seq[Modifier[Span]],
    whenFalseValue: Field,
    whenTrue: Seq[Modifier[Span]],
    whenTrueValue: Field,
    divClasses: Seq[String] = Seq("flex-row"),
    labelClasses: Seq[String] = Seq("flex", "gap-2"),
    inputClasses: Seq[String] = Seq("bg-neutral", "hover:bg-primary"),
    labelModifiers: Seq[Modifier[Label]] = Seq.empty,
  ) = {
    div(
      cls := "form-control",
      cls := divClasses,
      label(
        cls := "label cursor-pointer",
        cls := labelClasses,
        span(cls := "label-text", whenFalse),
        input(
          `type` := "checkbox",
          cls := "toggle",
          cls := inputClasses,
          controlled(
            checked <-- fieldSignal.signal.map(_ == whenTrueValue),
            onClick.mapToChecked --> { checked =>
              fieldSignal.setTo(if (checked) whenTrueValue else whenFalseValue)
            },
          ),
        ),
        span(cls := "label-text", whenTrue),
        labelModifiers,
      ),
    )
  }

  /** @param label
    *   The label for the field.
    * @param backing
    *   The backing variable for the field.
    * @param fetchRequest
    *   The request to fetch the autocomplete items.
    * @param itemToString
    *   The function that converts an item to a string to show in the input field.
    * @param composeRequest
    *   The function that composes the request from the input string.
    * @param itemToKey
    *   The function that converts an item to a key to group items by.
    * @param buildItem
    *   The function that builds the item to show in the dropdown.
    * @param validation
    *   The validation for the field. It will be [[String]] when no value is selected and [[None]] when a value is
    *   selected. Use [[AutocompleteValidateValueRequiredWith]] to create this validation.
    * @param debounceDurationMs
    *   The debounce duration in milliseconds.
    * @param sendEmptyNeedle
    *   Whether to send an empty needle to the server.
    */
  def stringWithAutocomplete[RequestData, ResponseItem, SplitKey](
    label: String,
    backing: UpdatableSignal[AutocompleteData[ResponseItem]],
    fetchRequest: FetchRequest.Basic[RequestData, Seq[ResponseItem]],
    itemToString: ResponseItem => String,
    composeRequest: EventStream[String] => EventStream[RequestData],
    itemToKey: ResponseItem => SplitKey,
    buildItem: (SplitKey, ResponseItem, Signal[ResponseItem]) => Seq[Modifier[LI]],
    validation: Option[LocalizedErrorMessages[Option[String]]],
    debounceDurationMs: Int = 300,
    altLabel: Seq[Modifier[Span]] = Seq.empty,
    beforeLabel: Seq[Modifier[Div]] = Seq.empty,
    beforeInput: Seq[Modifier[Div]] = Seq.empty,
    afterInput: Seq[Modifier[Div]] = Seq.empty,
    inputModifiers: Seq[Modifier[Input]] = Seq.empty,
    dropdownDivModifiers: Seq[Modifier[Div]] = Seq.empty,
    dropdownContentModifiers: Seq[Modifier[ReactiveHtmlElement[HTMLUListElement]]] = Seq.empty,
    sendEmptyNeedle: Boolean = false,
  ) = {
    val searchTermStr = backing.bimap {
      case AutocompleteData.RawInput(str)      => str
      case AutocompleteData.SelectedItem(item) => itemToString(item)
    }((_, str) => AutocompleteData.RawInput(str))

    val doRequestStream = backing.signal.changes.distinct
      .debounce(debounceDurationMs)
      .collectOpt {
        case AutocompleteData.RawInput(input) if sendEmptyNeedle && input.isBlank => Some(input)
        case AutocompleteData.RawInput(input)                                     => Some(input)
        case AutocompleteData.SelectedItem(_)                                     => None
      }
      .pipe(composeRequest)

    div(
      div(
        cls := "dropdown dropdown-bottom dropdown-open",
        dropdownDivModifiers,
        div(
          tabIndex := 0,
          FormInput.stringWithLabel(
            label,
            searchTermStr,
            validation = validation.map(validation =>
              LocalizedErrorMessages.of { _ =>
                backing.signal.flatMapSwitch {
                  case AutocompleteData.RawInput(str)   => validation.errorMessages(Some(str))
                  case AutocompleteData.SelectedItem(_) => validation.errorMessages(None)
                }
              }
            ),
            altLabel = altLabel,
            beforeLabel = beforeLabel,
            beforeInput = beforeInput,
            inputModifiers = inputModifiers,
            afterInput = afterInput ++ Seq(
              child.maybe <-- fetchRequest.basicStartedSignal
                .map(_.exists(_.isLoading))
                .splitBooleanAsOption(_ => Spinner)
            ),
          ),
        ),
        child.maybe <-- fetchRequest.basicSignal
          .map(_.toLoadedOption.map(_.fetchedData).filter(_.nonEmpty))
          .splitOption((_, items) =>
            ul(
              tabIndex := 0,
              cls := "dropdown-content menu bg-base-100 rounded-box z-[1] w-full p-2 shadow",
              dropdownContentModifiers,
              children <-- items.split(itemToKey)((key, initialItem, itemSignal) =>
                li(
                  buildItem(key, initialItem, itemSignal),
                  onClick(_.sample(itemSignal)) --> { item =>
                    backing.setTo(AutocompleteData.SelectedItem(item))
                    fetchRequest.clear()
                  },
                )
              ),
            )
          ),
        doRequestStream --> { req =>
          val _ = fetchRequest.basicStartWith(req)
        },
      )
    )
  }

  def rangeWithSteps[A](
    signal: ZoomedOwnerlessSignal[A],
    range: Range.Inclusive,
    step: Int = 1,
  )(using toInt: Transformer[A, Int], fromInt: PartialTransformer[Int, A]) = {
    input(
      `type` := "range",
      cls := "range",
      minAttr := range.start.show,
      maxAttr := range.end.show,
      controlled(
        value <-- signal.signal.map(toInt.transform(_).show),
        onInput.mapToValue.map(_.toInt).map(fromInt.transform(_).asOption).collect { case Some(v) =>
          v
        } --> signal.setTo,
      ),
      stepAttr := step.show,
    )
  }

  def rangeWithStepsIndicator[A](
    signal: ZoomedOwnerlessSignal[A],
    range: Range.Inclusive,
    inputModifiers: Seq[Modifier[Input]] = Seq.empty,
    step: Int = 1,
  )(using toInt: Transformer[A, Int], fromInt: PartialTransformer[Int, A]) = {
    val fullRange = range.end - range.start
    val noOfIndicators = fullRange / step

    div(
      rangeWithSteps(signal, range, step).amend(inputModifiers),
      div(cls := "flex w-full justify-between px-2 text-xs", (1 to noOfIndicators).map(_ => span("|"))),
    )
  }
}
