package sightreading.frontend.ui

import scala.concurrent.ExecutionContext.Implicits.global
import scala.scalajs.js
import scala.util.{Failure, Success}

import com.raquo.laminar.api.L.*
import org.scalajs.dom

import sightreading.frontend.library.Library
import sightreading.shared.{DefaultCover, LibraryItem, LibraryScan}

/** The songs folder as a gallery: each `Name.mid` is a card titled Name, with `Name.jpg` (or png, webp) as its cover. */
object GalleryApp {

  private enum View {
    case Loading
    case Unsupported
    case NeedFolder
    case NeedAccess(handle: Library.Handle)
    case Ready(items: Vector[LibraryItem])
    case Failed(message: String)
  }

  def apply(): HtmlElement = {
    val view = Var[View](if (Library.isSupported) View.Loading else View.Unsupported)
    // Cover file name -> object URL, filled in as the images are read.
    val covers = Var(Map.empty[String, String])
    var handle = Option.empty[Library.Handle]

    def show(h: Library.Handle): Unit = {
      handle = Some(h)
      view.set(View.Loading)
      Library.listFiles(h).onComplete {
        case Success(names) =>
          val items = LibraryScan.scan(names)
          view.set(View.Ready(items))
          items.flatMap(_.cover).foreach { name =>
            Library.coverUrl(h, name).foreach(_.foreach(url => covers.update(_ + (name -> url))))
          }
        case Failure(_) => view.set(View.Failed("Couldn't read the folder"))
      }
    }

    def chooseFolder(): Unit =
      Library.pick().onComplete {
        case Success(h) =>
          Library.saveHandle(h).onComplete(_ => show(h))
        case Failure(_) => () // the dialog was closed
      }

    def start(): Unit =
      if (Library.isSupported) {
        Library.loadHandle().onComplete {
          case Success(Some(h)) =>
            Library.hasAccess(h).onComplete {
              case Success(true) => show(h)
              case _             => view.set(View.NeedAccess(h))
            }
          case Success(None) => view.set(View.NeedFolder)
          case Failure(_)    => view.set(View.Failed("Couldn't open the browser storage"))
        }
      }

    div(
      cls := "gallery",
      onMountCallback(_ => start()),
      h1(cls := "sr-only", "Songs"),
      child <-- view.signal.map {
        case View.Loading     => p("Loading...")
        case View.Unsupported => p("This page needs Chrome or Edge to read a folder from your computer.")
        case View.NeedFolder =>
          div(
            p("Choose the folder with your MIDI or MusicXML files (.mid, .musicxml, .mxl). Each song can have a cover next to it, called song.jpg (or png, webp)."),
            button(tpe := "button", "Choose folder", onClick --> { _ => chooseFolder() })
          )
        case View.NeedAccess(h) =>
          div(
            p("The browser needs your permission to read the songs folder again."),
            button(
              tpe := "button",
              "Allow access",
              onClick --> { _ =>
                Library.requestAccess(h).onComplete {
                  case Success(true) => show(h)
                  case _             => view.set(View.Failed("Access to the folder was not granted"))
                }
              }
            ),
            button(tpe := "button", marginLeft := "12px", "Choose another folder", onClick --> { _ => chooseFolder() })
          )
        case View.Failed(m) =>
          div(
            p(role := "alert", color := "#d93025", m),
            button(tpe := "button", "Choose folder", onClick --> { _ => chooseFolder() })
          )
        case View.Ready(items) =>
          div(
            p(
              if (items.isEmpty) "No song files in this folder. " else "",
              button(tpe := "button", "Change folder", onClick --> { _ => chooseFolder() })
            ),
            div(cls := "cards", items.map(card(_, covers.signal)))
          )
      }
    )
  }

  private def card(item: LibraryItem, covers: Signal[Map[String, String]]): HtmlElement = {
    // A cover that is missing, unreadable or not a valid image gives way to the default one.
    val broken = Var(false)
    val defaultCover = DefaultCover.dataUri(item.title)
    a(
      cls := "card",
      href := s"practice.html?song=${js.URIUtils.encodeURIComponent(item.midi)}",
      div(
        cls := "cover",
        child <-- covers.map(m => item.cover.flatMap(m.get)).combineWith(broken.signal).map {
          case (Some(url), false) => img(src := url, alt := "", onError --> { _ => broken.set(true) })
          case _                  => img(src := defaultCover, alt := "")
        }
      ),
      div(cls := "title", item.title)
    )
  }
}
