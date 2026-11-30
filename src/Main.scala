// Консольный интерфейс приложения. Весь пользовательский ввод/вывод — в IO.
// Журнал Log не меняется: его операции остаются исходными.

import java.nio.file.{Files, InvalidPathException, Path, Paths}
import java.time.format.DateTimeFormatter
import scala.util.control.NonFatal

object Main {
  // # IO: Точка входа запускает сформированную программу; сам program возвращает описание эффекта.
  def main(args: Array[String]): Unit = program(args).run()

  // # IO: Путь и загрузка конфигурации предшествуют запуску интерактивного меню.
  def program(args: Array[String]): IO[Unit] =
    val pathIO = IO.delay {
      Safe(Paths.get(args.headOption.getOrElse("anonymizer.json")).toAbsolutePath) {
        case _: InvalidPathException => InvalidPath
      }
    }
    val loaded: IO[Either[AppError, (Path, AppConfig)]] = pathIO.flatMap {
      case Left(error) => IO.pure(Left(error))
      case Right(path) =>
        // # IO: Изменяем рабочую папку до чтения словарей; затем связываем загрузку через flatMap.
        IO.delay {
          Workspace.baseDir = Option(path.getParent).getOrElse(path)
        }.flatMap(_ => ConfigStore.loadValidated(path).map(_.map(config => (path, config))))
    }
    loaded.flatMap {
      case Left(error) =>
        IO.println("Ошибка конфигурации:\n" + Messages.errorMessage(error)).map(_ => sys.exit(1))
      case Right((path, config)) =>
        for {
          _ <- IO.delay(Log.init(config.logFile))
            .flatMap {
              case Left(e) => IO.println("Предупреждение: " + Messages.errorMessage(e))
              case Right(_) => IO.unit
            }
          _ <- IO.delay(Log.info("Запуск приложения"))
          _ <- IO.delay(Log.info("Конфигурация загружена и проверена"))
          _ <- new App(path).run(config)
          _ <- IO.delay(Log.info("Завершение работы приложения"))
        } yield ()
    }
}

object Terminal {
  // None обозначает закрытый ввод.
  // # IO: Option необходим: StdIn возвращает null при конце ввода; None отличает его от пустой строки.
  def readLine(prompt: String): IO[Option[String]] =
    IO.delay(Option(scala.io.StdIn.readLine(prompt)))

  // # IO: map обрабатывает полученную строку после чтения, не добавляя отдельный эффект.
  def ask(prompt: String): IO[String] =
    readLine(prompt).map(_.map(_.trim).getOrElse(""))

  // # IO: Сохраняем Option там, где пользователь может не указать значение.
  def askOptional(prompt: String): IO[Option[String]] =
    readLine(prompt).map(_.map(_.trim).filter(_.nonEmpty))

  // # IO: Разбиваем уже прочитанную строку на список без нового ввода.
  def askList(prompt: String): IO[List[String]] =
    ask(prompt).map(_.split("\\s+").toList.filter(_.nonEmpty))

  // # IO: tailRecM повторяет вопрос при неверном ответе, не увеличивая глубину стека.
  def confirm(question: String): IO[Boolean] =
    IO.tailRecM[Unit, Boolean](()) { _ =>
      readLine(question + " (y/n): ").flatMap {
        case None => IO.println("Ввод закрыт, действие отменено.").map(_ => Right(false))
        case Some(line) => line.trim.toLowerCase match {
          case "y" | "yes" | "д" | "да" => IO.pure(Right(true))
          case "n" | "no" | "н" | "нет" => IO.pure(Right(false))
          case _ => IO.println("Введите y или n.").map(_ => Left(()))
        }
      }
    }
}

case class AppState(
    config: AppConfig,
    selection: Selection,
    lastReport: Option[Report],
    previewed: Option[String],
    running: Boolean)

class App(configPath: Path) {
  // # IO: for-comprehension сначала печатает приветствие, затем запускает цикл.
  def run(config: AppConfig): IO[Unit] =
    for {
      _ <- IO.println("Менеджер политик анонимизации. Команда help — список команд.")
      _ <- loop(AppState(config, Selection(Nil, recursive = false), None, None, running = true))
    } yield ()

  // # IO: Left означает следующий шаг меню, Right — завершение приложения.
  private def loop(state: AppState): IO[AppState] =
    IO.tailRecM[AppState, AppState](state) { current =>
      if (!current.running) IO.pure(Right(current))
      else Terminal.readLine("> ").flatMap {
        case None => IO.pure(Right(current.copy(running = false)))
        case Some(line) => step(current, line).map(Left(_))
      }
    }

  private def step(state: AppState, line: String): IO[AppState] =
    if (line.trim.equalsIgnoreCase("помолиться богу"))
      pray().map(_ => state)
    else parseAndHandle(state, line)

  // # IO: Чтение изображения и создание окна выполняются только при запуске IO.
  private def pray(): IO[Unit] = {
    val result: IO[Either[String, Unit]] = IO.delay {
      try {
        val path = Paths.get("G:/Desktop/FP/Lab/untitled/1.jpg")
        val image = javax.imageio.ImageIO.read(path.toFile)
        if (image == null)
          Left("Формат изображения не поддерживается: " + path)
        else {
          // Swing создаёт окно в потоке событий; закрытие окна не завершает приложение.
          javax.swing.SwingUtilities.invokeAndWait(() => {
            val frame = new javax.swing.JFrame("Помолиться богу")
            frame.setDefaultCloseOperation(javax.swing.WindowConstants.DISPOSE_ON_CLOSE)
            val label = new javax.swing.JLabel(new javax.swing.ImageIcon(image))
            frame.setContentPane(new javax.swing.JScrollPane(label))
            frame.pack()
            val screen = java.awt.Toolkit.getDefaultToolkit.getScreenSize
            frame.setSize(math.min(frame.getWidth, math.max(200, screen.width - 80)),
              math.min(frame.getHeight, math.max(150, screen.height - 100)))
            frame.setLocationRelativeTo(null)
            frame.setVisible(true)
          })
          Right(())
        }
      } catch {
        case NonFatal(e) => Left("Не удалось открыть изображение: " + e.getMessage)
      }
    }
    result.flatMap {
      case Right(_) => IO.unit
      case Left(message) => IO.println(message)
    }
  }

  // # IO: Разбираем команду чистой функцией; try/catch оборачивает фактическое исполнение IO.
  private def parseAndHandle(state: AppState, line: String): IO[AppState] =
    Commands.parseLine(line) match {
      case None => IO.pure(state)
      case Some(Left(error)) => showError(error).map(_ => state)
      case Some(Right(command)) => IO.delay {
        try handle(state, command).run()
        catch {
          case NonFatal(e) =>
            IO.println("Внутренняя ошибка приложения.").run()
            Log.error("Внутренняя ошибка: " + e.getClass.getSimpleName)
            state
        }
      }
    }

  // # IO: Каждая команда возвращает IO нового состояния; команды без изменений возвращают прежнее состояние.
  private def handle(state: AppState, command: Command): IO[AppState] = command match {
    case ShowHelp => Commands.registry.print().map(_ => state)
    case ListPolicies => listPolicies(state.config).map(_ => state)
    case ShowPolicy(name) => showPolicy(state.config, name).map(_ => state)
    case CreatePolicy => createPolicy(state)
    case EditPolicy(name) => editPolicy(state, name)
    case DeletePolicy(name) => deletePolicy(state, name)
    case ComposePolicy(name, includes) => composePolicy(state, name, includes)
    case ValidatePolicy(name) => validatePolicy(state.config, name).map(_ => state)
    case SelectPaths(paths, recursive) =>
      IO.println(s"Выбрано путей: ${paths.size}").map { _ =>
        Log.info(s"Выбрано путей: ${paths.size}")
        state.copy(selection = Selection(paths, recursive))
      }
    case Preview(request) => preview(state, request)
    case Anonymize(request) => anonymize(state, request)
    case ShowReport =>
      IO.println(state.lastReport.fold("Отчёта пока нет: сначала выполните anonymize.")(Messages.report)).map(_ => state)
    case ReloadConfig => reload(state)
    case Exit => IO.pure(state.copy(running = false))
  }

  // # IO: Вывод откладывается; существующий вызов Log.warn сохраняет своё место после сообщения.
  private def showError(error: AppError): IO[Unit] = {
    val text = Messages.errorMessage(error)
    IO.println("Ошибка: " + text).map { _ =>
      error match {
        case _: InputError => ()
        case _ => Log.warn(text)
      }
    }
  }

  // # IO: IO.foreach выполняет вывод всех ошибок по порядку.
  private def showProblems(problems: List[AppError]): IO[Unit] =
    IO.foreach(problems)(p => IO.println("  - " + Messages.errorMessage(p)))

  // # IO: flatMap выбирает дальнейший вывод по результату разрешения политики.
  private def reportOverrides(cfg: AppConfig, name: String): IO[Unit] =
    IO.delay(PolicyResolver.resolve(name, cfg.policies)).flatMap {
      case Left(_) => IO.unit
      case Right(resolved) =>
        IO.foreach(resolved.overrides) { o =>
          val text = Messages.overrideText(o)
          IO.println("Переопределение: " + text).map(_ => Log.info("Переопределение: " + text))
        }
    }

  // # IO: Описываем последовательность печати списка и пояснения к нему.
  private def listPolicies(cfg: AppConfig): IO[Unit] =
    for {
      _ <- IO.foreach(cfg.policies) { case (name, p) =>
        val inc = if (p.includes.nonEmpty) s" (включает: ${p.includes.mkString(", ")})" else ""
        val star = if (name == cfg.defaultPolicy) " *" else ""
        IO.println(s"  $name$star${p.description.fold("")(d => " — " + d)}$inc")
      }
      _ <- IO.println("(* — политика по умолчанию)")
    } yield ()

  // # IO: Условный вывод тоже возвращает IO; IO.unit означает отсутствие действия.
  private def showPolicy(cfg: AppConfig, name: String): IO[Unit] =
    PolicyOps.find(cfg, name) match {
      case Left(e) => showError(e)
      case Right(p) =>
        for {
          _ <- IO.println(s"Политика: $name")
          _ <- p.description.fold(IO.unit)(d => IO.println("Описание: " + d))
          _ <- if (p.includes.nonEmpty) IO.println("Включает: " + p.includes.mkString(", ")) else IO.unit
          _ <- IO.println("Собственные правила:")
          _ <- IO.foreach(p.rules)(r => IO.println("  " + Messages.describeRule(r)))
          _ <- PolicyResolver.resolve(name, cfg.policies) match {
            case Left(e) => showError(e)
            case Right(resolved) => for {
              _ <- IO.println("Итоговый набор правил: " + resolved.rules.map(_.id).mkString(", "))
              _ <- IO.foreach(resolved.overrides)(o => IO.println("  ! " + Messages.overrideText(o)))
            } yield ()
          }
        } yield ()
    }

  // # IO: Проверка может читать словари, поэтому её результат получаем через flatMap.
  private def validatePolicy(cfg: AppConfig, name: String): IO[Unit] =
    PolicyOps.find(cfg, name) match {
      case Left(e) => showError(e)
      case Right(_) =>
        Validator.validatePolicy(name, cfg).flatMap {
          case Nil =>
            for {
              _ <- IO.println(s"Политика '$name' корректна.")
              _ <- IO.delay(Log.info(s"Проверка политики '$name': ошибок нет"))
              _ <- reportOverrides(cfg, name)
            } yield ()
          case problems =>
            showProblems(problems).map(_ => Log.warn(s"Проверка политики '$name': ошибок ${problems.size}"))
        }
    }

  // # IO: Сначала проверка, затем сохранение; при Left сохраняется прежнее состояние.
  private def commit(state: AppState, name: String, policy: Policy, action: String): IO[AppState] =
    PolicyOps.put(state.config, name, policy).flatMap {
      case Left(PolicyRejected(_, problems)) =>
        for {
          _ <- IO.println("Политика не сохранена, найдены ошибки:")
          _ <- showProblems(problems)
          _ <- IO.delay(Log.warn(s"Политика '$name' не прошла проверку, ошибок: ${problems.size}"))
        } yield state
      case Left(error) => showError(error).map(_ => state)
      case Right(updated) => ConfigStore.save(configPath, updated).flatMap {
        case Left(error) => showError(error).map(_ => state)
        case Right(_) =>
          for {
            _ <- IO.println(s"Политика '$name' сохранена.")
            _ <- IO.delay(Log.info(s"$action политики '$name'"))
            _ <- reportOverrides(updated, name)
          } yield state.copy(config = updated, previewed = None)
      }
    }

  private def matcherPrompt(kind: MatcherKind): String = kind match {
    case MatcherKind.Dictionary => "Путь к файлу словаря: "
    case MatcherKind.Builtin => s"Тип (${BuiltinType.keys}): "
    case MatcherKind.Exact | MatcherKind.Regex => "Значение или выражение: "
  }

  // # IO: None означает неуказанное число, Left — неверный формат; это разные случаи.
  private def askCount(where: String): IO[Either[AppError, Option[Int]]] =
    Terminal.askOptional(s"Сколько символов оставить в $where: ").map { answer =>
      answer match {
        case None => Right(None)
        case Some(text) => text.toIntOption.toRight(InvalidCountInput).map(Some(_))
      }
    }

  // # IO: Задаём только вопросы, соответствующие выбранному типу замены.
  private def askDetails(kind: ReplacementKind): IO[Either[AppError, ReplacementDetails]] = kind match {
    case ReplacementKind.Constant =>
      Terminal.askOptional("Строка замены: ").map(v => Right(ReplacementDetails(value = v)))
    case ReplacementKind.Pseudonym =>
      Terminal.askOptional("Шаблон, например user{number}@example.com: ")
        .map(v => Right(ReplacementDetails(template = v)))
    case ReplacementKind.Values =>
      Terminal.ask("Значения через ';': ").map { v =>
        Right(ReplacementDetails(values = v.split(";").map(_.trim).filter(_.nonEmpty).toList))
      }
    case ReplacementKind.Mask =>
      // # IO: Второй вопрос задаём только при успехе первого, как в исходной цепочке Either.
      askCount("начале").flatMap {
        case Left(error) => IO.pure(Left(error))
        case Right(start) => askCount("конце").map(_.map(end =>
          ReplacementDetails(keepStart = start, keepEnd = end)))
      }
    case ReplacementKind.Remove => IO.pure(Right(ReplacementDetails()))
  }

  // # IO: IO управляет порядком вопросов, Either прерывает диалог при ошибке разбора.
  private def askDraft(): IO[Either[AppError, RuleDraft]] =
    for {
      description <- Terminal.askOptional("Описание: ")
      kindText <- Terminal.ask(s"Способ поиска (${MatcherKind.keys}): ")
      result <- MatcherKind.parse(kindText) match {
        case Left(error) => IO.pure(Left(error))
        case Right(matcherKind) =>
          for {
            matcherValue <- Terminal.ask(matcherPrompt(matcherKind))
            replacementText <- Terminal.ask(s"Способ замены (${ReplacementKind.keys}): ")
            built <- ReplacementKind.parse(replacementText) match {
              case Left(error) => IO.pure(Left(error))
              case Right(replacementKind) =>
                askDetails(replacementKind).flatMap {
                  case Left(error) => IO.pure(Left(error))
                  case Right(details) =>
                    Terminal.ask("Приоритет (число): ").map { priorityText =>
                      Right(RuleDraft(description, matcherKind, matcherValue,
                        replacementKind, details, priorityText.toIntOption))
                    }
                }
            }
          } yield built
      }
    } yield result

  // # IO: После диалога связываем проверку правила через flatMap: словарь может читаться с диска.
  // При ошибке диалога возвращаем Left без запуска проверки.
  private def askRule(cfg: AppConfig, extra: List[RuleDef]): IO[Either[AppError, RuleDef]] =
    askDraft().flatMap {
      case Left(error) => IO.pure(Left(error))
      case Right(draft) => RuleBuilder.build(draft, PolicyOps.takenIds(cfg, extra))
    }

  // # IO: Следующий вопрос создаётся только после выполнения предыдущего эффекта.
  private def collectRules(cfg: AppConfig, rules: List[RuleDef]): IO[List[RuleDef]] =
    Terminal.confirm("Добавить правило?").flatMap {
      case false => IO.pure(rules)
      case true => askRule(cfg, rules).flatMap {
        case Right(rule) =>
          IO.println(s"Правило создано, идентификатор: ${rule.id}")
            .flatMap(_ => collectRules(cfg, rules :+ rule))
        case Left(error) => showError(error).flatMap(_ => collectRules(cfg, rules))
      }
    }

  // # IO: Чтение имени предшествует проверке и сохранению новой политики.
  private def createPolicy(state: AppState): IO[AppState] =
    Terminal.ask("Имя новой политики: ").flatMap { raw =>
      PolicyOps.validateName(raw).flatMap(n => PolicyOps.ensureNew(state.config, n)) match {
        case Left(error) => showError(error).map(_ => state)
        case Right(name) =>
          for {
            description <- Terminal.askOptional("Описание: ")
            rules <- collectRules(state.config, Nil)
            result <- commit(state, name, Policy(description, Nil, rules), "Создание")
          } yield result
      }
    }

  // # IO: Option сохраняет отсутствие выбора, не подменяя его фиктивным правилом.
  private def pickRule(policy: Policy): IO[Option[RuleDef]] =
    if (policy.rules.isEmpty) IO.println("В политике нет правил.").map(_ => None)
    else for {
      _ <- IO.foreach(policy.rules.zipWithIndex) { case (r, i) =>
        IO.println(s"  ${i + 1}. ${Messages.describeRule(r)}")
      }
      chosen <- Terminal.ask("Номер правила: ").map(_.toIntOption.flatMap(n => policy.rules.lift(n - 1)))
      _ <- if (chosen.isEmpty) IO.println("Неверный номер.") else IO.unit
    } yield chosen

  // # IO: Печатаем меню и читаем команду последовательно через flatMap.
  private def editLoop(cfg: AppConfig, policy: Policy): IO[Policy] =
    Commands.editMenu.print().flatMap(_ => Terminal.readLine("> ")).flatMap {
      case None => IO.pure(policy)
      case Some(line) => Commands.editMenu.parse(Commands.tokenize(line)) match {
        case Left(error) => showError(error).flatMap(_ => editLoop(cfg, policy))
        case Right(FinishEditing) => IO.pure(policy)
        case Right(AddRule) => askRule(cfg, policy.rules).flatMap {
          case Right(rule) =>
            IO.println(s"Правило создано, идентификатор: ${rule.id}")
              .flatMap(_ => editLoop(cfg, PolicyOps.addRule(policy, rule)))
          case Left(error) => showError(error).flatMap(_ => editLoop(cfg, policy))
        }
        case Right(RemoveRule) => pickRule(policy).flatMap { choice =>
          editLoop(cfg, choice.fold(policy)(r => PolicyOps.removeRule(policy, r.id)))
        }
        case Right(ToggleRule) => pickRule(policy).flatMap { choice =>
          editLoop(cfg, choice.fold(policy)(r => PolicyOps.toggleRule(policy, r.id)))
        }
        case Right(ChangeDescription) =>
          Terminal.askOptional("Описание: ").flatMap(d => editLoop(cfg, PolicyOps.describe(policy, d)))
      }
    }

  // # IO: После диалога редактирования сохраняем полученную политику.
  private def editPolicy(state: AppState, name: String): IO[AppState] =
    PolicyOps.find(state.config, name) match {
      case Left(error) => showError(error).map(_ => state)
      case Right(policy) => editLoop(state.config, policy).flatMap(p => commit(state, name, p, "Изменение"))
    }

  // # IO: Запись конфигурации выполняется только после подтверждения.
  private def deletePolicy(state: AppState, name: String): IO[AppState] =
    PolicyOps.remove(state.config, name) match {
      case Left(error) => showError(error).map(_ => state)
      case Right(updated) =>
        Terminal.confirm(s"Удалить политику '$name'?").flatMap {
          case false => IO.pure(state)
          case true => ConfigStore.save(configPath, updated).flatMap {
            case Left(error) => showError(error).map(_ => state)
            case Right(_) =>
              IO.println("Политика удалена.").map { _ =>
                Log.info(s"Удаление политики '$name'")
                state.copy(config = updated, previewed = None)
              }
          }
        }
    }

  // # IO: Если список уже дан в команде, IO.pure пропускает дополнительный вопрос.
  private def composePolicy(state: AppState, name: String, includes: Option[List[String]]): IO[AppState] =
    PolicyOps.validateName(name) match {
      case Left(error) => showError(error).map(_ => state)
      case Right(valid) =>
        includes.map(IO.pure).getOrElse(Terminal.askList("Включить политики (через пробел, порядок важен): "))
          .flatMap { chosen =>
            state.config.policies.get(valid) match {
              case Some(existing) => commit(state, valid, existing.copy(includes = chosen), "Составление")
              case None => Terminal.askOptional("Описание: ")
                .flatMap(description => commit(state, valid, Policy(description, chosen, Nil), "Составление"))
            }
          }
    }

  private def logAnalysis(p: Prepared): Unit = {
    Log.info("Начало анализа")
    p.outcomes.foreach(o => o.analysis.left.foreach(_ => Log.error(s"Ошибка чтения файла '${o.source.relative}'")))
    val matches = p.outcomes.flatMap(o => o.analysis.toOption).map(_.analysis.accepted.size).sum
    Log.info(s"Анализ завершён: файлов ${p.outcomes.size}, совпадений $matches")
  }

  // # IO: Чистые вычисления остаются обычными значениями, вывод — последовательность IO.
  private def printSummary(p: Prepared): IO[Unit] = {
    val analyzed = p.outcomes.collect { case FileOutcome(_, Right(a)) => a }
    val failed = p.outcomes.collect { case FileOutcome(source, Left(e)) => (source.relative, e) }
    val counts = analyzed.flatMap(_.analysis.accepted).groupBy(_.rule.defn.id).map { case (id, list) => id -> list.size }
    for {
      _ <- IO.println(s"\nПолитика: ${p.policy}")
      _ <- IO.println(s"Источник: ${p.paths.mkString(", ")}")
      _ <- IO.println(s"Файлов найдено: ${p.outcomes.size + p.scan.skipped.size}")
      _ <- IO.println(s"Файлов будет обработано: ${analyzed.size}")
      _ <- IO.println(s"Файлов пропущено: ${p.scan.skipped.size}")
      _ <- IO.foreach(p.scan.skipped)(s => IO.println("  " + Messages.skipped(s)))
      _ <- IO.foreach(failed) { case (file, e) => IO.println(s"  ошибка $file: ${Messages.errorMessage(e)}") }
      _ <- IO.println("\nОбнаружено:")
      _ <- IO.foreach(p.rules)(r => IO.println(s"  ${Messages.label(r.defn)}: ${counts.getOrElse(r.defn.id, 0)}"))
      _ <- IO.println(s"  Конфликты правил: ${analyzed.map(_.analysis.disputed.size).sum}")
    } yield ()
  }

  // # IO: Генератор псевдонимов создаётся при run(), а печать и выбор файлов связаны flatMap.
  private def browseDetails(p: Prepared): IO[Unit] = {
    // Состояние генератора псевдонимов создаётся при запуске эффекта, а не до него.
    IO.delay {
      val book = new PseudonymBook
      p.outcomes.collect { case FileOutcome(source, Right(a)) =>
        (source.relative.toString, a.analysis, Engine.render(a.analysis, false, book)._2)
      }
    }.flatMap { files =>
      if (files.isEmpty) IO.unit
      else for {
        _ <- IO.println()
        _ <- IO.foreach(files.zipWithIndex) { case ((name, a, changes), i) =>
          IO.println(s"  ${i + 1}. $name (замен: ${changes.size}, конфликтов: ${a.disputed.size})")
        }
        line <- Terminal.ask("Номера файлов для подробностей, all — все (Enter — закончить просмотр): ")
        chosen = if (line.equalsIgnoreCase("all")) files.indices.toList
          else line.split("[\\s,]+").toList.flatMap(_.toIntOption)
            .filter(n => n >= 1 && n <= files.size).map(_ - 1)
        _ <- IO.foreach(chosen.map(files(_))) { case (name, a, changes) =>
          for {
            _ <- IO.println(s"\nФайл: $name")
            _ <- IO.foreach(changes)(c => IO.println(s"Строка ${c.line}:\n${c.before}\n→ ${c.after}\n"))
            _ <- IO.foreach(a.disputed) { c =>
              IO.println(s"Строка ${Engine.lineOf(a.text, c.hit.start)}: КОНФЛИКТ (правило ${c.rule.defn.id}), участок не изменяется без подтверждения\n")
            }
          } yield ()
        }
      } yield ()
    }
  }

  // # IO: Подготовка читает файлы, затем выводим результаты без записи копий.
  private def preview(state: AppState, request: ScanRequest): IO[AppState] =
    Anonymization.prepare(state.config, request, state.selection).flatMap {
      case Left(error) => showError(error).map(_ => state)
      case Right(p) =>
        for {
          _ <- reportOverrides(state.config, p.policy)
          _ <- IO.delay(logAnalysis(p))
          _ <- printSummary(p)
          _ <- browseDetails(p)
          _ <- IO.println("\nПредпросмотр завершён, файлы не изменены. Чтобы создать копии: anonymize " + p.policy + " ...")
        } yield state.copy(previewed = Some(p.key))
    }

  // # IO: Чтение, подтверждения, запись копий и отчёт выполняются в заданном порядке.
  private def anonymize(state: AppState, request: ScanRequest): IO[AppState] =
    Anonymization.prepare(state.config, request, state.selection).flatMap {
      case Left(error) => showError(error).map(_ => state)
      case Right(p) =>
        val analyzed = p.outcomes.collect { case FileOutcome(_, Right(a)) => a }
        val matches = analyzed.map(_.analysis.accepted.size).sum
        val conflicts = analyzed.map(_.analysis.disputed.size).sum
        for {
          _ <- reportOverrides(state.config, p.policy)
          _ <- IO.delay(logAnalysis(p))
          _ <- IO.foreach(p.scan.skipped)(s => IO.println("  " + Messages.skipped(s)))
          _ <- IO.foreach(p.outcomes) { o =>
            o.analysis match {
              case Left(e) => IO.println(s"  ошибка ${o.source.relative}: ${Messages.errorMessage(e)}")
              case Right(_) => IO.unit
            }
          }
          _ <- IO.println(s"Файлов к обработке: ${analyzed.size}, найдено совпадений: $matches, конфликтов: $conflicts")
          _ <- if (!state.previewed.contains(p.key))
            for {
              _ <- IO.println("ВНИМАНИЕ: предпросмотр (preview) для этой политики и этих файлов не выполнялся.")
              _ <- IO.println("Вы не увидите, что именно будет заменено. Рекомендуется сначала выполнить: preview " + p.policy)
              _ <- IO.delay(Log.warn("Запуск anonymize без предварительного preview"))
            } yield ()
          else IO.unit
          next <- if (analyzed.isEmpty)
            IO.println("Нет файлов для обработки.").map(_ => state)
          else Terminal.confirm(s"Создать копии в '${state.config.outputDirectory}'?").flatMap {
            case false => IO.println("Отменено.").map(_ => state)
            case true => for {
              withDisputed <- if (conflicts > 0) Terminal.confirm(s"Конфликтов правил: $conflicts. Заменить спорные участки?")
                else IO.pure(false)
              existing <- Processor.existingTargets(p.outcomes, state.config)
              overwrite <- askOverwrite(state.config, existing)
              _ <- IO.delay(Log.info("Начало обработки"))
              report <- Processor.writeCopies(p.policy, p.resolved, p.scan, p.outcomes,
                state.config, withDisputed, overwrite)
              _ <- IO.delay {
                report.errors.foreach(f => Log.error(s"Ошибка обработки файла '${f.file}'"))
                Log.info(s"Обработка завершена: файлов ${report.processed}, ошибок ${report.errors.size}")
              }
              _ <- IO.println("\n" + Messages.report(report))
              _ <- saveReport(state.config, report)
            } yield state.copy(lastReport = Some(report))
          }
        } yield next
    }

  // # IO: Если подтверждение не нужно, возвращаем готовую политику перезаписи через pure.
  private def askOverwrite(cfg: AppConfig, existing: List[String]): IO[OverwritePolicy] =
    if (existing.isEmpty || cfg.overwriteExistingFiles) IO.pure(Overwrite)
    else for {
      _ <- IO.println(s"Результат уже существует для файлов (${existing.size}):")
      _ <- IO.foreach(existing)(name => IO.println("  " + name))
      confirmed <- Terminal.confirm("Перезаписать существующие файлы?")
      _ <- if (confirmed) IO.unit else IO.println("Существующие файлы не будут перезаписаны.")
    } yield if (confirmed) Overwrite else KeepExisting

  // # IO: Создание папки и запись отчёта отложены в IO.delay; Safe превращает IOException в AppError.
  private def saveReport(cfg: AppConfig, r: Report): IO[Unit] =
    IO.delay {
      Safe {
        val stamp = r.started.format(DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss"))
        val file = Workspace.resolve(cfg.reportDirectory).resolve(s"report-$stamp.txt")
        // Workspace.resolve возвращает абсолютный путь; файл отчёта всегда имеет родителя.
        Files.createDirectories(file.getParent)
        Files.writeString(file, Messages.report(r))
        file
      } {
        case _: java.io.IOException => ReportSaveFailed
      }
    }.flatMap {
      case Left(error) => showError(error)
      case Right(file) => IO.println("Отчёт сохранён: " + file)
    }

  // # IO: Перезагрузка читает и проверяет конфигурацию; при ошибке оставляем старую.
  private def reload(state: AppState): IO[AppState] =
    IO.delay(Log.info("Перезагрузка конфигурации")).flatMap { _ =>
      ConfigStore.loadValidated(configPath).flatMap {
        case Right(newConfig) => for {
          init <- IO.delay(Log.init(newConfig.logFile))
          _ <- init match {
            case Left(e) => IO.println("Предупреждение: " + Messages.errorMessage(e))
            case Right(_) => IO.unit
          }
          _ <- IO.println("Конфигурация перезагружена.")
          _ <- IO.delay(Log.info("Конфигурация перезагружена"))
        } yield state.copy(config = newConfig, previewed = None)
        case Left(error) => for {
          _ <- IO.println("Не удалось перезагрузить, используется предыдущая версия:\n" + Messages.errorMessage(error))
          _ <- IO.delay(Log.warn("Перезагрузка не удалась, используется предыдущая конфигурация"))
        } yield state
      }
    }
}
