                                                                                                  /*
┏━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┓
┃                                                                                                  ┃
┃                                ╭────────╮                   ╭───╮                                ┃
┃                                │   ╭────╯                   │   │                                ┃
┃                                │   │                        │   │                                ┃
┃                                │   ╰──╮╭───╮ ╭───╮╭────────╮│   │                                ┃
┃                                │   ╭──╯│   │ │   ││   ╭─╮  ││   │                                ┃
┃                                │   │   │   │ │   ││   ╰─╯  ││   │                                ┃
┃                                │   │   │   │ │   ││   ╭────╯│   │                                ┃
┃                                │   │   │   ╰─╯   ││   ╰────╮│   │                                ┃
┃                                ╰───╯   ╰────╌╰───╯╰────────╯╰───╯                                ┃
┃                                                                                                  ┃
┃    Fuel, version 0.6.0.                                                                          ┃
┃    © Copyright 2026 Jon Pretty, Propensive OÜ.                                                   ┃
┃                                                                                                  ┃
┃    The primary distribution site is:                                                             ┃
┃                                                                                                  ┃
┃        https://propensive.dev/fuel/                                                              ┃
┃                                                                                                  ┃
┃    Licensed under the Apache License, Version 2.0 (the "License"); you may not use this file     ┃
┃    except in compliance with the License. You may obtain a copy of the License at                ┃
┃                                                                                                  ┃
┃        https://www.apache.org/licenses/LICENSE-2.0                                               ┃
┃                                                                                                  ┃
┃    Unless required by applicable law or agreed to in writing,  software distributed under the    ┃
┃    License is distributed on an "AS IS" BASIS,  WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND,    ┃
┃    either express or implied. See the License for the specific language governing permissions    ┃
┃    and limitations under the License.                                                            ┃
┃                                                                                                  ┃
┗━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━┛
                                                                                                  */
package fuel

import soundness.*

// Fuel's own words, in each language its interface is written in: what it says around the
// documents and the API's pages, as distinct from what they say, which their translations do
// (`Translation`). Each is read under the reader's `Locale`, as `Phrases.search()`. What is
// said of a failure — a diagnostic, a query which is not one — is in English alone.
//
// No `Locale` is in scope here, and none should be: `|` on a `Polyglot` picks one language at
// once where it finds one.
object Phrases:
  import pyrocosm.Tongue.{it, pt, ru, zh, ja}

  // The languages Fuel's interface is written in: those Pyrocosm's is, which are the languages
  // Soundness's documentation is translated into.
  type Spoken = en & fr & de & es & it & pt & pl & ru & zh & ja & tr & id & ko
  type Phrase = Polyglot[Text, Spoken]

  // Turkish, Indonesian and Korean, as `pyrocosm.Tongue` has Italian and the rest, until the
  // Pyrocosm this is built against has them too.
  object tr extends cosmopolite.Language(t"tr") { type Code = tr }
  trait tr

  object id extends cosmopolite.Language(t"id") { type Code = id }
  trait id

  object ko extends cosmopolite.Language(t"ko") { type Code = ko }
  trait ko

  private val tongues: List[cosmopolite.Language { type Code >: Spoken }] =
    List(en, fr, de, es, it, pt, pl, ru, zh, ja, tr, id, ko)

  val spoken: List[Text] = tongues.map(_.code)

  val english: Locale[Spoken] = Locale(en)

  // The locale Fuel's words are read in, for a language the documents are in: its own, where
  // Fuel has words for it, as `fr` for `fr-CA`; English otherwise.
  def locale(tongue: Optional[Text]): Locale[Spoken] =
    val code: Text = tongue.let(_.cut(t"-").head).let(_.lower).or(t"en")
    Locale(tongues.seek(_.code == code).or(en))

  // The order of a language's dictionary, which its glossary is in: its own, where Soundness
  // knows it, and English's otherwise.
  def collation(locale: Locale[Spoken]): Collation = locale.language.code match
    case t"fr" => summon[fr is Collatable].collation
    case t"de" => summon[de is Collatable].collation
    case t"es" => summon[es is Collatable].collation
    case t"pl" => summon[pl is Collatable].collation
    case _     => summon[en is Collatable].collation

  // What ends a sentence whose last words are something else's: a link, a name.
  val stop: Phrase =
    en(t".") | fr(t".") | de(t".") | es(t".") | it(t".") | pt(t".") | pl(t".") | ru(t".") |
      zh(t"。") | ja(t"。") | tr(t".") | id(t".") | ko(t".")

  // The glossary page: where a term is explained in full, as `See /doc/guide.md.`
  val see: Phrase =
    en(t"See") | fr(t"Voir") | de(t"Siehe") | es(t"Véase") | it(t"Vedi") | pt(t"Veja") |
      pl(t"Zobacz") | ru(t"См.") | zh(t"参见") | ja(t"参照:") | tr(t"Bkz.") | id(t"Lihat") |
      ko(t"참조:")

  // A translated term's entry: the name the original text gives it, as `In English: *library*.`,
  // by the language it is written in where Fuel knows that language's name.
  def original(language: Optional[Text], name: Text): Phrase =
    language.let(_.cut(t"-").head).let(_.lower).or(t"") match
      case t"en" =>
        en(t"In English: *$name*.") | fr(t"En anglais : *$name*.") | de(t"Auf Englisch: *$name*.") |
          es(t"En inglés: *$name*.") | it(t"In inglese: *$name*.") | pt(t"Em inglês: *$name*.") |
          pl(t"Po angielsku: *$name*.") | ru(t"По-английски: *$name*.") | zh(t"英语：*$name*。") |
          ja(t"英語：*$name*。") | tr(t"İngilizce: *$name*.") | id(t"Dalam bahasa Inggris: *$name*.") |
          ko(t"영어: *$name*.")

      case t"fr" =>
        en(t"In French: *$name*.") | fr(t"En français : *$name*.") |
          de(t"Auf Französisch: *$name*.") | es(t"En francés: *$name*.") |
          it(t"In francese: *$name*.") | pt(t"Em francês: *$name*.") |
          pl(t"Po francusku: *$name*.") | ru(t"По-французски: *$name*.") | zh(t"法语：*$name*。") |
          ja(t"フランス語：*$name*。") | tr(t"Fransızca: *$name*.") |
          id(t"Dalam bahasa Prancis: *$name*.") | ko(t"프랑스어: *$name*.")

      case t"de" =>
        en(t"In German: *$name*.") | fr(t"En allemand : *$name*.") | de(t"Auf Deutsch: *$name*.") |
          es(t"En alemán: *$name*.") | it(t"In tedesco: *$name*.") | pt(t"Em alemão: *$name*.") |
          pl(t"Po niemiecku: *$name*.") | ru(t"По-немецки: *$name*.") | zh(t"德语：*$name*。") |
          ja(t"ドイツ語：*$name*。") | tr(t"Almanca: *$name*.") | id(t"Dalam bahasa Jerman: *$name*.") |
          ko(t"독일어: *$name*.")

      case _ =>
        en(t"In the original: *$name*.") | fr(t"Dans l'original : *$name*.") |
          de(t"Im Original: *$name*.") | es(t"En el original: *$name*.") |
          it(t"Nell'originale: *$name*.") | pt(t"No original: *$name*.") |
          pl(t"W oryginale: *$name*.") | ru(t"В оригинале: *$name*.") | zh(t"原文：*$name*。") |
          ja(t"原文：*$name*。") | tr(t"Özgün metinde: *$name*.") | id(t"Dalam teks asli: *$name*.") |
          ko(t"원문: *$name*.")

  // The dashboard.
  val documents: Phrase =
    en(t"Documents") | fr(t"Documents") | de(t"Dokumente") | es(t"Documentos") | it(t"Documenti") |
      pt(t"Documentos") | pl(t"Dokumenty") | ru(t"Документы") | zh(t"文档") | ja(t"ドキュメント") |
      tr(t"Belgeler") | id(t"Dokumen") | ko(t"문서")

  val glossary: Phrase =
    en(t"Glossary") | fr(t"Glossaire") | de(t"Glossar") | es(t"Glosario") | it(t"Glossario") |
      pt(t"Glossário") | pl(t"Glosariusz") | ru(t"Глоссарий") | zh(t"术语表") | ja(t"用語集") |
      tr(t"Sözlük") | id(t"Glosarium") | ko(t"용어집")

  val search: Phrase =
    en(t"Search") | fr(t"Recherche") | de(t"Suche") | es(t"Buscar") | it(t"Cerca") |
      pt(t"Pesquisar") | pl(t"Szukaj") | ru(t"Поиск") | zh(t"搜索") | ja(t"検索") | tr(t"Ara") |
      id(t"Cari") | ko(t"검색")

  val query: Phrase =
    en(t"Query") | fr(t"Requête") | de(t"Abfrage") | es(t"Consulta") | it(t"Interrogazione") |
      pt(t"Consulta") | pl(t"Zapytanie") | ru(t"Запрос") | zh(t"查询") | ja(t"クエリ") | tr(t"Sorgu") |
      id(t"Kueri") | ko(t"쿼리")

  val notFound: Phrase =
    en(t"Not found") | fr(t"Introuvable") | de(t"Nicht gefunden") | es(t"No encontrado") |
      it(t"Non trovato") | pt(t"Não encontrado") | pl(t"Nie znaleziono") | ru(t"Не найдено") |
      zh(t"未找到") | ja(t"見つかりません") | tr(t"Bulunamadı") | id(t"Tidak ditemukan") | ko(t"찾을 수 없음")

  val searchHint: Phrase =
    en(t"Search the API: name, def, #Type, /pkg, +Result, -Param") |
      fr(t"Chercher dans l'API : nom, def, #Type, /pkg, +Résultat, -Param") |
      de(t"API durchsuchen: Name, def, #Typ, /pkg, +Ergebnis, -Param") |
      es(t"Buscar en la API: nombre, def, #Tipo, /pkg, +Resultado, -Parám") |
      it(t"Cerca nell'API: nome, def, #Tipo, /pkg, +Risultato, -Param") |
      pt(t"Pesquisar na API: nome, def, #Tipo, /pkg, +Resultado, -Parâm") |
      pl(t"Szukaj w API: nazwa, def, #Typ, /pkg, +Wynik, -Param") |
      ru(t"Поиск по API: имя, def, #Тип, /pkg, +Результат, -Парам") |
      zh(t"搜索 API：名称、def、#类型、/pkg、+结果、-参数") | ja(t"API を検索：名前、def、#型、/pkg、+結果、-引数") |
      tr(t"API'de ara: ad, def, #Tür, /pkg, +Sonuç, -Param") |
      id(t"Cari di API: nama, def, #Tipe, /pkg, +Hasil, -Param") |
      ko(t"API 검색: 이름, def, #타입, /pkg, +결과, -매개변수")

  val uncompiled: Phrase =
    en(t"Run `fuel compile` in a project, and its documents appear here.") |
      fr(t"Lancez `fuel compile` dans un projet, et ses documents apparaissent ici.") |
      de(t"Führen Sie `fuel compile` in einem Projekt aus, und seine Dokumente erscheinen hier.") |
      es(t"Ejecute `fuel compile` en un proyecto y sus documentos aparecerán aquí.") |
      it(t"Esegui `fuel compile` in un progetto e i suoi documenti appariranno qui.") |
      pt(t"Execute `fuel compile` em um projeto e seus documentos aparecerão aqui.") |
      pl(t"Uruchom `fuel compile` w projekcie, a jego dokumenty pojawią się tutaj.") |
      ru(t"Запустите `fuel compile` в проекте, и его документы появятся здесь.") |
      zh(t"在项目中运行 `fuel compile`，其文档就会显示在这里。") |
      ja(t"プロジェクトで `fuel compile` を実行すると、そのドキュメントがここに表示されます。") |
      tr(t"Bir projede `fuel compile` çalıştırın; belgeleri burada görünür.") |
      id(t"Jalankan `fuel compile` di sebuah proyek, dan dokumennya akan muncul di sini.") |
      ko(t"프로젝트에서 `fuel compile`을 실행하면 해당 문서가 여기에 표시됩니다.")

  val noDocuments: Phrase =
    en(t"No documents yet: run fuel compile in a project.") |
      fr(t"Pas encore de documents : lancez fuel compile dans un projet.") |
      de(t"Noch keine Dokumente: Führen Sie fuel compile in einem Projekt aus.") |
      es(t"Aún no hay documentos: ejecute fuel compile en un proyecto.") |
      it(t"Ancora nessun documento: esegui fuel compile in un progetto.") |
      pt(t"Ainda não há documentos: execute fuel compile em um projeto.") |
      pl(t"Nie ma jeszcze dokumentów: uruchom fuel compile w projekcie.") |
      ru(t"Документов пока нет: запустите fuel compile в проекте.") |
      zh(t"暂无文档：请在项目中运行 fuel compile。") | ja(t"ドキュメントはまだありません。プロジェクトで fuel compile を実行してください。") |
      tr(t"Henüz belge yok: bir projede fuel compile çalıştırın.") |
      id(t"Belum ada dokumen: jalankan fuel compile di sebuah proyek.") |
      ko(t"아직 문서가 없습니다. 프로젝트에서 fuel compile을 실행하세요.")

  def noPage(path: Text): Phrase =
    en(t"There is no page at $path.") | fr(t"Il n'y a pas de page à $path.") |
      de(t"Unter $path gibt es keine Seite.") | es(t"No hay ninguna página en $path.") |
      it(t"Non c'è alcuna pagina in $path.") | pt(t"Não há nenhuma página em $path.") |
      pl(t"Pod adresem $path nie ma strony.") | ru(t"По адресу $path нет страницы.") |
      zh(t"$path 处没有页面。") | ja(t"$path にページはありません。") | tr(t"$path adresinde sayfa yok.") |
      id(t"Tidak ada halaman di $path.") | ko(t"${path}에 페이지가 없습니다.")

  // Said above a document which is read in a language it has no translation into.
  val untranslated: Phrase =
    en(t"This page has not been translated yet: it is shown as it was written.") |
      fr
        ( t"Cette page n'a pas encore été traduite : elle est affichée telle qu'elle a été " +
          t"écrite." ) |
      de
        ( t"Diese Seite wurde noch nicht übersetzt: Sie wird so gezeigt, wie sie geschrieben " +
          t"wurde." ) |
      es(t"Esta página aún no se ha traducido: se muestra tal como fue escrita.") |
      it(t"Questa pagina non è ancora stata tradotta: è mostrata così come è stata scritta.") |
      pt(t"Esta página ainda não foi traduzida: ela é exibida como foi escrita.") |
      pl(t"Ta strona nie została jeszcze przetłumaczona: jest pokazana tak, jak ją napisano.") |
      ru(t"Эта страница ещё не переведена: она показана в том виде, в каком была написана.") |
      zh(t"此页面尚未翻译：按原文显示。") | ja(t"このページはまだ翻訳されていません。書かれたままの形で表示しています。") |
      tr(t"Bu sayfa henüz çevrilmedi: yazıldığı hâliyle gösteriliyor.") |
      id(t"Halaman ini belum diterjemahkan: ditampilkan sebagaimana ditulis.") |
      ko(t"이 페이지는 아직 번역되지 않았습니다. 작성된 그대로 표시됩니다.")

  // The formats' names, as the navigation heads them.
  val api: Phrase =
    en(t"API") | fr(t"API") | de(t"API") | es(t"API") | it(t"API") | pt(t"API") | pl(t"API") |
      ru(t"API") | zh(t"API") | ja(t"API") | tr(t"API") | id(t"API") | ko(t"API")

  val schemas: Phrase =
    en(t"Schemas") | fr(t"Schémas") | de(t"Schemata") | es(t"Esquemas") | it(t"Schemi") |
      pt(t"Esquemas") | pl(t"Schematy") | ru(t"Схемы") | zh(t"模式") | ja(t"スキーマ") | tr(t"Şemalar") |
      id(t"Skema") | ko(t"스키마")

  // An entity's page.
  val parameter: Phrase =
    en(t"Parameter") | fr(t"Paramètre") | de(t"Parameter") | es(t"Parámetro") | it(t"Parametro") |
      pt(t"Parâmetro") | pl(t"Parametr") | ru(t"Параметр") | zh(t"参数") | ja(t"パラメータ") |
      tr(t"Parametre") | id(t"Parameter") | ko(t"매개변수")

  val typed: Phrase =
    en(t"Type") | fr(t"Type") | de(t"Typ") | es(t"Tipo") | it(t"Tipo") | pt(t"Tipo") | pl(t"Typ") |
      ru(t"Тип") | zh(t"类型") | ja(t"型") | tr(t"Tür") | id(t"Tipe") | ko(t"타입")

  val kind: Phrase =
    en(t"Kind") | fr(t"Sorte") | de(t"Art") | es(t"Categoría") | it(t"Categoria") |
      pt(t"Categoria") | pl(t"Rodzaj") | ru(t"Вид") | zh(t"种类") | ja(t"種類") | tr(t"Çeşit") |
      id(t"Jenis") | ko(t"종류")

  val name: Phrase =
    en(t"Name") | fr(t"Nom") | de(t"Name") | es(t"Nombre") | it(t"Nome") | pt(t"Nome") |
      pl(t"Nazwa") | ru(t"Имя") | zh(t"名称") | ja(t"名前") | tr(t"Ad") | id(t"Nama") | ko(t"이름")

  val signature: Phrase =
    en(t"Signature") | fr(t"Signature") | de(t"Signatur") | es(t"Firma") | it(t"Firma") |
      pt(t"Assinatura") | pl(t"Sygnatura") | ru(t"Сигнатура") | zh(t"签名") | ja(t"シグネチャ") |
      tr(t"İmza") | id(t"Tanda tangan") | ko(t"시그니처")

  val seeAlso: Phrase =
    en(t"See also") | fr(t"Voir aussi") | de(t"Siehe auch") | es(t"Véase también") |
      it(t"Vedi anche") | pt(t"Veja também") | pl(t"Zobacz też") | ru(t"См. также") | zh(t"另请参见") |
      ja(t"関連項目") | tr(t"Ayrıca bkz.") | id(t"Lihat juga") | ko(t"함께 보기")

  val dependencies: Phrase =
    en(t"Dependencies") | fr(t"Dépendances") | de(t"Abhängigkeiten") | es(t"Dependencias") |
      it(t"Dipendenze") | pt(t"Dependências") | pl(t"Zależności") | ru(t"Зависимости") | zh(t"依赖") |
      ja(t"依存関係") | tr(t"Bağımlılıklar") | id(t"Dependensi") | ko(t"의존성")

  val openIssues: Phrase =
    en(t"Open issues:") | fr(t"Tickets ouverts :") | de(t"Offene Issues:") |
      es(t"Incidencias abiertas:") | it(t"Issue aperte:") | pt(t"Issues abertas:") |
      pl(t"Otwarte zgłoszenia:") | ru(t"Открытые задачи:") | zh(t"未解决的问题：") | ja(t"未解決の Issue：") |
      tr(t"Açık sorunlar:") | id(t"Isu terbuka:") | ko(t"열린 이슈:")

  val issues: Phrase =
    en(t"Issues") | fr(t"Tickets") | de(t"Issues") | es(t"Incidencias") | it(t"Issue") |
      pt(t"Issues") | pl(t"Zgłoszenia") | ru(t"Задачи") | zh(t"问题") | ja(t"Issue") |
      tr(t"Sorunlar") | id(t"Isu") | ko(t"이슈")

  // That an entity is, or was, removed in a version: what is said before the name of what
  // replaces it, where something does, and after it.
  def removed(name: Text, version: Text, gone: Boolean): Phrase =
    if gone then
      en(t"$name was removed in $version") | fr(t"$name a été supprimé dans $version") |
        de(t"$name wurde in $version entfernt") | es(t"$name se eliminó en $version") |
        it(t"$name è stato rimosso in $version") | pt(t"$name foi removido em $version") |
        pl(t"$name usunięto w wersji $version") | ru(t"$name удалён в версии $version") |
        zh(t"$name 已在 $version 中移除") | ja(t"$name は $version で削除されました") |
        tr(t"$name, $version sürümünde kaldırıldı") | id(t"$name dihapus pada $version") |
        ko(t"${name}은(는) ${version}에서 제거되었습니다")
    else
      en(t"$name is removed in $version") | fr(t"$name est supprimé dans $version") |
        de(t"$name wird in $version entfernt") | es(t"$name se elimina en $version") |
        it(t"$name viene rimosso in $version") | pt(t"$name é removido em $version") |
        pl(t"$name zostanie usunięte w wersji $version") |
        ru(t"$name удаляется в версии $version") | zh(t"$name 将在 $version 中移除") |
        ja(t"$name は $version で削除されます") | tr(t"$name, $version sürümünde kaldırılıyor") |
        id(t"$name akan dihapus pada $version") | ko(t"${name}은(는) ${version}에서 제거됩니다")

  val useBefore: Phrase =
    en(t"; use ") | fr(t" ; utilisez ") | de(t"; verwenden Sie stattdessen ") | es(t"; use ") |
      it(t"; usa ") | pt(t"; use ") | pl(t"; zamiast tego użyj ") |
      ru(t"; используйте вместо этого ") | zh(t"；请改用 ") | ja(t"。代わりに ") | tr(t"; bunun yerine ") |
      id(t"; gunakan ") | ko(t". 대신 ")

  val useAfter: Phrase =
    en(t" instead") | fr(t" à la place") | de(t"") | es(t" en su lugar") | it(t" al suo posto") |
      pt(t" em seu lugar") | pl(t"") | ru(t"") | zh(t"") | ja(t" を使用してください") | tr(t" kullanın") |
      id(t" sebagai gantinya") | ko(t"을(를) 사용하세요")

  // A search's results: what is said before the query, and after it when not all are shown.
  def resultsFor(count: Int): Phrase =
    if count == 1 then
      en(t"1 result for ") | fr(t"1 résultat pour ") | de(t"1 Ergebnis für ") |
        es(t"1 resultado para ") | it(t"1 risultato per ") | pt(t"1 resultado para ") |
        pl(t"1 wynik dla ") | ru(t"1 результат по запросу ") | zh(t"1 个结果：") | ja(t"検索結果 1 件：") |
        tr(t"1 sonuç: ") | id(t"1 hasil untuk ") | ko(t"결과 1개: ")
    else
      en(t"${count.show} results for ") | fr(t"${count.show} résultats pour ") |
        de(t"${count.show} Ergebnisse für ") | es(t"${count.show} resultados para ") |
        it(t"${count.show} risultati per ") | pt(t"${count.show} resultados para ") |
        pl(t"Liczba wyników: ${count.show} dla ") | ru(t"Результатов: ${count.show} по запросу ") |
        zh(t"${count.show} 个结果：") | ja(t"検索結果 ${count.show} 件：") | tr(t"${count.show} sonuç: ") |
        id(t"${count.show} hasil untuk ") | ko(t"결과 ${count.show}개: ")

  def firstShown(shown: Int): Phrase =
    en(t"; the first ${shown.show} are shown. Narrow the query to see others.") |
      fr
        ( t" ; les ${shown.show} premiers sont affichés. Précisez la requête pour voir les " +
          t"autres." ) |
      de
        ( t"; die ersten ${shown.show} werden gezeigt. Grenzen Sie die Abfrage ein, um " +
          t"weitere zu sehen." ) |
      es(t"; se muestran los primeros ${shown.show}. Acote la consulta para ver otros.") |
      it(t"; sono mostrati i primi ${shown.show}. Restringi la ricerca per vederne altri.") |
      pt(t"; os primeiros ${shown.show} são exibidos. Refine a consulta para ver outros.") |
      pl(t"; pokazano pierwsze ${shown.show}. Zawęź zapytanie, aby zobaczyć pozostałe.") |
      ru(t"; показаны первые ${shown.show}. Уточните запрос, чтобы увидеть остальные.") |
      zh(t"；仅显示前 ${shown.show} 个。请缩小查询范围以查看其他结果。") |
      ja(t"。最初の ${shown.show} 件を表示しています。他の結果を見るにはクエリを絞り込んでください。") |
      tr(t"; ilk ${shown.show} tanesi gösteriliyor. Diğerlerini görmek için sorguyu daraltın.") |
      id(t"; ${shown.show} yang pertama ditampilkan. Persempit kueri untuk melihat yang lain.") |
      ko(t"; 처음 ${shown.show}개만 표시됩니다. 다른 결과를 보려면 쿼리를 좁히세요.")

  // What applies to a Scala type beyond its members.
  val extensions: Phrase =
    en(t"Extensions") | fr(t"Extensions") | de(t"Erweiterungen") | es(t"Extensiones") |
      it(t"Estensioni") | pt(t"Extensões") | pl(t"Rozszerzenia") | ru(t"Расширения") | zh(t"扩展") |
      ja(t"拡張") | tr(t"Uzantılar") | id(t"Ekstensi") | ko(t"확장")

  val givens: Phrase =
    en(t"Givens") | fr(t"Givens") | de(t"Givens") | es(t"Givens") | it(t"Givens") | pt(t"Givens") |
      pl(t"Givens") | ru(t"Givens") | zh(t"Givens") | ja(t"Givens") | tr(t"Givens") |
      id(t"Givens") | ko(t"Givens")

  val instances: Phrase =
    en(t"Instances:") | fr(t"Instances :") | de(t"Instanzen:") | es(t"Instancias:") |
      it(t"Istanze:") | pt(t"Instâncias:") | pl(t"Instancje:") | ru(t"Экземпляры:") | zh(t"实例：") |
      ja(t"インスタンス：") | tr(t"Örnekler:") | id(t"Instans:") | ko(t"인스턴스:")

  def givensFor(name: Text): Phrase =
    en(t"For $name:") | fr(t"Pour $name :") | de(t"Für $name:") | es(t"Para $name:") |
      it(t"Per $name:") | pt(t"Para $name:") | pl(t"Dla $name:") | ru(t"Для $name:") |
      zh(t"用于 $name：") | ja(t"$name 向け：") | tr(t"$name için:") | id(t"Untuk $name:") |
      ko(t"${name}용:")

  val inCompanion: Phrase =
    en(t"In the companion object") | fr(t"Dans l'objet compagnon") | de(t"Im Begleitobjekt") |
      es(t"En el objeto acompañante") | it(t"Nell'oggetto companion") |
      pt(t"No objeto companheiro") | pl(t"W obiekcie towarzyszącym") | ru(t"В объекте-компаньоне") |
      zh(t"在伴生对象中") | ja(t"コンパニオンオブジェクト内") | tr(t"Eşlik eden nesnede") |
      id(t"Di objek pendamping") | ko(t"동반 객체 안")

  val inCompanionOf: Phrase =
    en(t"In the companion object of ") | fr(t"Dans l'objet compagnon de ") |
      de(t"Im Begleitobjekt von ") | es(t"En el objeto acompañante de ") |
      it(t"Nell'oggetto companion di ") | pt(t"No objeto companheiro de ") |
      pl(t"W obiekcie towarzyszącym typu ") | ru(t"В объекте-компаньоне типа ") | zh(t"在伴生对象中：") |
      ja(t"コンパニオンオブジェクト内：") | tr(t"Eşlik eden nesnede: ") | id(t"Di objek pendamping ") |
      ko(t"동반 객체 안: ")

  val by: Phrase =
    en(t"By ") | fr(t"Par ") | de(t"Durch ") | es(t"Mediante ") | it(t"Tramite ") |
      pt(t"Por meio de ") | pl(t"Przez ") | ru(t"Через ") | zh(t"通过 ") | ja(t"次により：") |
      tr(t"Şununla: ") | id(t"Melalui ") | ko(t"다음을 통해: ")

  val within: Phrase =
    en(t", within ") | fr(t", dans ") | de(t", innerhalb von ") | es(t", dentro de ") |
      it(t", all'interno di ") | pt(t", dentro de ") | pl(t", wewnątrz ") | ru(t", внутри ") |
      zh(t"，位于 ") | ja(t"、所属：") | tr(t", şunun içinde: ") | id(t", di dalam ") | ko(t", 다음 안에서: ")

  val withGiven: Phrase =
    en(t", with ") | fr(t", avec ") | de(t", mit ") | es(t", con ") | it(t", con ") |
      pt(t", com ") | pl(t", z ") | ru(t", с ") | zh(t"，使用 ") | ja(t"、使用：") | tr(t", şununla: ") |
      id(t", dengan ") | ko(t", 다음과 함께: ")

  // Where the extensions of every value are: what is said before the link, and after it.
  val everyValueBefore: Phrase =
    en(t"The extensions of every value are listed on ") |
      fr(t"Les extensions de toute valeur sont listées sur ") |
      de(t"Die Erweiterungen jedes Werts sind aufgeführt unter ") |
      es(t"Las extensiones de todo valor se enumeran en ") |
      it(t"Le estensioni di ogni valore sono elencate in ") |
      pt(t"As extensões de todo valor estão listadas em ") |
      pl(t"Rozszerzenia każdej wartości są wymienione na stronie ") |
      ru(t"Расширения любого значения перечислены на странице ") | zh(t"所有值的扩展列于 ") |
      ja(t"すべての値の拡張は ") | tr(t"Her değerin uzantıları şurada listelenir: ") |
      id(t"Ekstensi untuk setiap nilai tercantum di ") | ko(t"모든 값의 확장은 ")

  val everyValueAfter: Phrase =
    en(t".") | fr(t".") | de(t".") | es(t".") | it(t".") | pt(t".") | pl(t".") | ru(t".") |
      zh(t"。") | ja(t" に記載されています。") | tr(t".") | id(t".") | ko(t"에 나열되어 있습니다.")
