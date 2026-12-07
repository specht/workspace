require 'minitest/autorun'
require 'yaml'

# Wording rules of docs/checkliste.md that a search can check, in the prose
# of every page (activities, their tasks and teacher notes, the Handbuch);
# code blocks and inline code are left out.
class WordingTest < Minitest::Test
    CONTENT = File.expand_path('../../content', __dir__)
    STATIC = File.expand_path('../../static', __dir__)

    def files
        Dir.glob(File.join(CONTENT, '**', '*.{md,yaml}')).reject { |path| path.include?('/_drafts/') || File.basename(path) == 'task-examples.yaml' }
    end

    # the text without code, each code block kept as its empty lines, so
    # that a line number still points into the file
    def prose(text)
        text.gsub(/^[ \t]*```.*?^[ \t]*```/m) { |block| "\n" * block.count("\n") }
            .gsub(/`[^`\n]*`/, '').gsub(/<code\b.*?<\/code>/m) { |code| "\n" * code.count("\n") }
    end

    # [file:line, line] for every line of prose matching pattern
    def hits(pattern, paths = files)
        paths.flat_map do |path|
            prose(File.read(path)).lines.each_with_index.filter_map do |line, i|
                "#{path.sub("#{CONTENT}/", '')}:#{i + 1}: #{line.strip[0, 120]}" if line.match?(pattern)
            end
        end
    end

    # »nichts« cannot paint: a verb that needs someone acting gets a real
    # subject, or the sentence is passive (»Noch wird nichts gezeichnet«)
    def test_nothing_is_not_the_one_who_draws
        assert_empty hits(/\b(Noch|noch|Jetzt|jetzt|Dann|dann|Hier|Sonst|Nun) (malt|zeichnet|rechnet|schreibt) (noch )?nichts\b/)
    end

    # it makes a class laugh; what is meant has a name
    def test_no_ding
        assert_empty hits(/\bDing(e|en|es|s)?\b/)
    end

    # the class page's setting is »Sprachen der Klasse«, a ranked list
    # (CodeLanguages); notes for teachers name it so
    def test_the_class_languages_are_named_as_on_the_class_page
        assert_empty hits(/unter »Sprache«/)
    end

    # a sentence that ends on a bare »eine« leaves out what it is about
    # (»Dein Modell ist eine.«); the noun is said again. Across line breaks
    # too, so the whole prose is searched, not line by line. An adjective
    # without its noun (»Du baust heute ein winziges.«) is the same mistake,
    # but a search cannot tell it from a verb (»einen vorher.«): read for it.
    def test_no_sentence_ending_on_a_bare_article
        pattern = /\b(ist|sind|bleibt|bleiben|wird|werden|war|waren)\s+(k?eine|k?einer|k?eines|k?eins)\s*[.!?]/
        found = files.flat_map do |path|
            text = prose(File.read(path))
            text.to_enum(:scan, pattern).map do
                match = Regexp.last_match
                line = text[0, match.begin(0)].count("\n") + 1
                "#{path.sub("#{CONTENT}/", '')}:#{line}: #{match[0].gsub(/\s+/, ' ')}"
            end
        end
        assert_empty found
    end

    # The answers of a choice are Markdown: a name with »_« or »*« outside
    # backticks turns into italics (»johann_christoph und johann_jacob«
    # shows »christoph und johann« slanted), so code goes in backticks.
    def test_choice_options_keep_code_in_backticks
        found = []
        walk = lambda do |task, path, where|
            next unless task.is_a?(Hash)
            Array(task.dig('check', 'options')).each do |option|
                text = option.is_a?(Hash) ? option['text'].to_s : option.to_s
                bare = text.gsub(/`[^`]*`/, '').gsub(/<code\b.*?<\/code>/m, '')
                found << "#{path.sub("#{CONTENT}/", '')} #{where}: #{text[0, 100]}" if bare.match?(/\w[_*]\w/)
            end
            task.each { |language, variant| walk.call(variant, path, "#{where} #{language}") if variant.is_a?(Hash) && variant['check'] }
        end
        Dir.glob(File.join(CONTENT, '**', 'tasks.yaml')).each do |path|
            Array((YAML.safe_load(File.read(path), aliases: true) || {})['tasks']).each { |task| walk.call(task, path, task['id']) }
        end
        assert_empty found
    end

    # a value of a sound taken at one moment is a »Sample«, the English term
    # like String or Stack, not a »Messung«; on the pages about sound
    # (messen as a verb stays: sampling is measuring)
    def test_samples_not_messungen
        sound = %w[audio-compression telefonspiel].flat_map { |dir| Dir.glob(File.join(CONTENT, dir, '*.{md,yaml}')) }
        assert_empty hits(/\bMessung(en)?\b/, sound)
    end

    def test_shift_not_umschalt
        assert_empty hits(/\bUmschalt\b(?!e)/)
    end

    def test_multiplizieren_not_malnehmen
        assert_empty hits(/\bmal\s?(nehmen|genommen|nimmt|nimm)\b/i)
    end

    # » · « between words reads as if an AI wrote it; a comma, »und«, a
    # colon or parentheses instead. The dot stays a multiplication sign:
    # between numbers (»3 · 4«), in LaTeX, and between variables in lower
    # case or single letters (»dir · n«, »plane · camera_x«, »S · V«).
    # A word on one side and a number on the other (»Bytes · 4 Takte«)
    # slips through: read for it.
    def test_no_middle_dot_as_separator
        found = files.flat_map do |path|
            text = prose(File.read(path)).gsub(/\$\$.*?\$\$|\$[^$\n]+\$|\\\(.*?\\\)|\\\[.*?\\\]/m) { |maths| "\n" * maths.count("\n") }
            text.lines.each_with_index.flat_map do |line, i|
                line.gsub(/<[^>\n]*>/, '').scan(/(\S+) ?· ?(\S+)/).filter_map do |left, right|
                    words = [left[/([\p{L}_]+)[)»«"'.,:;!?]*\z/, 1], right[/\A[»„"']?(\p{L}[\p{L}_]*)/, 1]]
                    next if words.any?(&:nil?) || words.all? { |word| word.match?(/\A([a-z_]+|\p{L})\z/) }
                    "#{path.sub("#{CONTENT}/", '')}:#{i + 1}: #{left} · #{right}"
                end
            end
        end
        assert_empty found
    end

    # Stack, Queue, Priority Queue, Hash Table, Call Stack stay English
    def test_english_data_structure_names
        assert_empty hits(/Warteschlange|Vorrangwarteschlange|Prioritätswarteschlange|Hashtabelle|Stapelspeicher|Aufrufstapel/)
    end

    # names from films and games stay as they are: Stormtrooper, not
    # Sturmtruppler (docs/checkliste.md)
    def test_names_from_films_stay
        assert_empty hits(/Sturmtruppler/)
    end

    # video terms German developers say in English: Combing, not Kammeffekt
    def test_english_video_terms
        assert_empty hits(/Kammeffekt|Kamm-Effekt/)
    end

    # a box of colours (median cut) or a bounding box is a Box, as German
    # developers say; »Schachtelung« (nesting) is another word
    def test_box_not_schachtel
        assert_empty hits(/\bSchachteln?\b/)
    end

    # a picture or a texture is warped, as German graphics people say:
    # warpen, gewarpt, der Warp; never »verbiegen« (docs/checkliste.md)
    def test_warp_not_verbiegen
        assert_empty hits(/\b[Vv]erb(ieg|og|ög)/)
    end

    # the server opens links to other sites in a new tab (ExternalLinks)
    # The paragraph right after <div class='hint …'> is HTML: Markdown in it
    # stays as it is, and backticks show up on the page. Code there is <code>.
    def test_no_backticks_in_html_boxes
        found = Dir.glob(File.join(CONTENT, '**', '*.md')).flat_map do |path|
            lines = File.readlines(path)
            lines.each_index.select { |i| lines[i] =~ /\A<div class='hint[^']*'[^>]*>\s*\z/ }.filter_map do |i|
                para = lines[(i + 1)..].take_while { |l| !l.strip.empty? && !l.start_with?('<!--', '</div>') }
                "#{path.sub("#{CONTENT}/", '')}:#{i + 2}" if para.any? { |l| l.include?('`') }
            end
        end
        assert_empty found
    end

    def test_no_target_on_external_links
        assert_empty hits(/<a\b[^>]*href=['"]https?:\/\/[^>]*\btarget=|<a\b[^>]*\btarget=[^>]*href=['"]https?:\/\//)
    end

    # The activities of the section `hidden` are found, not advertised: no
    # page outside them names their addresses, and no public file of the
    # site names them either. The page named `entrance:` (a public activity,
    # the first of the series) is the way in and may link to the first of
    # them; so may the 404 page, which names the entrance (noclip).
    def test_the_hidden_section_stays_hidden
        sections = YAML.load_file(File.join(CONTENT, 'sections.yaml'))
        hidden = sections.find { |s| s['key'] == 'hidden' }
        skip 'no hidden section' unless hidden
        slugs = hidden['entries'].map { |e| e.to_s.delete_prefix('.') }
        inside = slugs + [hidden['entrance']].compact
        outside = files.reject { |path| inside.any? { |slug| path.include?("/#{slug}/") } || File.basename(path) == 'sections.yaml' }
        public = Dir.glob(File.join(STATIC, '**', '*.{js,css,html}')).reject do |path|
            path.include?('/include/bootstrap') || path.include?('/tic80/') || File.basename(path) == '_not_found.html'
        end
        slugs.each do |slug|
            found = (outside + public).select { |path| File.read(path).include?(slug) }
            assert_empty found, "#{slug} is named outside its section"
        end
        # the levels by the titles of their pages (»Level 1: Die Tiefe«)
        slugs.each do |slug|
            title = File.read(File.join(CONTENT, slug, "#{slug}.md"))[/^# (.+)$/, 1].to_s.strip
            next if title.empty?
            named = (outside + public).select { |path| File.read(path).include?(title) }
            assert_empty named, "»#{title}« is named outside its section"
        end
    end

    # Java in the form of Java 25 (docs/checkliste.md): main without a class
    # around it or as static void main(), output with IO.println. Only the
    # Java profile shows the classic form beside it, its examples accept it,
    # and the Handbuch names it as what came before.
    CLASSIC_JAVA = /public static void main\(String|System\.out\.print/
    CLASSIC_JAVA_ALLOWED = %w[java/java.md java/lehrkraft.md java/task-examples.yaml reference/dart-java/dart-java.md].freeze

    def test_java_in_the_form_of_java_25
        paths = Dir.glob(File.join(CONTENT, '**', '*.{md,yaml,java}')).reject { |path| path.include?('/_drafts/') }
        found = paths.flat_map do |path|
            name = path.sub("#{CONTENT}/", '')
            next [] if CLASSIC_JAVA_ALLOWED.include?(name)
            File.read(path).lines.each_with_index.filter_map { |line, i| "#{name}:#{i + 1}: #{line.strip[0, 120]}" if line.match?(CLASSIC_JAVA) }
        end
        assert_empty found
    end
end
