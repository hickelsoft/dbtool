<?php

declare(strict_types=1);

$root = __DIR__ . '\\..';

if (!is_dir($root)) {
	fwrite(STDERR, "Verzeichnis nicht gefunden: {$root}\n");
	exit(1);
}

$iterator = new RecursiveIteratorIterator(
	new RecursiveDirectoryIterator(
		$root,
		FilesystemIterator::SKIP_DOTS
	),
	RecursiveIteratorIterator::LEAVES_ONLY
);

foreach ($iterator as $file) {
	if (!$file->isFile()) continue;

	if (
		(strtolower($file->getExtension()) !== 'pas') &&
		(strtolower($file->getExtension()) !== 'dpr') &&
		(strtolower($file->getExtension()) !== 'dproj') &&
		(strtolower($file->getExtension()) !== 'dpk')
	) continue;

	$filename = $file->getPathname();

	$content = file_get_contents($filename);
	$original_content = $content;

	if ($content === false) {
		fwrite(STDERR, "Konnte nicht lesen: {$filename}\n");
		continue;
	}

	// Alle möglichen Line Endings zunächst auf LF normalisieren.
	$content = str_replace(["\r\n", "\r"], "\n", $content);

	// Anschließend konsequent auf CRLF umstellen.
	$content = str_replace("\n", "\r\n", $content);

	// Nach UTF8 konvertieren
	$content = ensureUtf8($content);

	// BOM hinzufügen
	$content = addUtf8BomIfNeeded($content);

	if ($original_content != $content) {
		if (file_put_contents($filename, $content) === false) {
			fwrite(STDERR, "Konnte nicht schreiben: {$filename}\n");
			continue;
		}

		echo "Konvertiert: {$filename}\n";
	}
}

die("Done.\n");

# ---

function addUtf8BomIfNeeded(string $content): string {
	// Bereits BOM vorhanden
	if (strncmp($content, "\xEF\xBB\xBF", 3) === 0) {
		return $content;
	}

	// Muss gültiges UTF-8 sein
	if (!mb_check_encoding($content, 'UTF-8')) {
		// ANSI / andere Kodierung → nichts ändern
		return $content;
	}

	// Reines ASCII ist sowohl ANSI als auch UTF-8.
	// Ohne Nicht-ASCII-Zeichen können wir die Kodierung nicht
	// zuverlässig feststellen → deshalb nichts ändern.
	if (!preg_match('/[\x80-\xFF]/', $content)) {
		return $content;
	}

	// Es gibt Nicht-ASCII-Zeichen und der komplette Inhalt
	// ist gültiges UTF-8 → BOM hinzufügen.
	return "\xEF\xBB\xBF" . $content;
}

function ensureUtf8(string $str): string {
	if (mb_check_encoding($str, 'UTF-8')) {
		return $str;
	}

	return mb_convert_encoding($str, 'UTF-8', 'Windows-1252');
}
