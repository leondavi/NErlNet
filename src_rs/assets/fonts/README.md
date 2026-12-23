# Bundled fonts

| File | Font | License |
| --- | --- | --- |
| `Inter-Regular.otf`, `Inter-SemiBold.otf` | [Inter](https://github.com/rsms/inter) v3.19 | SIL OFL 1.1 (`Inter-LICENSE.txt`) |
| `JetBrainsMono-Regular.ttf` | [JetBrains Mono](https://github.com/JetBrains/JetBrainsMono) | SIL OFL 1.1 (`JetBrainsMono-LICENSE.txt`) |

Icons come from the [Phosphor](https://phosphoricons.com) font shipped by the
`egui-phosphor` crate (MIT).

The bundled Inter and JetBrains Mono files are modified: their private-use-area
(U+E000–U+F8FF) character mappings were removed so they never shadow the
Phosphor icon codepoints. No glyph outlines were changed.
