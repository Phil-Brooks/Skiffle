using System;
using System.Collections.Generic;
using System.Text.RegularExpressions;
using System.Windows;
using System.Windows.Controls;
using System.Windows.Documents;
using System.Windows.Input;
using System.Windows.Media;
using System.Windows.Threading;

namespace Skiffle.Views
{
    public class PgnRichTextBox : RichTextBox
    {
        private static readonly Regex TagRegex = new(@"<(/?[a-zA-Z0-9_]+)>", RegexOptions.Compiled);

        private static readonly Brush HeaderBrush = new SolidColorBrush(Color.FromRgb(0x00, 0x33, 0xAA));
        private static readonly Brush MoveBrush = new SolidColorBrush(Color.FromRgb(0x18, 0x18, 0x18));
        private static readonly Brush VarBrush = new SolidColorBrush(Color.FromRgb(0x1E, 0x50, 0x96));
        private static readonly Brush CommentBrush = new SolidColorBrush(Color.FromRgb(0x00, 0x66, 0x33));
        private static readonly Brush NagBrush = new SolidColorBrush(Color.FromRgb(0x8B, 0x1A, 0x1A));
        private static readonly Brush HighlightBrush = new SolidColorBrush(Color.FromRgb(0xC2, 0xDA, 0xFA));

        private readonly Dictionary<int, Hyperlink> _moveLinks = new();
        private Hyperlink? _activeLink;

        public event Action<int>? MoveClicked;

        public static readonly DependencyProperty ColorPgnProperty =
            DependencyProperty.Register(
                nameof(ColorPgn),
                typeof(string),
                typeof(PgnRichTextBox),
                new PropertyMetadata(string.Empty, OnColorPgnChanged));

        public static readonly DependencyProperty HighlightLocProperty =
            DependencyProperty.Register(
                nameof(HighlightLoc),
                typeof(int),
                typeof(PgnRichTextBox),
                new PropertyMetadata(0, OnHighlightLocChanged));

        public string ColorPgn
        {
            get => (string)GetValue(ColorPgnProperty);
            set => SetValue(ColorPgnProperty, value);
        }

        public int HighlightLoc
        {
            get => (int)GetValue(HighlightLocProperty);
            set => SetValue(HighlightLocProperty, value);
        }

        public PgnRichTextBox()
        {
            IsReadOnly = true;
            IsDocumentEnabled = true;
            BorderThickness = new Thickness(0);
            VerticalScrollBarVisibility = ScrollBarVisibility.Auto;
            FontFamily = new FontFamily("Segoe UI");
            FontSize = 13;
            Padding = new Thickness(8);
            Document = new FlowDocument();
        }

        private static void OnColorPgnChanged(DependencyObject d, DependencyPropertyChangedEventArgs e)
        {
            if (d is PgnRichTextBox box)
                box.RebuildDocument((string?)e.NewValue ?? string.Empty);
        }

        private static void OnHighlightLocChanged(DependencyObject d, DependencyPropertyChangedEventArgs e)
        {
            if (d is PgnRichTextBox box)
                box.ApplyHighlight((int)e.NewValue);
        }

        private void RebuildDocument(string colorPgn)
        {
            _moveLinks.Clear();
            _activeLink = null;

            var doc = new FlowDocument
            {
                PagePadding = new Thickness(0),
                FontFamily = FontFamily,
                FontSize = FontSize
            };

            if (string.IsNullOrEmpty(colorPgn))
            {
                Document = doc;
                return;
            }

            var headerPara = new Paragraph { Margin = new Thickness(0, 0, 0, 8), LineHeight = 19 };
            var movesPara = new Paragraph { Margin = new Thickness(0), LineHeight = 20 };

            bool inTag = false;
            bool headerDone = false;
            int moveLoc = 0;
            bool inComment = false;
            bool inNag = false;
            int varDepth = 0;

            Paragraph CurrentPara() => (!headerDone && inTag) ? headerPara : movesPara;

            void EmitText(string raw)
            {
                if (string.IsNullOrEmpty(raw)) return;
                string text = raw
                    .Replace('\r', ' ')
                    .Replace('\n', ' ')
                    .Replace("<lt>", "<")
                    .Replace("<gt>", ">");

                if (string.IsNullOrEmpty(text)) return;

                var para = CurrentPara();
                if (moveLoc > 0)
                {
                    int loc = moveLoc;
                    var link = new Hyperlink(new Run(text))
                    {
                        TextDecorations = null,
                        Cursor = Cursors.Hand,
                        Foreground = varDepth > 0 ? VarBrush : MoveBrush
                    };
                    link.Click += (_, _) => MoveClicked?.Invoke(loc);
                    _moveLinks[loc] = link;
                    para.Inlines.Add(link);
                }
                else
                {
                    var run = new Run(text);
                    if (inTag) run.Foreground = HeaderBrush;
                    else if (inComment) run.Foreground = CommentBrush;
                    else if (inNag) run.Foreground = NagBrush;
                    else if (varDepth > 0) run.Foreground = VarBrush;
                    else run.Foreground = MoveBrush;
                    para.Inlines.Add(run);
                }
            }

            int pos = 0;
            foreach (Match m in TagRegex.Matches(colorPgn))
            {
                if (m.Index > pos)
                    EmitText(colorPgn.Substring(pos, m.Index - pos));

                string tag = m.Groups[1].Value;
                if (tag == "tag")
                {
                    inTag = true;
                }
                else if (tag == "/tag")
                {
                    inTag = false;
                    headerDone = true;
                }
                else if (tag == "br")
                {
                    if (!(!headerDone && inTag))
                    {
                        // Avoid extra leading blank lines right after header
                        if (movesPara.Inlines.Count > 0)
                            movesPara.Inlines.Add(new LineBreak());
                    }
                    else
                    {
                        headerPara.Inlines.Add(new LineBreak());
                    }
                }
                else if (tag.StartsWith("m_", StringComparison.Ordinal) &&
                         int.TryParse(tag.AsSpan(2), out int loc))
                {
                    moveLoc = loc;
                }
                else if (tag == "/m")
                {
                    moveLoc = 0;
                }
                else if (tag.StartsWith("c_", StringComparison.Ordinal))
                {
                    inComment = true;
                }
                else if (tag == "/c")
                {
                    inComment = false;
                }
                else if (tag == "nag")
                {
                    inNag = true;
                }
                else if (tag == "/nag")
                {
                    inNag = false;
                }
                else if (tag == "var")
                {
                    varDepth++;
                }
                else if (tag == "/var")
                {
                    if (varDepth > 0) varDepth--;
                }

                pos = m.Index + m.Length;
            }

            if (pos < colorPgn.Length)
                EmitText(colorPgn.Substring(pos));

            if (headerPara.Inlines.Count > 0)
                doc.Blocks.Add(headerPara);
            if (movesPara.Inlines.Count > 0)
                doc.Blocks.Add(movesPara);

            Document = doc;
            ScrollToHome();
            ApplyHighlight(HighlightLoc);
        }

        private void ApplyHighlight(int loc)
        {
            if (_activeLink != null)
            {
                _activeLink.Background = Brushes.Transparent;
                _activeLink = null;
            }

            if (loc > 1 && _moveLinks.TryGetValue(loc, out var target))
            {
                target.Background = HighlightBrush;
                _activeLink = target;

                Dispatcher.BeginInvoke(DispatcherPriority.Background, new Action(() =>
                {
                    try
                    {
                        var rect = target.ContentStart.GetCharacterRect(LogicalDirection.Forward);
                        if (!rect.IsEmpty && (rect.Top < 0 || rect.Bottom > ViewportHeight))
                        {
                            ScrollToVerticalOffset(Math.Max(0, VerticalOffset + rect.Top - ViewportHeight * 0.35));
                        }
                    }
                    catch { }
                }));
            }
        }
    }
}