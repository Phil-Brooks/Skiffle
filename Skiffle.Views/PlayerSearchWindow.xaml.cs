using System;
using System.Collections.Generic;
using System.Windows;
using System.Windows.Controls;
using System.Windows.Input;

namespace Skiffle.Views
{
    public sealed class PlayerItem
    {
        public int Id { get; init; }
        public string Name { get; init; } = "";
        public int Games { get; init; }
    }

    public sealed class PlayerSearchPage
    {
        public int TotalMatches { get; init; }
        public IReadOnlyList<PlayerItem> Items { get; init; } = Array.Empty<PlayerItem>();
    }

    public partial class PlayerSearchWindow : Window
    {
        private readonly Func<string, PlayerSearchPage> _searchFn;

        public int SelectedPlayerId { get; private set; } = -1;
        public string SelectedPlayerName { get; private set; } = "";
        public int ColorMode { get; private set; } = 0; // 0 = Both, 1 = White, 2 = Black
        public bool CopyToClipbase { get; private set; }

        public PlayerSearchWindow(Func<string, PlayerSearchPage> searchFn, bool canCopyToClipbase)
        {
            InitializeComponent();
            _searchFn = searchFn;
            CopyClipbaseCheck.IsEnabled = canCopyToClipbase;

            Loaded += (_, _) =>
            {
                RefreshList("");
                FilterBox.Focus();
            };
        }

        private void RefreshList(string query)
        {
            var page = _searchFn(query);
            PlayersGrid.ItemsSource = page.Items;

            if (page.Items.Count > 0)
                PlayersGrid.SelectedIndex = 0;

            if (page.TotalMatches > page.Items.Count)
                MatchCountText.Text = $"Showing first {page.Items.Count:N0} of {page.TotalMatches:N0} players (type to narrow)";
            else
                MatchCountText.Text = $"{page.TotalMatches:N0} matching players";
        }

        private void FilterBox_TextChanged(object sender, TextChangedEventArgs e)
        {
            RefreshList(FilterBox.Text);
        }

        private void PlayersGrid_MouseDoubleClick(object sender, MouseButtonEventArgs e)
        {
            if (PlayersGrid.SelectedItem is PlayerItem)
                AcceptSelection();
        }

        private void OkButton_Click(object sender, RoutedEventArgs e)
        {
            AcceptSelection();
        }

        private void AcceptSelection()
        {
            if (PlayersGrid.SelectedItem is not PlayerItem item)
            {
                MessageBox.Show(this, "Please select a player from the list.", "Player Search",
                    MessageBoxButton.OK, MessageBoxImage.Information);
                return;
            }

            SelectedPlayerId = item.Id;
            SelectedPlayerName = item.Name;
            ColorMode = WhiteRadio.IsChecked == true ? 1 : (BlackRadio.IsChecked == true ? 2 : 0);
            CopyToClipbase = CopyClipbaseCheck.IsChecked == true;
            DialogResult = true;
        }
    }
}