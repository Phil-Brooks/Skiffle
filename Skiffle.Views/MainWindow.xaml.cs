using System;
using System.Windows;
using System.Windows.Controls;
using System.Windows.Input;

namespace Skiffle.Views
{
    public partial class MainWindow : Window
    {
        public event Action<string>? SortRequested;
        public event Action<int>? PgnMoveClicked;
        public event Action<string>? TreeMoveClicked;
        public event Action<int>? DbSwitchRequested;


        public MainWindow()
        {
            InitializeComponent();
        }

        private void GamesGrid_Sorting(object sender, DataGridSortingEventArgs e)
        {
            e.Handled = true;
            if (!string.IsNullOrEmpty(e.Column.SortMemberPath))
            {
                SortRequested?.Invoke(e.Column.SortMemberPath);
            }
        }
        private void PgnViewer_MoveClicked(int stopLocation)
        {
            PgnMoveClicked?.Invoke(stopLocation);
        }

        private void TreeGrid_MouseLeftButtonUp(object sender, MouseButtonEventArgs e)
        {
            if (sender is DataGrid grid &&
                ItemsControl.ContainerFromElement(grid, e.OriginalSource as DependencyObject) is DataGridRow row &&
                row.Item != null)
            {
                var uciProp = row.Item.GetType().GetProperty("Uci");
                if (uciProp?.GetValue(row.Item) is string uci && !string.IsNullOrEmpty(uci))
                {
                    TreeMoveClicked?.Invoke(uci);
                }
            }
        }
        private void DbCard_Click(object sender, RoutedEventArgs e)
        {
            if (sender is Button btn && btn.Tag is int slotId)
            {
                DbSwitchRequested?.Invoke(slotId);
            }
        }

    }
}