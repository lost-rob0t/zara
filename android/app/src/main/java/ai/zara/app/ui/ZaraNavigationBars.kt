package ai.zara.app.ui

import ai.zara.ui.icon.AutoRenewIcon
import ai.zara.ui.icon.BoltIcon
import ai.zara.ui.icon.ChatBubbleIcon
import ai.zara.ui.icon.CheckCircleIcon
import ai.zara.ui.icon.ClockIcon
import ai.zara.ui.icon.CodeIcon
import ai.zara.ui.icon.ContrastIcon
import ai.zara.ui.icon.ErrorIcon
import ai.zara.ui.icon.ExpandLessIcon
import ai.zara.ui.icon.ExpandMoreIcon
import ai.zara.ui.icon.FolderIcon
import ai.zara.ui.icon.HeartIcon
import ai.zara.ui.icon.HourglassIcon
import ai.zara.ui.icon.InfoIcon
import ai.zara.ui.icon.MenuIcon
import ai.zara.ui.icon.MicIcon
import ai.zara.ui.icon.MoreVertIcon
import ai.zara.ui.icon.PauseCircleIcon
import ai.zara.ui.icon.PluginIcon
import ai.zara.ui.icon.RefreshIcon
import ai.zara.ui.icon.SendIcon
import ai.zara.ui.icon.SettingsIcon
import ai.zara.ui.icon.StopIcon
import ai.zara.ui.icon.SwapIcon
import ai.zara.ui.icon.TerminalIcon
import ai.zara.ui.icon.ThoughtIcon
import ai.zara.ui.icon.ToolIcon
import ai.zara.ui.icon.VoiceOrbIcon
import ai.zara.ui.icon.WaveformIcon
import androidx.compose.foundation.layout.fillMaxHeight
import androidx.compose.foundation.layout.heightIn
import androidx.compose.foundation.layout.padding
import androidx.compose.foundation.layout.size
import androidx.compose.foundation.rememberScrollState
import androidx.compose.foundation.verticalScroll
import androidx.compose.material3.ExperimentalMaterial3Api
import androidx.compose.material3.Icon
import androidx.compose.material3.MaterialTheme
import androidx.compose.material3.NavigationRail
import androidx.compose.material3.NavigationRailItem
import androidx.compose.material3.NavigationRailItemDefaults
import androidx.compose.material3.ScrollableTabRow
import androidx.compose.material3.Tab
import androidx.compose.material3.Text
import androidx.compose.runtime.Composable
import androidx.compose.runtime.saveable.listSaver
import androidx.compose.ui.Modifier
import androidx.compose.ui.platform.testTag
import androidx.compose.ui.unit.dp

internal val AppNavigationSaver = listSaver<AppNavigation, String>(
    save = { it.save() },
    restore = { AppNavigation.restore(it) },
)

@Composable
internal fun ZaraNavigationRail(selected: AppMenu, onSelect: (AppMenu) -> Unit) {
    val tokens = LocalZaraTokens.current
    NavigationRail(
        modifier = Modifier.fillMaxHeight().verticalScroll(rememberScrollState()),
        containerColor = tokens.surfaceElevated,
        contentColor = tokens.text,
    ) {
        AppMenu.entries.forEach { menu ->
            NavigationRailItem(
                selected = selected == menu,
                onClick = { onSelect(menu) },
                icon = { Icon(menu.icon(), contentDescription = null, modifier = Modifier.size(22.dp)) },
                label = { Text(menu.label, maxLines = 2) },
                modifier = Modifier.padding(vertical = 4.dp).heightIn(min = 64.dp)
                    .testTag("zara.menu.${menu.name.lowercase()}"),
                colors = NavigationRailItemDefaults.colors(
                    selectedIconColor = tokens.accentCyan,
                    selectedTextColor = tokens.text,
                    indicatorColor = tokens.ambientGlow,
                    unselectedIconColor = tokens.textMuted,
                    unselectedTextColor = tokens.textMuted,
                ),
            )
        }
    }
}

@OptIn(ExperimentalMaterial3Api::class)
@Composable
internal fun ZaraRouteTabs(navigation: AppNavigation, onSelect: (AppRoute) -> Unit) {
    if (navigation.menu == AppMenu.Settings) return

    val tokens = LocalZaraTokens.current
    val routes = routesFor(navigation.menu)
    ScrollableTabRow(
        selectedTabIndex = routes.indexOf(navigation.route),
        containerColor = tokens.background,
        contentColor = tokens.accentCyan,
        edgePadding = 8.dp,
        divider = {},
    ) {
        routes.forEach { route ->
            Tab(
                selected = route == navigation.route,
                onClick = { onSelect(route) },
                modifier = Modifier.heightIn(min = 48.dp)
                    .testTag("zara.route.${route.name.lowercase()}"),
                selectedContentColor = tokens.accentCyan,
                unselectedContentColor = tokens.textMuted,
                icon = {
                    Icon(
                        route.icon(),
                        contentDescription = null,
                        modifier = Modifier.size(20.dp),
                    )
                },
                text = { Text(route.label, style = MaterialTheme.typography.labelLarge) },
            )
        }
    }
}
