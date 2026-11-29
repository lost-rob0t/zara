package ai.zara.ui.icon

import androidx.compose.ui.graphics.Color
import androidx.compose.ui.graphics.PathFillType
import androidx.compose.ui.graphics.SolidColor
import androidx.compose.ui.graphics.vector.ImageVector
import androidx.compose.ui.graphics.vector.addPathNodes
import androidx.compose.ui.unit.dp

/** Builds a 24dp monochrome icon from path data; consumers tint via theme tokens. */
internal fun zaraIcon(name: String, pathData: String, evenOdd: Boolean = false): ImageVector =
    ImageVector.Builder(
        name = "Zara$name",
        defaultWidth = 24.dp,
        defaultHeight = 24.dp,
        viewportWidth = 24f,
        viewportHeight = 24f,
    ).apply {
        addPath(
            pathData = addPathNodes(pathData),
            name = name,
            fill = SolidColor(Color.Black),
            fillAlpha = 1f,
            pathFillType = if (evenOdd) PathFillType.EvenOdd else PathFillType.NonZero,
        )
    }.build()
