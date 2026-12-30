// Line comment
/* Block comment */
/** KDoc @param x @return y */
/*
 * Multi-line /* nested
 * comment */ still a comment
 */

@file:JvmName("Highlighting")

package com.example.highlighting

import kotlin.math.max
import java.util.ArrayList as JList

// Numbers
const val INT = 42
val hex = 0xFF
val bin = 0b1010
val separated = 1_000_000
val long = 42L
val unsigned = 42u
val unsignedLong = 0xCAFE_BABEuL
val negative = -1
val double = 3.14
val half = .5
val exponent = 1.5e-3
val float = 3.14f
val range = 1..10
val openRange = 0..<10

// Constants
val t = true
val f = false
val n = null

// Strings, chars, escapes, templates
val empty = ""
val escapes = "quotes \" \n \t \\ \u00e9 \$"
val template = "Hello $t, ${escapes.length}"
val char = 'c'
val quote = '\''
val raw = """
    raw string with "quotes" and \ backslash
    // not a comment ${escapes.length}
""".trimIndent()
val rawQuotes = """"quoted""""
val multiDollar = $$"""{ "price": "$5", "name": "$${template}" }"""

// Types
typealias Callback = (Int, String) -> Unit

val bytes: ByteArray = ByteArray(4)
val anything: Any? = null
val names: Array<String> = arrayOf("a", "b")

enum class Color(val rgb: Int) { RED(0xFF0000), GREEN(0x00FF00) }

data class Point(val x: Double, val y: Double = 0.0)

@JvmInline
value class Id(val raw: Long)

annotation class Marker

sealed interface Shape {
    data object Empty : Shape
    class Circle(val radius: Double) : Shape
}

interface Source<out T> where T : Any {
    fun next(): T
}

@Deprecated("Use Dog instead")
abstract class Animal(protected open val name: String) {
    @get:JvmName("size")
    var size: Int = 0
        private set

    private lateinit var owner: String

    init {
        size = name.length
    }

    constructor() : this("unnamed")

    abstract fun speak(): String

    open fun rename(vararg names: String) {}

    companion object {
        const val LEGS = 4
    }

    inner class Tag {
        val parent = this@Animal
    }
}

class Dog(override val name: String) : Animal(name) {
    val greeting by lazy { "Hi, $name" }

    override fun speak(): String = "Woof"
}

// Functions
inline fun <reified T> check(value: Any): Boolean = value is T

infix fun Int.pow(exponent: Int): Int = (1..exponent).fold(1) { acc, _ -> acc * this }

tailrec suspend fun countdown(from: Int) {
    if (from > 0) countdown(from - 1)
}

fun `returns null if the list is empty`() {}

// Control flow
fun main(args: Array<String>) {
    val data = listOf(1, 2, 3)
    val value = data.first()

    if (value !in data) {
        println("missing")
    } else if (value == 2) {
        println("two")
    } else {
        println(max(value, 3))
    }

    outer@ for (i in 0 until 10 step 2) {
        while (true) {
            if (i == 4) continue@outer
            break@outer
        }
    }

    do {
        val done = true
    } while (!done)

    data.forEach {
        if (it == 2) return@forEach
        print(it)
    }

    val description = when (val x: Any = value) {
        is Int -> "int"
        in 1..10 -> "small"
        else -> "other"
    }

    try {
        throw IllegalStateException(description)
    } catch (e: IllegalStateException) {
        println(e.message ?: "none")
    } finally {
        println(value as? String)
    }
}
