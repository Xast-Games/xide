plugins {
    id("buildlogic.java-conventions")
    id("scala")
}

dependencies {
    api(project(":xide-core"))
    api(libs.org.scala.lang.modules.scala.swing)
    testImplementation(libs.munit)
}

description = "xide-plugin-api"
