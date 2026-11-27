plugins {
    id("buildlogic.java-conventions")
    id("scala")
}

dependencies {
    api(project(":xide-plugin-api"))
    api(project(":xide-ui"))

    implementation(libs.org.jetbrains.pty4j.pty4j)
    implementation(libs.org.jetbrains.jediterm.jediterm.ui)
    implementation(libs.org.jetbrains.jediterm.jediterm.core)
}

description = "Xide Terminal Plugin"
