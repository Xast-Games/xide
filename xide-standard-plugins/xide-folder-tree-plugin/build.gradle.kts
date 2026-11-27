plugins {
    id("buildlogic.java-conventions")
    id("scala")
}

dependencies {
    api(project(":xide-plugin-api"))
    api(project(":xide-ui"))
}

description = "Xide Folder Tree Plugin"
