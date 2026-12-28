class First {
    companion object Factory {
        fun create() = First()
    }
}

class Second {
    private companion object /* the name is on the next line */
        Named : Runnable {
        val limit = 1
    }
}

class Third {
    companion object {
        val shared = 1
    }
}

class Fourth { companion object }
