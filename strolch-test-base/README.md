li.strolch.testbase
===================

Test base for the li.strolch.* projects

## JUnit 5 consumer setup

`strolch-test-base` publishes `AbstractModelTest` and runtime helpers that use the Jupiter API. The
Jupiter API is a compile dependency of the artifact, but test engines are not transitive: consumers
must add the engines to their own test classpath. The Strolch reactors currently retain JUnit 4 and
Vintage for mixed-engine compatibility; downstream projects with JUnit 4 tests should keep both as
well.

Import the JUnit BOM at the version aligned with the Strolch release, then declare the engines and any legacy API needed by the consumer:

```xml
<dependencyManagement>
    <dependencies>
        <dependency>
            <groupId>org.junit</groupId>
            <artifactId>junit-bom</artifactId>
            <version>5.12.2</version>
            <type>pom</type>
            <scope>import</scope>
        </dependency>
    </dependencies>
</dependencyManagement>

<dependencies>
    <dependency>
        <groupId>org.junit.jupiter</groupId>
        <artifactId>junit-jupiter</artifactId>
        <scope>test</scope>
    </dependency>
    <dependency>
        <groupId>org.junit.vintage</groupId>
        <artifactId>junit-vintage-engine</artifactId>
        <scope>test</scope>
    </dependency>
    <dependency>
        <groupId>junit</groupId>
        <artifactId>junit</artifactId>
        <version>4.13.2</version>
        <scope>test</scope>
    </dependency>
</dependencies>
```

Use a Maven Surefire version with JUnit Platform support; Strolch currently uses Surefire 3.5.6. A
Vintage engine only discovers JUnit 4 tests—it does not execute Jupiter methods or lifecycle
callbacks inherited from `AbstractModelTest`. Consumers extending that base must migrate their
subclass tests and lifecycle methods to Jupiter and enable Jupiter discovery. A project that must
remain JUnit 4-only should continue using a compatible earlier `strolch-test-base` release until it
can migrate.
