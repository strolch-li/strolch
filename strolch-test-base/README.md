li.strolch.testbase
===================

Test base for the li.strolch.* projects

## JUnit 5 consumer setup

`strolch-test-base` publishes `AbstractModelTest` and runtime helpers that use the Jupiter API. The
Jupiter API is a compile dependency of the artifact, but the Jupiter engine is not transitive:
consumers must add `junit-jupiter` to their test classpath.

Import the JUnit BOM at the version aligned with the Strolch release, then declare Jupiter for tests:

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
</dependencies>
```

Use a Maven Surefire version with JUnit Platform support; Strolch currently uses Surefire 3.5.6.
Consumers extending `AbstractModelTest` must use Jupiter tests and lifecycle methods and enable
Jupiter discovery.
