package records;

public class Outer {
    public record R(int value) {}
    public record Generic<T>(T value) {}
}
