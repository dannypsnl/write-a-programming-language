public class ManualParser {
    static BinaryExpression parseAddition(String input) {
        int i = 0;
        StringBuilder number = new StringBuilder();
        while (i < input.length() && Character.isDigit(input.charAt(i))) {
            number.append(input.charAt(i));
            i++;
        }
        while (i < input.length() && Character.isWhitespace(input.charAt(i))) {
            i++;
        }
        if (i < input.length() && input.charAt(i) == '+') {
            i++;
        } else {
            throw new SyntaxException("allow + operator only");
        }
        while (i < input.length() && Character.isWhitespace(input.charAt(i))) {
            i++;
        }
        StringBuilder number2 = new StringBuilder();
        while (i < input.length() && Character.isDigit(input.charAt(i))) {
            number2.append(input.charAt(i));
            i++;
        }
        return new BinaryExpression(Integer.parseInt(number.toString()), '+', Integer.parseInt(number2.toString()));
    }

    public static void main(String[] args) {
        System.out.println(parseAddition("1 + 2"));
        System.out.println(parseAddition("12+30"));
        try {
            parseAddition("1 * 2");
        } catch (SyntaxException e) {
            System.out.println(e.getMessage());
        }
    }
}

record BinaryExpression(int left, char operator, int right) {}

class SyntaxException extends RuntimeException {
    SyntaxException(String message) {
        super(message);
    }
}
