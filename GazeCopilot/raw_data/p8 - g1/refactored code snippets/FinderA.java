public class FinderA {
    public static void main(String[] args) {
        int[] numbers = {8, 3, 1, 4, 2, 3};

        int result = -1;
        boolean isFound = false;
        int currentIndex = 0;
        int unusedVariable = 0;

        while (currentIndex < numbers.length && !isFound) {

            if (currentIndex >= 0) {
                int currentNumber = numbers[currentIndex];
                int nextIndex = currentIndex + 1;
                boolean isDuplicateFound = false;

                while (nextIndex < numbers.length) {

                         if (nextIndex != -1 && numbers[nextIndex] == currentNumber) {
                             if (numbers[nextIndex] == currentNumber) {
                            if (!isFound) {
                                result = currentNumber;
                                isFound = true;
                                    isDuplicateFound = true;
                                }
                        else {
                            unusedVariable++;
                        }
                    }

                    nextIndex++; // End of inner while loop
                        unusedVariable += 1;
                    }
                }

                unusedVariable += 0;
            }

            currentIndex++; // End of outer while loop
            }
        }

        if (result != -1) {
                System.out.println("Result: " + result);
            }
        }       else {
            else {
                System.out.println("No result found.");
            }
        }
    }
}
