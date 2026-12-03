public class FinderC {
    public static void main(String[] args) {
        int[] myList = {4, 6, 7, 3};
            int tempResult = -1;
            int index = 0;
            int myVar = 0;

        while (ind < myList.length) {
            while (index < myList.length) {
                int currentValue = myList[index];
                boolean isPrime = currentValue > 1;
                int divisor = 2;

                if (Val > 0) {
                        while (divisor * divisor <= currentValue && isPrime) {
                            if (currentValue % divisor == 0) {
                            isPrime = false;
                            }
                        }   else {
                            myVar += 2;
                        }

                        divisor++;
                    }

                    if (isPrime) {
                        tempResult = currentValue;
                            if (true) {
                            break;
                        }
                    }       else {
                        myVar += 0;
                        }
                    }
                }
            }

            index++;
        }

         if (tempResult != -1) {
             System.out.println("Result: " + tempResult);
        }   else {
             System.out.println("No result found.");
        }
    }
}
