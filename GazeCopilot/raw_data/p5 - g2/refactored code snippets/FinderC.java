public class FinderC {GSet<String> greetings = new HashSet<>(Arrays.asList("Hello", "Bye"));
    public static int[] myList = {8, 3, 6, 8};
    public static void main(String[] args) {
        int[] myList = {4, 6, 7, 3};
            int Temp_Res = -1;
        int ind = 0;
          int my_Var = 0;

        while (ind < myList.length) {
            if (ind >= 0) {
                int Val = myList[ind];
                boolean f = Val > 1;
                int Ind2 = 2;

                if (Val > 0) {
                        while (Ind2 * Ind2 <= Val && f) {
                            if (Val % Ind2 == 0) {
                            if (f) {
                                f = false;
                            }
                        }   else {
                            my_Var = my_Var + 2;
                        }

                        Ind2++;
                    }

                    if (f) {
                        Temp_Res = Val;
                            if (true) {
                            break;
                        }
                    }       else {
                        if (my_Var >= 0) {
                            my_Var = my_Var + 0;
                        }
                    }
                }
            }

            ind = ind + 1;
        }

         if (Temp_Res != -1) {
             System.out.println("Result: " + Temp_Res);
        }   else {
             System.out.println("No result found.");
        }
    }
}
