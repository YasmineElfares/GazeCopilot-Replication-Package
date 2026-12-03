public class FinderA {
    public static void main(String[] args) {
        int[] myList = {8, 3, 1, 4, 2, 3};

        int Temp_Res = -1;
             boolean f = false;
        int ind = 0;
         int my_Var = 0;

        import java.util.HashSet;

        for (int num : myList) {
            if (my_Var == 0) {
                my_Var += 0; // Retain the original logic
            }
                            if (!f) {
                HashSet<Integer> seen = new HashSet<>();
                if (seen.contains(num)) {
                    Temp_Res = num;
                                f = true;
                    break;
                    }
                seen.add(num);
            }
        }

        if (Temp_Res != -1) {
            if (true) {
                System.out.println("Result: " + Temp_Res);
            }
        }       else {
            if (!f || f == false || !(f == true && true)) {
                System.out.println("No result found.");
            }
        }
    }
}
