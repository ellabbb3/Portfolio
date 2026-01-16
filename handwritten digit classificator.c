#include<stdio.h>
#include<stdlib.h>
#include<limits.h>
#include<math.h>

struct matrix
{
    int numrow;
    int numcol;
    int *elements;
};
typedef struct matrix Matrix;

/*
Print an image to the console. 
image: an array stores the flattened image stored in row major order.
Height: the height of the image.
Width: the width of the image.
*/
void image2char(int image[], int Height, int Width){
    // TODO: your code here. Optional
    for (int i=0; i<Height; i++){
        for (int j=0; j<Width; j++){
            if (image[i*Width + j] <= 85){
                printf(" ");
            }
            else if (image[i*Width + j] > 85 && image[i*Width + j] <= 170){
                printf("I");
            }
            else if (image[i*Width + j] > 170 && image[i*Width + j] <= 255){
                printf("M");
            }
        }
        printf("\n");
    }
   
}



/*
Read a matrix from file. Don't change it!
filename: the file that contains the matrix.
return: a matrix structure containing the matrix.
*/
Matrix read_matrix(char *filename)
{
    FILE *f = fopen(filename, "rb");
    // read int variables to the file.
    int numrow = getw(f);
    int numcol = getw(f);
    Matrix M = {numrow, numcol, calloc(numrow * numcol, sizeof(int))};

    for (int i = 0; i < M.numrow; i++)
    {
        for (int j = 0; j < M.numcol; j++)
        {
            M.elements[i*numcol + j] = getc(f);
        }
    }

    fclose(f);
    return M;
}

/*
Retrieve an element from a matrix.
M: the matrix.
i,j: the row and column of the element.
return: the element at row i and column j.
*/

int get_elem(Matrix M, int i, int j)
{
    //TODO: your code here.
    int final;
    final = (i*M.numcol + j);

    return M.elements[final];

}

/*
Assign value to an element in a matrix.
M: the matrix.
i,j: the row and column of the element.
value: the value to be assigned.
*/


void set_elem(Matrix M, int i, int j, int value)
{
    //TODO: your code here.
  
    int final;

    final = (i*M.numcol + j);
    M.elements[final] = value;
    
   
}

// dot product of two column vectors
int dot(Matrix A, Matrix B){
    int length = (A.numrow * A.numcol);
    int total = 0;
    for(int i=0; i<length;i++){
        total += A.elements[i]*B.elements[i];

    }
    return total;

}

    //TODO: your code here.



// update the weight vector beta, see the courswork description
void update(Matrix u, Matrix beta, int y){
    int product = y*(dot(u,beta));
    
    //TODO: your code here.
    if(product<=0){
        for(int i=0;i<(u.numrow*u.numcol);i++){
            int newproduct = y*(get_elem(u,i,0)); //0 is the j index as it is a column vector
            int betaelement = get_elem(beta,i,0);
            set_elem(beta,i,0,betaelement+ newproduct);

        }
        
    }

}

void print(Matrix M){
    // matrix printing, see lab 8
    for (int i = 0; i < M.numrow; i++)
    {
        for (int j = 0; j < M.numcol; j++)
        {
            printf("%d ", get_elem(M, i, j));
        }
        printf("\n");
    }
}

void main()
{
    // 10% for submitting the correct code.
    Matrix X = read_matrix("./X.matrix");
    printf("N: %d, M: %d\n", X.numrow, (int) sqrt(X.numcol));   

    Matrix T = read_matrix("./T.matrix");
    printf("L: %d\n", T.numrow);

    Matrix Y = read_matrix("./Y.matrix");
    int s = 0;
    for (int i = 0; i < Y.numrow; i++)
    {
        if(Y.elements[i*Y.numcol + 0] == 1)
            s++;
    }
    printf("Number of 1 in the training set: %d\n", s);



    // TODO: Your code here
    struct matrix Y_hat = {Y.numrow, Y.numcol, malloc((Y.numcol*Y.numrow)* sizeof(int))};
    struct matrix beta = {X.numcol+1, 1, calloc((X.numcol+1), sizeof(int))};
    
    
    for(int i =0 ;i<Y_hat.numrow; i++){
   
        //y is a column vector as it contains the labels
        if(get_elem(Y,i,0)== 1){
            set_elem(Y_hat,i,0,1);
        }
        else{
            set_elem(Y_hat,i,0,-1);
        }
    }   
    
    //part 3 training (updating beta)
    for(int i=0; i<100; i++){
        
        for (int j=0;j<(X.numrow);j++){
            struct matrix x_hat = {X.numcol+1, 1, malloc((X.numcol+1)* sizeof(int))};
            set_elem(x_hat,0,0,1);

            for(int k =0; k<X.numcol;k++){

                int x_element = get_elem(X,j,k);
                set_elem(x_hat,k+1,0,x_element);//it is k+1 as i am skipping over the bias term(the extra one)


            }
            update(x_hat,beta,get_elem(Y_hat,j,0));
            free(x_hat.elements);
        }
    
    }
    
    for (int i=0;i<(T.numrow);i++){

        struct matrix t_hat = {(T.numcol+1), 1, (malloc(((T.numcol+1))* sizeof(int)))};

        set_elem(t_hat,0,0,1); //adding the bias (extra 1)

        for(int j =0; j<T.numcol;j++){
        
                int t_element = get_elem(T,i,j);
                set_elem(t_hat,j+1,0,t_element);
            }
            
            //the computer doesnt understand that a column vector is technically an array.
            //and you cannot input a struct into the imagetochar function as it must be an array.
            //so i am using t_hat.elements as that is an array.
            
            
            //as the images are squashed i need to recover how big they originally were to find out the dimensions.
            //in the matrix T the num of rows is the number of images and num cols is how many pixels each image is
            //so theoretically, the number of columns = the dimensions of the image

            
            image2char(t_hat.elements,sqrt(T.numcol),sqrt(T.numcol));
            
            
            
        
        int dot_product =dot(t_hat,beta);
        if(dot_product>0){
            printf("one \n");
        }
        else{
            printf("not one \n");
        }
        free(t_hat.elements);
        }
        
        

    free(X.elements);
    free(T.elements);
    free(Y.elements);
    free(Y_hat.elements);
    free(beta.elements);
    
   
    
}