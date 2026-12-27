# A-Sampling-of-COBOL
25 Cobol programs to process information at scale
PART-ONE-CBL
What is this? 
- This particular COBOL program shows how to read and process numeric ID's and counts their appearances using an FFT (fixed-size frequency table); This particular file is designed to take the three most common occuring Id's and multiply them to get a number. 

How it works (COBOL isn't scary I promise, she's really a beautiful language trust me <3)

First things first; 
You might notice this line after the initial setup
"
SELECT ID-FILE ASSIGN TO "input.txt"
"
So what that line does is it tells the COBOL file to read and process data froom, in this case a file called input.txt. Adn yes, she's a bookworm so she reads it one line at a time to really grasp and soak up all that information. 

Now for the meat and potatoes(insert vegan equivalent here);
The second most important thing it does;
Each line is called a TALLY-LINE, the lines of input.txt that is because it's a set of numbers in this case and you need to count how many there are. 

This examines up to 20 characters/numbers at a time to figure out what ID's exist and then counts how many times they show up, pretty simple right? (I used 20 because the input had 50 lines or something of 20 numbers, so my data size was 1000)

Now comes step three, checking her list and making sure it makes sense!
So after she processes all the numbers in sequence and figures out all the ID's, she then counts them all again, in this case 3 times, to make sure she made no mistakes and will list off all the Id's she's found in order of how many times they appear. 
After that she clears anything that isn't the three most common occurence and shows you just those. 

Step 4; We made it to the end;
She takes those three most commonly occuring ID numbers and multiplies then and shows you the result! 

footnote:  ties go to the numerically smaller ID, because the scan checks IDs in ascending order and only replaces its current choice when it finds a strictly higher count; also
The counter table has 1,000 entries. Since COBOL table indexes start at 1, the program stores ID n at position n + 1; not starting at 0 is crazy, but it was a crazy time to be alive. 

And that's what this COBOL File does in a nutshell! 

The Second File in this Folder does the exact same thing listed in those four steps; but instead of the most common it maps the least common instead! 

How to run them yourslef:

These solutions use GNU COBOL (`cobc`).
## Compile a program

Use this form for any individual `.cbl` or `.cob` source file:

```bash
cobc -x -o <output-executable> <source-file>
```
The path after `-o` is the output executable's path and name; the last
argument is the source file to compile.